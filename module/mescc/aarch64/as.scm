;;; GNU Mes --- Maxwell Equations of Software
;;; Copyright © 2018 Jan (janneke) Nieuwenhuizen <janneke@gnu.org>
;;; Copyright © 2021 W. J. van der Laan <laanwj@protonmail.com>
;;; Copyright © 2023 Andrius Štikonas <andrius@stikonas.eu>
;;; Copyright © 2026 GNU Mes contributors
;;;
;;; This file is part of GNU Mes.
;;;
;;; GNU Mes is free software; you can redistribute it and/or modify it
;;; under the terms of the GNU General Public License as published by
;;; the Free Software Foundation; either version 3 of the License, or (at
;;; your option) any later version.
;;;
;;; GNU Mes is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with GNU Mes.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;;; Define aarch64 M1 assembly backend.
;;; Uses x18 as an 8-byte-stepped software stack pointer (avoiding AArch64
;;; hardware SP 16-byte alignment faults and matching MesCC's stack layout),
;;; x29 as FP, x30 as LR, x0 as return register, and x14/x15/x16 as scratch
;;; registers.  Labels and branches use 32-bit inline literal pools (&label)
;;; because stage0 hex2 only supports 24-bit signed word offsets on AArch64.

;;; Code:

(define-module (mescc aarch64 as)
  #:use-module (mes guile)
  #:use-module (mescc as)
  #:use-module (mescc info)
  #:export (aarch64:instructions))

(define %retreg "x0")
(define %tmp "x15")
(define %val "x14")
(define %ip0 "x16")
(define %sp "x18")
(define %fp "x29")
(define %lr "x30")

(define (aarch64:wreg r)
  (string-append "w" (substring r 1)))

(define (aarch64:->int v)
  (if (char? v) (char->integer v) v))

(define (aarch64:hex32 v)
  (string-append "%0x" (number->string (logand v #xffffffff) 16)))

;;; Single line: load 64-bit integer immediate v into register r.
(define (aarch64:li r v)
  (let ((v (aarch64:->int v)))
    (cond
     ((= v 0) `(,(string-append "mov_" r "_0")))
     ((= v 1) `(,(string-append "mov_" r "_1")))
     ((= v -1) `(,(string-append "mov_" r "_m1")))
     ((and (>= v (- #x80000000)) (<= v #x7fffffff))
      `(,(string-append "ldrsw_" r "_lit8") "b_8" ,(aarch64:hex32 v)))
     ((and (>= v 0) (<= v #xffffffff))
      `(,(string-append "ldr_" (aarch64:wreg r) "_lit8") "b_8" ,(aarch64:hex32 v)))
     (else
      `(,(string-append "ldr_" r "_lit8") "b_12"
        ,(aarch64:hex32 v)
        ,(aarch64:hex32 (ash v -32)))))))

;;; List of lines: dst := src + v.  Clobbers x15; src must not be x15.
(define (aarch64:addi dst src v)
  (let ((v (aarch64:->int v)))
    (when (and (not (= v 0)) (equal? src %tmp))
      (error "aarch64:addi: source cannot be scratch x15"))
    (cond
     ((= v 0)
      (if (equal? dst src) '()
          `((,(string-append "mov_" dst "_" src)))))
     (else
      `(,(aarch64:li %tmp v)
        (,(string-append "add_" dst "_" src "_" %tmp)))))))

;;; Single line: load 32-bit absolute address of label into r (zero-extended).
(define (aarch64:load-label r label)
  `(,(string-append "ldr_" (aarch64:wreg r) "_lit8") "b_8" (#:address ,label)))

;;; Single line: unconditional branch to label via x16.
(define (aarch64:jump-long label)
  `("ldr_w16_lit8" "b_8" (#:address ,label) "br_x16"))

;;; List of lines: branch to label when condition holds by skipping 16 bytes
;;; (PC + 20) when the inverse condition inv-cc holds.
(define (aarch64:jump-if-not inv-cc label)
  `((,(string-append "b" inv-cc "_20"))
    ,(aarch64:jump-long label)))

(define (aarch64:push r)
  `(,(string-append "push_" r)))

(define (aarch64:pop r)
  `(,(string-append "pop_" r)))

(define (aarch64:function-preamble info . rest)
  `(,(aarch64:push %lr)
    ,(aarch64:push %fp)
    ("mov_x29_x18")))

(define (aarch64:function-locals . rest)
  (aarch64:addi %sp %sp (- (+ (* 8 1025) (* 20 8)))))

(define (aarch64:ret . rest)
  `(("mov_x18_x29")
    ,(aarch64:pop %fp)
    ,(aarch64:pop %lr)
    ("ret")))

(define (aarch64:value->r info v)
  (or v (error "invalid value: aarch64:value->r: " v))
  `(,(aarch64:li (get-r info) v)))

(define (aarch64:value->r0 info v)
  (or v (error "invalid value: aarch64:value->r0: " v))
  `(,(aarch64:li (get-r0 info) v)))

(define (aarch64:local->r info n)
  (let ((r (get-r info))
        (off (- 0 (* 8 n))))
    `(,@(aarch64:addi %ip0 %fp off)
      (,(string-append "ldr_" r "_" %ip0)))))

(define (aarch64:local-ptr->r info n)
  (let ((r (get-r info))
        (off (- 0 (* 8 n))))
    (aarch64:addi r %fp off)))

(define (aarch64:call-label info label n)
  `(("ldr_w16_lit8" "b_8" (#:address ,label) "blr_x16")
    ,@(aarch64:addi %sp %sp (* n 8))))

(define (aarch64:call-r info n)
  (let ((r (get-r info)))
    `((,(string-append "blr_" r))
      ,@(aarch64:addi %sp %sp (* n 8)))))

(define (aarch64:r->arg info i)
  `(,(aarch64:push (get-r info))))

(define (aarch64:label->arg info label i)
  `(,(aarch64:load-label %tmp label)
    ,(aarch64:push %tmp)))

(define (aarch64:label->r info label)
  `(,(aarch64:load-label (get-r info) label)))

(define (aarch64:return->r info)
  (let ((r (car (.allocated info))))
    (if (equal? r %retreg) '()
        `((,(string-append "mov_" r "_" %retreg))))))

(define (aarch64:r0+r1 info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "add_" r0 "_" r0 "_" r1)))))

(define (aarch64:r0-r1 info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "subs_" r0 "_" r0 "_" r1)))))

(define (aarch64:r0*r1 info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "mul_" r0 "_" r0 "_" r1)))))

(define (aarch64:r0/r1 info signed?)
  (let ((r0 (get-r0 info))
        (r1 (get-r1 info))
        (op (if signed? "sdiv_" "udiv_")))
    `((,(string-append op r0 "_" r0 "_" r1)))))

(define (aarch64:r0%r1 info signed?)
  (let ((r0 (get-r0 info))
        (r1 (get-r1 info))
        (op (if signed? "sdiv_" "udiv_")))
    `((,(string-append op %tmp "_" r0 "_" r1))
      (,(string-append "msub_" r0 "_" %tmp "_" r1 "_" r0)))))

(define (aarch64:r0+value info v)
  (let ((r0 (get-r0 info)))
    (aarch64:addi r0 r0 v)))

(define (aarch64:r+value info v)
  (let ((r (get-r info)))
    (aarch64:addi r r v)))

(define (aarch64:r+r info)
  (let ((r (get-r info)))
    `((,(string-append "add_" r "_" r "_" r)))))

(define (aarch64:not-r info)
  (let ((r (get-r info)))
    `((,(string-append "mvn_" r)))))

(define (aarch64:r0<<r1 info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "lsl_" r0 "_" r0 "_" r1)))))

(define (aarch64:r0>>r1 info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "lsr_" r0 "_" r0 "_" r1)))))

(define (aarch64:r0>>r1-signed info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "asr_" r0 "_" r0 "_" r1)))))

(define (aarch64:shl-r info n)
  (let ((r (get-r info)))
    `(,(aarch64:li %tmp n)
      (,(string-append "lsl_" r "_" %tmp)))))

(define (aarch64:r0-and-r1 info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "and_" r0 "_" r0 "_" r1)))))

(define (aarch64:r-and info n)
  (let ((r (get-r info)))
    `(,(aarch64:li %tmp n)
      (,(string-append "and_" r "_" %tmp)))))

(define (aarch64:r0-or-r1 info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "orr_" r0 "_" r0 "_" r1)))))

(define (aarch64:r0-xor-r1 info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "eor_" r0 "_" r0 "_" r1)))))

(define (aarch64:r0->r1 info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "mov_" r1 "_" r0)))))

(define (aarch64:r1->r0 info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "mov_" r0 "_" r1)))))

(define (aarch64:swap-r0-r1 info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "mov_" %tmp "_" r1))
      (,(string-append "mov_" r1 "_" r0))
      (,(string-append "mov_" r0 "_" %tmp)))))

(define (aarch64:swap-r-stack info)
  (let ((r (get-r info)))
    `(("ldr_x15_x18")
      (,(string-append "str_" r "_x18"))
      (,(string-append "mov_" r "_" %tmp)))))

(define (aarch64:swap-r1-stack info)
  (let ((r0 (get-r0 info)))
    `(("ldr_x15_x18")
      (,(string-append "str_" r0 "_x18"))
      (,(string-append "mov_" r0 "_" %tmp)))))

(define (aarch64:r2->r0 info)
  (let ((r0 (get-r0 info))
        (r1 (get-r1 info))
        (allocated (.allocated info)))
    (if (> (length allocated) 2)
        (let ((r2 (if (> (length allocated) 3)
                      (cadddr allocated)
                      (caddr allocated))))
          `((,(string-append "mov_" r1 "_" r2))))
        `(,(aarch64:pop r0)
          ,(aarch64:push r0)))))

;;; Extensions / truncation
(define (aarch64:byte-r info)        `((,(string-append "uxtb_" (get-r info)))))
(define (aarch64:byte-signed-r info) `((,(string-append "sxtb_" (get-r info)))))
(define (aarch64:word-r info)        `((,(string-append "uxth_" (get-r info)))))
(define (aarch64:word-signed-r info) `((,(string-append "sxth_" (get-r info)))))
(define (aarch64:long-r info)        `((,(string-append "uxtw_" (get-r info)))))
(define (aarch64:long-signed-r info) `((,(string-append "sxtw_" (get-r info)))))

;;; Flags & comparisons
(define (aarch64:r-zero? info) `((,(string-append "cmp_" (get-r info) "_0"))))
(define (aarch64:test-r info)  `((,(string-append "cmp_" (get-r info) "_0"))))

(define (aarch64:xor-zf info)
  '(("cset_x15_eq")
    ("cmp_x15_0")))

(define (aarch64:r-cmp-value info v)
  (let ((r (get-r info)))
    `(,(aarch64:li %tmp v)
      (,(string-append "cmp_" r "_" %tmp)))))

(define (aarch64:r0-cmp-r1 info)
  (let ((r0 (get-r0 info)) (r1 (get-r1 info)))
    `((,(string-append "cmp_" r0 "_" r1)))))

(define (aarch64:cset info cc)
  `((,(string-append "cset_" (get-r info) "_" cc))))

(define (aarch64:zf->r info)    (aarch64:cset info "eq"))
(define (aarch64:r-negate info) (aarch64:cset info "eq"))
(define (aarch64:g?->r info)    (aarch64:cset info "gt"))
(define (aarch64:ge?->r info)   (aarch64:cset info "ge"))
(define (aarch64:l?->r info)    (aarch64:cset info "lt"))
(define (aarch64:le?->r info)   (aarch64:cset info "le"))
(define (aarch64:a?->r info)    (aarch64:cset info "hi"))
(define (aarch64:ae?->r info)   (aarch64:cset info "hs"))
(define (aarch64:b?->r info)    (aarch64:cset info "lo"))
(define (aarch64:be?->r info)   (aarch64:cset info "ls"))

;;; Jumps
(define (aarch64:jump info label)    `(,(aarch64:jump-long label)))
(define (aarch64:jump-z info label)  (aarch64:jump-if-not "ne" label))
(define (aarch64:jump-nz info label) (aarch64:jump-if-not "eq" label))
(define (aarch64:jump-g info label)  (aarch64:jump-if-not "le" label))
(define (aarch64:jump-ge info label) (aarch64:jump-if-not "lt" label))
(define (aarch64:jump-l info label)  (aarch64:jump-if-not "ge" label))
(define (aarch64:jump-le info label) (aarch64:jump-if-not "gt" label))
(define (aarch64:jump-a info label)  (aarch64:jump-if-not "ls" label))
(define (aarch64:jump-ae info label) (aarch64:jump-if-not "lo" label))
(define (aarch64:jump-b info label)  (aarch64:jump-if-not "hs" label))
(define (aarch64:jump-be info label) (aarch64:jump-if-not "hi" label))

(define (aarch64:jump-byte-z info label)
  (let ((r (get-r info)))
    `((,(string-append "tst_" r "_ff"))
      ,@(aarch64:jump-if-not "ne" label))))

;;; Memory loads & stores
(define (aarch64:byte-mem->r info) (let ((r (get-r info))) `((,(string-append "ldrb_" r "_" r)))))
(define (aarch64:word-mem->r info) (let ((r (get-r info))) `((,(string-append "ldrh_" r "_" r)))))
(define (aarch64:long-mem->r info) (let ((r (get-r info))) `((,(string-append "ldrw_" r "_" r)))))
(define (aarch64:mem->r info)      (let ((r (get-r info))) `((,(string-append "ldr_"  r "_" r)))))

(define (aarch64:label-mem->r info label)
  (let ((r (get-r info)))
    `(,(aarch64:load-label %ip0 label)
      (,(string-append "ldr_" r "_" %ip0)))))

(define (aarch64:byte-r0->r1-mem info)
  `((,(string-append "strb_" (get-r0 info) "_" (get-r1 info)))))
(define (aarch64:word-r0->r1-mem info)
  `((,(string-append "strh_" (get-r0 info) "_" (get-r1 info)))))
(define (aarch64:long-r0->r1-mem info)
  `((,(string-append "strw_" (get-r0 info) "_" (get-r1 info)))))
(define (aarch64:r0->r1-mem info)
  `((,(string-append "str_"  (get-r0 info) "_" (get-r1 info)))))

(define (aarch64:mem->mem info load-op store-op)
  `((,(string-append load-op  "_" %tmp "_" (get-r0 info)))
    (,(string-append store-op "_" %tmp "_" (get-r1 info)))))

(define (aarch64:byte-r0-mem->r1-mem info) (aarch64:mem->mem info "ldrb" "strb"))
(define (aarch64:word-r0-mem->r1-mem info) (aarch64:mem->mem info "ldrh" "strh"))
(define (aarch64:long-r0-mem->r1-mem info) (aarch64:mem->mem info "ldrw" "strw"))
(define (aarch64:r0-mem->r1-mem info)      (aarch64:mem->mem info "ldr"  "str"))

(define (aarch64:r->label-op info label store-op)
  `(,(aarch64:load-label %ip0 label)
    (,(string-append store-op "_" (get-r info) "_" %ip0))))

(define (aarch64:r->byte-label info label) (aarch64:r->label-op info label "strb"))
(define (aarch64:r->word-label info label) (aarch64:r->label-op info label "strh"))
(define (aarch64:r->long-label info label) (aarch64:r->label-op info label "strw"))
(define (aarch64:r->label info label)      (aarch64:r->label-op info label "str"))

(define (aarch64:r->local-op info off store-op)
  `(,@(aarch64:addi %ip0 %fp off)
    (,(string-append store-op "_" (get-r info) "_" %ip0))))

(define (aarch64:byte-r->local+n info id n) (aarch64:r->local-op info (+ (- 0 (* 8 id)) n) "strb"))
(define (aarch64:word-r->local+n info id n) (aarch64:r->local-op info (+ (- 0 (* 8 id)) n) "strh"))
(define (aarch64:long-r->local+n info id n) (aarch64:r->local-op info (+ (- 0 (* 8 id)) n) "strw"))
(define (aarch64:r->local info n)           (aarch64:r->local-op info (- 0 (* 8 n))        "str"))
(define (aarch64:r->local+n info id n)      (aarch64:r->local-op info (+ (- 0 (* 8 id)) n) "str"))

;;; In-place memory additions (use x16 for address, x14 for value, x15 scratch)
(define (aarch64:r-mem-add-op info v load-op store-op)
  (let ((r (get-r info)))
    `((,(string-append load-op "_" %val "_" r))
      ,@(aarch64:addi %val %val v)
      (,(string-append store-op "_" %val "_" r)))))

(define (aarch64:r-byte-mem-add info v) (aarch64:r-mem-add-op info v "ldrb" "strb"))
(define (aarch64:r-word-mem-add info v) (aarch64:r-mem-add-op info v "ldrh" "strh"))
(define (aarch64:r-long-mem-add info v) (aarch64:r-mem-add-op info v "ldrw" "strw"))
(define (aarch64:r-mem-add info v)      (aarch64:r-mem-add-op info v "ldr"  "str"))

(define (aarch64:local-add info n v)
  `(,@(aarch64:addi %ip0 %fp (- 0 (* 8 n)))
    (,(string-append "ldr_" %val "_" %ip0))
    ,@(aarch64:addi %val %val v)
    (,(string-append "str_" %val "_" %ip0))))

(define (aarch64:label-mem-add-op info label v load-op store-op)
  `(,(aarch64:load-label %ip0 label)
    (,(string-append load-op "_" %val "_" %ip0))
    ,@(aarch64:addi %val %val v)
    (,(string-append store-op "_" %val "_" %ip0))))

(define (aarch64:byte-label-mem-add info label v) (aarch64:label-mem-add-op info label v "ldrb" "strb"))
(define (aarch64:word-label-mem-add info label v) (aarch64:label-mem-add-op info label v "ldrh" "strh"))
(define (aarch64:long-label-mem-add info label v) (aarch64:label-mem-add-op info label v "ldrw" "strw"))
(define (aarch64:label-mem-add info label v)      (aarch64:label-mem-add-op info label v "ldr"  "str"))

;;; Stack register push/pop & nop
(define (aarch64:push-register info r) `(,(aarch64:push r)))
(define (aarch64:pop-register info r)  `(,(aarch64:pop r)))
(define (aarch64:push-r0 info)         `(,(aarch64:push (get-r0 info))))
(define (aarch64:pop-r0 info)          `(,(aarch64:pop (get-r0 info))))
(define (aarch64:nop info)             '(("nop")))

(define aarch64:instructions
  `((a?->r . ,aarch64:a?->r)
    (ae?->r . ,aarch64:ae?->r)
    (b?->r . ,aarch64:b?->r)
    (be?->r . ,aarch64:be?->r)
    (byte-label-mem-add . ,aarch64:byte-label-mem-add)
    (byte-mem->r . ,aarch64:byte-mem->r)
    (byte-r . ,aarch64:byte-r)
    (byte-r->local+n . ,aarch64:byte-r->local+n)
    (byte-r0->r1-mem . ,aarch64:byte-r0->r1-mem)
    (byte-r0-mem->r1-mem . ,aarch64:byte-r0-mem->r1-mem)
    (byte-signed-r . ,aarch64:byte-signed-r)
    (call-label . ,aarch64:call-label)
    (call-r . ,aarch64:call-r)
    (function-locals . ,aarch64:function-locals)
    (function-preamble . ,aarch64:function-preamble)
    (g?->r . ,aarch64:g?->r)
    (ge?->r . ,aarch64:ge?->r)
    (jump . ,aarch64:jump)
    (jump-a . ,aarch64:jump-a)
    (jump-ae . ,aarch64:jump-ae)
    (jump-b . ,aarch64:jump-b)
    (jump-be . ,aarch64:jump-be)
    (jump-byte-z . ,aarch64:jump-byte-z)
    (jump-g . ,aarch64:jump-g)
    (jump-ge . ,aarch64:jump-ge)
    (jump-l . ,aarch64:jump-l)
    (jump-le . ,aarch64:jump-le)
    (jump-nz . ,aarch64:jump-nz)
    (jump-z . ,aarch64:jump-z)
    (l?->r . ,aarch64:l?->r)
    (label->arg . ,aarch64:label->arg)
    (label->r . ,aarch64:label->r)
    (label-mem->r . ,aarch64:label-mem->r)
    (label-mem-add . ,aarch64:label-mem-add)
    (le?->r . ,aarch64:le?->r)
    (local->r . ,aarch64:local->r)
    (local-add . ,aarch64:local-add)
    (local-ptr->r . ,aarch64:local-ptr->r)
    (long-mem->r . ,aarch64:long-mem->r)
    (long-mem-add . ,aarch64:long-label-mem-add)
    (long-r . ,aarch64:long-r)
    (long-r->local+n . ,aarch64:long-r->local+n)
    (long-r0->r1-mem . ,aarch64:long-r0->r1-mem)
    (long-r0-mem->r1-mem . ,aarch64:long-r0-mem->r1-mem)
    (long-signed-r . ,aarch64:long-signed-r)
    (mem->r . ,aarch64:mem->r)
    (nop . ,aarch64:nop)
    (not-r . ,aarch64:not-r)
    (pop-r0 . ,aarch64:pop-r0)
    (pop-register . ,aarch64:pop-register)
    (push-r0 . ,aarch64:push-r0)
    (push-register . ,aarch64:push-register)
    (quad-r0->r1-mem . ,aarch64:r0->r1-mem)
    (r+r . ,aarch64:r+r)
    (r+value . ,aarch64:r+value)
    (r->arg . ,aarch64:r->arg)
    (r->byte-label . ,aarch64:r->byte-label)
    (r->label . ,aarch64:r->label)
    (r->local . ,aarch64:r->local)
    (r->local+n . ,aarch64:r->local+n)
    (r->long-label . ,aarch64:r->long-label)
    (r->word-label . ,aarch64:r->word-label)
    (r-and . ,aarch64:r-and)
    (r-byte-mem-add . ,aarch64:r-byte-mem-add)
    (r-cmp-value . ,aarch64:r-cmp-value)
    (r-long-mem-add . ,aarch64:r-long-mem-add)
    (r-mem-add . ,aarch64:r-mem-add)
    (r-negate . ,aarch64:r-negate)
    (r-word-mem-add . ,aarch64:r-word-mem-add)
    (r-zero? . ,aarch64:r-zero?)
    (r0%r1 . ,aarch64:r0%r1)
    (r0*r1 . ,aarch64:r0*r1)
    (r0+r1 . ,aarch64:r0+r1)
    (r0+value . ,aarch64:r0+value)
    (r0->r1 . ,aarch64:r0->r1)
    (r0->r1-mem . ,aarch64:r0->r1-mem)
    (r0-and-r1 . ,aarch64:r0-and-r1)
    (r0-cmp-r1 . ,aarch64:r0-cmp-r1)
    (r0-mem->r1-mem . ,aarch64:r0-mem->r1-mem)
    (r0-or-r1 . ,aarch64:r0-or-r1)
    (r0-r1 . ,aarch64:r0-r1)
    (r0-xor-r1 . ,aarch64:r0-xor-r1)
    (r0/r1 . ,aarch64:r0/r1)
    (r0<<r1 . ,aarch64:r0<<r1)
    (r0>>r1 . ,aarch64:r0>>r1)
    (r0>>r1-signed . ,aarch64:r0>>r1-signed)
    (r1->r0 . ,aarch64:r1->r0)
    (r2->r0 . ,aarch64:r2->r0)
    (ret . ,aarch64:ret)
    (return->r . ,aarch64:return->r)
    (shl-r . ,aarch64:shl-r)
    (swap-r-stack . ,aarch64:swap-r-stack)
    (swap-r0-r1 . ,aarch64:swap-r0-r1)
    (swap-r1-stack . ,aarch64:swap-r1-stack)
    (test-r . ,aarch64:test-r)
    (value->r . ,aarch64:value->r)
    (value->r0 . ,aarch64:value->r0)
    (word-label-mem-add . ,aarch64:word-label-mem-add)
    (word-mem->r . ,aarch64:word-mem->r)
    (word-r . ,aarch64:word-r)
    (word-r->local+n . ,aarch64:word-r->local+n)
    (word-r0->r1-mem . ,aarch64:word-r0->r1-mem)
    (word-r0-mem->r1-mem . ,aarch64:word-r0-mem->r1-mem)
    (word-signed-r . ,aarch64:word-signed-r)
    (xor-zf . ,aarch64:xor-zf)
    (zf->r . ,aarch64:zf->r)))
