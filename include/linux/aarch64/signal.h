/* -*-comment-start: "//";comment-end:""-*-
 * GNU Mes --- Maxwell Equations of Software
 * Copyright © 2024 Ekaitz Zarraga <ekaitz@elenq.tech>
 * Copyright © 2026 GNU Mes contributors
 *
 * This file is part of GNU Mes.
 *
 * GNU Mes is free software; you can redistribute it and/or modify it
 * under the terms of the GNU General Public License as published by
 * the Free Software Foundation; either version 3 of the License, or (at
 * your option) any later version.
 *
 * GNU Mes is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with GNU Mes.  If not, see <http://www.gnu.org/licenses/>.
 */
#ifndef __MES_LINUX_AARCH64_SIGNAL_H
#define __MES_LINUX_AARCH64_SIGNAL_H 1

/* Matches Linux AArch64 asm/sigcontext.h and asm/ucontext.h layout
   without relying on __attribute__((aligned(16))). */

typedef unsigned long greg_t;
typedef unsigned long gregset_t[34];

typedef struct sigcontext
{
  unsigned long fault_address;
  unsigned long regs[31];
  unsigned long sp;
  unsigned long pc;
  unsigned long pstate;
  unsigned long __pad;
  unsigned char __reserved[4096];
} mcontext_t;

struct sigaltstack
{
  void *ss_sp;
  int ss_flags;
  size_t ss_size;
};

typedef struct __ucontext
{
  unsigned long uc_flags;
  struct __ucontext *uc_link;
  struct sigaltstack uc_stack;
  sigset_t uc_sigmask;
  unsigned char __unused[120];
  unsigned long __pad_mcontext;
  mcontext_t uc_mcontext;
} ucontext_t;

#endif // __MES_LINUX_AARCH64_SIGNAL_H
