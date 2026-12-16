/* -*-comment-start: "//";comment-end:""-*-
 * GNU Mes --- Maxwell Equations of Software
 * Copyright © 2018,2023 Jan (janneke) Nieuwenhuizen <janneke@gnu.org>
 * Copyright © 2021 W. J. van der Laan <laanwj@protonmail.com>
 * Copyright © 2023 Andrius Štikonas <andrius@stikonas.eu>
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

#include "mes/lib-mini.h"

int main (int argc, char *argv[], char *envp[]);

/* elf64-header.hex2 initializes software SP x18 = sp before branching here.
   MesCC's preamble pushes x30 (LR) and x29 (FP) onto x18 and sets x29 = x18,
   so [x29 + 16] is argc and x29 + 24 is argv. */
int
_start ()
{
  asm ("ldr_x0_x29_16");   // argc
  asm ("add_x1_x29_24");   // argv
  asm ("add_x0_x0_1");     // argc + 1
  asm ("lsl_x0_x0_3");     // (argc + 1) * 8
  asm ("add_x0_x0_x1");    // envp = argv + (argc + 1) * 8
  asm ("push_x0");         // arg2: envp
  asm ("push_x1");         // arg1: argv
  asm ("ldr_x0_x29_16");   // argc
  asm ("push_x0");         // arg0: argc

  __init_io ();
  main ();

  asm ("mov_x8_93");       // SYS_exit
  asm ("svc_0");
  asm ("brk_0");
}
