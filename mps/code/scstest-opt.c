/* scstest.c: STACK CONTEXT SAVE TEST
 *
 * $Id$
 * Copyright (c) 2026 Free Software Foundation, Inc.
 * See end of file for license.
 *
 * .overview: This file is separate from scstests.c because it needs
 * different compilation options.
 *
 */

#include "mps.h"
#include "scstest.h"

/* We want the compiler to put the rN variables in callee-saved
   registers. */
void test_callee_saved(void)
{
  mps_addr_t r0 = random_addrs[0];
  mps_addr_t r1 = random_addrs[1];
  mps_addr_t r2 = random_addrs[2];
  mps_addr_t r3 = random_addrs[3];
  mps_addr_t r4 = random_addrs[4];
  mps_addr_t r5 = random_addrs[5];
  mps_addr_t r6 = random_addrs[6];
  mps_addr_t r7 = random_addrs[7];
  mps_addr_t r8 = random_addrs[8];
  mps_addr_t r9 = random_addrs[9];
  mps_addr_t r10 = random_addrs[10];
  mps_addr_t r11 = random_addrs[11];
  mps_addr_t r12 = random_addrs[12];
  mps_addr_t r13 = random_addrs[13];
  mps_addr_t r14 = random_addrs[14];
  mps_addr_t r15 = random_addrs[15];
  search_stack (16);
  test_random_addr(r0, 0);
  test_random_addr(r1, 1);
  test_random_addr(r2, 2);
  test_random_addr(r3, 3);
  test_random_addr(r4, 4);
  test_random_addr(r5, 5);
  test_random_addr(r6, 6);
  test_random_addr(r7, 7);
  test_random_addr(r8, 8);
  test_random_addr(r9, 9);
  test_random_addr(r10, 10);
  test_random_addr(r11, 11);
  test_random_addr(r12, 12);
  test_random_addr(r13, 13);
  test_random_addr(r14, 14);
  test_random_addr(r15, 15);
}

/* C. COPYRIGHT AND LICENSE
 *
 * Copyright (C) 2026 Free Software Foundation, Inc.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions are
 * met:
 *
 * 1. Redistributions of source code must retain the above copyright
 *    notice, this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright
 *    notice, this list of conditions and the following disclaimer in the
 *    documentation and/or other materials provided with the
 *    distribution.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS
 * IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED
 * TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A
 * PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
 * HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
 * SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
 * LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
 * DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
 * THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
 * (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
 * OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */
