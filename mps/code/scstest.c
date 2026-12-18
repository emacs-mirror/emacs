/* scstest.c: STACK CONTEXT SAVE TEST
 *
 * $Id$
 * Copyright (c) 2026  Free Software Foundation, Inc.
 * See end of file for license.
 *
 * .overview: This test sets some callee-saved registers to some
 * randomly choosen numbers.  Then uses STACK_CONTEXT_SAVE to copy the
 * registers to the stack.  Finally we check that we can find the random
 * numbers on the stack.
 *
 * .compilation: Because we want the compiler to use callee-saved
 * registers, we can't use -O0 for the test_callee_saved function.  We
 * split it out to a separate file, scstest-opt.c, for which we set
 * special compilation options in comm.gmk.
 *
 * .fail.lii6gc: The hot variety currently fails because glibc's setjump
 * tries to hide the frame pointer by xoring it with the %fs register.
 * This can be worked around by compiling with:
 *
 *   make -f lii6gc.gmp CFLAGSOPT='-O2 -g -fno-omit-frame-pointer'
 */

#include "testlib.h"
#include "mps.h"
#include "scstest.h"
#include "ss.h"

#include <stdio.h>

mps_addr_t random_addrs[NRANDOM_ADDRS];

static mps_word_t *stack_cold;

static void search_number(void* stack_hot, size_t i)
{
  mps_addr_t addr = random_addrs[i];
  mps_word_t* p;
  cdie(AddrIsAligned(stack_hot, sizeof(mps_word_t)),
       "stack_hot not aligned");
  cdie(AddrIsAligned(stack_cold, sizeof(mps_word_t)),
       "stack_cold not aligned");
  for (p = stack_hot; p != stack_cold; p += 1)
    if (*p == (mps_word_t)addr)
      break;
  if (p == stack_cold)
    error("addr not on stack: random_addrs[%u] = %p\n",
          (unsigned)i,
          addr);
  else {
    fprintf(stderr,
            "found random_addrs[%u] = %p at %p (depth = %d)\n",
            (unsigned)i,
            addr,
            (void*)p,
            (int)(p - (mps_word_t*)stack_hot));
  }
}

ATTRIBUTE_NOINLINE
static void search_numbers(void* stack_hot, size_t n)
{
  size_t i;
  for (i = 0; i != n; i += 1)
    search_number(stack_hot, i);
}

void search_stack(size_t n)
{
  StackContextStruct sc;
  STACK_CONTEXT_SAVE(&sc);
  search_numbers((void*)&sc, n);
}

ATTRIBUTE_NOINLINE
void test_random_addr(mps_addr_t addr, size_t i)
{
  cdie(random_addrs[i] == addr, "random_addr not as expected");
}

ATTRIBUTE_NOINLINE
static void init_random_numbers(void)
{
  size_t i;
  for (i = 0; i != NRANDOM_ADDRS; i += 1) {
    random_addrs[i] = rnd_addr ();
  }
}

ATTRIBUTE_NOINLINE
static void test(void)
{
  mps_word_t var;
  stack_cold = &var;
  test_callee_saved();
}

int main(int argc, char* argv[])
{
  void* marker = &marker;
  testlib_init(argc, argv);

  init_random_numbers();

  test();

  printf("%s: Conclusion: Failed to find any defects.\n", argv[0]);
  return 0;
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
