/* Variable-sized buffer with on-stack default allocation.
   Copyright (C) 2017-2027 Free Software Foundation, Inc.

   This file is free software: you can redistribute it and/or modify
   it under the terms of the GNU Lesser General Public License as
   published by the Free Software Foundation; either version 2.1 of the
   License, or (at your option) any later version.

   This file is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU Lesser General Public License for more details.

   You should have received a copy of the GNU Lesser General Public License
   along with this program.  If not, see <https://www.gnu.org/licenses/>.  */

/* Written by Paul Eggert, 2017.  */

#ifndef _GL_SCRATCH_BUFFER_H
#define _GL_SCRATCH_BUFFER_H

/* Scratch buffers with a default stack allocation and fallback to
   heap allocation.

   The two main use-cases of this facility are:

   * A buffer of fixed size.

     Code that was previously using alloca() like this:

         size_t need = ...;
         void *tmpbuf = alloca (need);
         ... function_that_uses_buffer (tmpbuf, need) ...;

     would trigger a stack overflow when need > 8 MiB (or less when running
     in a thread other than the main thread).  Therefore a simple change to
     use heap-allocation always would be possible:

         size_t need = ...;
         void *tmpbuf = malloc (need);
         if (tmpbuf == NULL)
           ... error handling ...;
         ... function_that_uses_buffer (tmpbuf, need) ...;
         free (tmpbuf);

     But this has the drawback that it is inefficient for small buffer sizes.
     One alternative is the gnulib module 'malloca', that leads to this code:

         size_t need = ...;
         void *tmpbuf = malloca (need);
         if (tmpbuf == NULL)
           ... error handling ...;
         ... function_that_uses_buffer (tmpbuf, need) ...;
         freea (tmpbuf);

     The other alternative, to be used especially in code shared with glibc,
     is the scratch_buffer facility:

         size_t need = ...;
         struct scratch_buffer tmpbuf;
         scratch_buffer_init (&tmpbuf);
         if (need > tmpbuf.length
             && !scratch_buffer_set_array_size (&tmpbuf, need, 1))
           ... error handling ...;
         ... function_that_uses_buffer (tmpbuf.data, need) ...;
         scratch_buffer_free (&tmpbuf);

   * A buffer of growing size.

     In this case, it is expected that this function is used in this way:

         struct scratch_buffer tmpbuf;
         scratch_buffer_init (&tmpbuf);

         while (!function_that_uses_buffer (tmpbuf.data, tmpbuf.length))
           if (!scratch_buffer_grow (&tmpbuf))
             return -1;

         scratch_buffer_free (&tmpbuf);
         return 0;

     The allocation functions (scratch_buffer_grow,
     scratch_buffer_grow_preserve, scratch_buffer_set_array_size) make
     sure that the heap allocation, if any, is freed, so that the code
     above does not have a memory leak.  The buffer still remains in a
     state that can be deallocated using scratch_buffer_free, so a loop
     like this is valid as well:

         struct scratch_buffer tmpbuf;
         scratch_buffer_init (&tmpbuf);

         while (!function_that_uses_buffer (tmpbuf.data, tmpbuf.length))
           if (!scratch_buffer_grow (&tmpbuf))
             break;

         scratch_buffer_free (&tmpbuf);

     scratch_buffer_grow and scratch_buffer_grow_preserve are guaranteed
     to grow the buffer by at least 512 bytes.  This means that when
     using the scratch buffer as a backing store for a non-character
     array whose element size, in bytes, is 512 or smaller, the scratch
     buffer only has to grow once to make room for at least one more
     element.
*/

#if GNULIB_GLIBC_INTERNAL_SCRATCH_BUFFER
/* The module 'glibc-internal/scratch_buffer' provides the glibc internal API.
   BEWARE! This is not a stable gnulib API. It can change without notice.  */

/* Scratch buffer.  Must be initialized with scratch_buffer_init
   before its use.  */
struct scratch_buffer;

/* Initializes *BUFFER so that BUFFER->data points to BUFFER->__space
   and BUFFER->length reflects the available space.  */
# if 0
extern void scratch_buffer_init (struct scratch_buffer *buffer);
# endif

/* Deallocates *BUFFER (if it was heap-allocated).  */
# if 0
extern void scratch_buffer_free (struct scratch_buffer *buffer);
# endif

/* Grow *BUFFER by some arbitrary amount.  The buffer contents is NOT
   preserved.  Return true on success, false on allocation failure (in
   which case the old buffer is freed).  On success, the new buffer is
   larger than the previous size.  On failure, *BUFFER is deallocated,
   but remains in a free-able state, and errno is set.  */
# if 0
extern bool scratch_buffer_grow (struct scratch_buffer *buffer);
# endif

/* Like scratch_buffer_grow, but preserve the old buffer
   contents on success, as a prefix of the new buffer.  */
# if 0
extern bool scratch_buffer_grow_preserve (struct scratch_buffer *buffer);
# endif

/* Grow *BUFFER so that it can store at least NELEM elements of SIZE
   bytes.  The buffer contents are NOT preserved.  Both NELEM and SIZE
   can be zero.  Return true on success, false on allocation failure
   (in which case the old buffer is freed, but *BUFFER remains in a
   free-able state, and errno is set).  It is unspecified whether this
   function can reduce the array size.  */
# if 0
extern bool scratch_buffer_set_array_size (struct scratch_buffer *buffer,
                                           size_t nelem, size_t size);
# endif

/* The implementation is imported from glibc.  */

/* Avoid possible conflicts with symbols exported by the GNU libc.  */
# define __libc_scratch_buffer_grow _gl_scratch_buffer_grow
# define __libc_scratch_buffer_grow_preserve _gl_scratch_buffer_grow_preserve
# define __libc_scratch_buffer_grow_to _gl_scratch_buffer_grow_to

# ifndef _GL_LIKELY
/* Rely on __builtin_expect, as provided by the module 'builtin-expect'.  */
#  define _GL_LIKELY(cond) __builtin_expect ((cond), 1)
#  define _GL_UNLIKELY(cond) __builtin_expect ((cond), 0)
# endif

# define __set_errno(val) (errno = (val))

# include <malloc/scratch_buffer.gl.h>

#else
/* The module 'scratch_buffer-simple' provides a simplified API, suitable
   only for the first use-case.  This one is OK to use inside and outside
   of Gnulib.  */

# include <errno.h>
# include <limits.h>
# include <stdbool.h>
# include <stddef.h>
# include <stdlib.h>

/* Scratch buffer.  Must be initialized with scratch_buffer_init
   before its use.  */
struct scratch_buffer {
  void *data;    /* Pointer to the beginning of the scratch area.  */
  size_t length; /* Allocated space at the data pointer, in bytes.  */
  union { max_align_t __align; char __c[1024]; } __space;
};

/* Initializes *BUFFER so that BUFFER->data points to BUFFER->__space.  */
static inline void
scratch_buffer_init (struct scratch_buffer *buffer)
{
  buffer->data = buffer->__space.__c;
  buffer->length = sizeof (buffer->__space);
}

static inline bool
scratch_buffer_set_array_size (struct scratch_buffer *buffer,
                               size_t nelem, size_t size)
{
  size_t new_length = nelem * size;

  /* Avoid overflow check if both values are small. */
  if (size > 1
      && (nelem | size) >> (sizeof (size_t) * CHAR_BIT / 2) != 0
      && nelem != 0 && size != new_length / nelem)
    {
      /* Overflow.  */
      errno = ENOMEM;
      return false;
    }

  if (new_length <= sizeof (buffer->__space))
    return true;

  char *new_ptr = malloc (new_length);
  if (new_ptr == NULL)
    return false;

  /* Install new heap-based buffer.  */
  buffer->data = new_ptr;
  return true;
}

/* Deallocates *BUFFER (if it was heap-allocated).  */
static inline void
scratch_buffer_free (struct scratch_buffer *buffer)
{
  if (buffer->data != buffer->__space.__c)
    free (buffer->data);
}

#endif

#endif /* _GL_SCRATCH_BUFFER_H */
