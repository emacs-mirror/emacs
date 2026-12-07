/* Fundamental definitions for GNU Emacs Lisp interpreter. -*- coding: utf-8 -*-

Copyright (C) 2024-2025 Free Software Foundation, Inc.

This file is part of GNU Emacs.

GNU Emacs is free software: you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 3 of the License, or (at
your option) any later version.

GNU Emacs is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.  */

#ifndef EMACS_IGC_H
#define EMACS_IGC_H

#include "lisp.h"

#ifdef HAVE_MPS

void igc_break (void);
void init_igc (void);
void syms_of_igc (void);
void *igc_thread_add (struct thread_state *ts);
void igc_thread_remove (void **info);
void igc_on_idle (void);
void igc_on_pdump_loaded (void *dump_base,
			  void *hot_start, void *hot_end,
			  void *cold_start, void *cold_end,
			  void *cold_user_data_start,
			  void *heap_end);
void igc_on_face_cache_change (void *face_cache);

void igc_process_messages (void);
Lisp_Object igc_make_cons (Lisp_Object car, Lisp_Object cdr);
void igc_add_marker (struct buffer *b, struct Lisp_Marker *m);
void igc_remove_marker (struct buffer *b, struct Lisp_Marker *m);
void igc_remove_all_markers (struct buffer *b);
void igc_resurrect_markers (struct buffer *b);
Lisp_Object igc_make_symbol (void);
#ifdef HAVE_MODULES
void *igc_create_global_ref (void);
void igc_destroy_global_ref (struct module_global_reference *ref);
#endif

struct Lisp_Buffer_Local_Value *igc_make_blv (void);
struct handler *igc_make_handler (void);
void *igc_xzalloc_ambig (size_t size, const char *label);
void *igc_realloc_ambig (void *block, size_t size);
#ifdef ENABLE_CHECKING
void igc_check_freeable (void *p);
#endif
Lisp_Object *igc_xalloc_lisp (size_t n, const char *label);
void *igc_xalloc_raw (size_t n, const char *label);

void *igc_xpalloc_ambig (void *pa, ptrdiff_t *nitems,
			 ptrdiff_t nitems_incr_min,
			 ptrdiff_t nitems_max, ptrdiff_t item_size,
			 const char *label);

void *igc_xpalloc_raw (void *pa, ptrdiff_t *nitems,
		       ptrdiff_t nitems_incr_min,
		       ptrdiff_t nitems_max, const char *label);

Lisp_Object *igc_xpalloc_lisp (Lisp_Object *pa, ptrdiff_t *nitems,
			       ptrdiff_t nitems_incr_min,
			       ptrdiff_t nitems_max,
			       const char *label);

Lisp_Object *igc_xnrealloc_lisp (ptrdiff_t nitems_old,
				 Lisp_Object *old,
				 ptrdiff_t nitems_new,
				 const char *label);

struct kboard *igc_alloc_kboard (void);
struct hash_table_user_test *igc_alloc_hash_table_user_test (void);
struct glyph_matrix *igc_alloc_glyph_matrix (void);
struct glyph_pool *igc_alloc_glyph_pool (void);
struct coding_system *igc_alloc_coding_system (void);

struct Lisp_Vector *igc_make_pseudovector (size_t nwords_mem,
					   size_t nwords_lisp,
					   size_t nwords_zero,
					   enum pvec_type tag);
struct Lisp_Vector *igc_make_vector (ptrdiff_t len);
struct Lisp_Vector *igc_make_record (ptrdiff_t len);
struct itree_node *igc_make_itree_node (void);
struct itree_tree *igc_make_itree_tree (void);
struct image *igc_make_image (void);
struct face *igc_make_face (void);
struct face_cache *igc_make_face_cache (void);
struct read_stack_entry *
igc_xpalloc_rdstack (struct read_stack_entry *stack, ptrdiff_t *size,
		     ptrdiff_t nitems_incr_min, ptrdiff_t nitems_max);
struct print_stack_entry *
igc_xpalloc_print_stack (struct print_stack_entry *stack,
			 ptrdiff_t *size, ptrdiff_t nitems_incr_min,
			 ptrdiff_t nitems_max);
struct print_pp_entry *
igc_xpalloc_pp_stack (struct print_pp_entry *stack, ptrdiff_t *size,
		      ptrdiff_t nitems_incr_min,
		      ptrdiff_t nitems_max);
struct Lisp_Vector *igc_make_hash_table_vec (size_t n);
void igc_make_weak_hash_table_strong_part (hash_table_weakness_t,
					   void *ptrs[5], size_t,
					   size_t);
void igc_make_weak_hash_table_weak_part (hash_table_weakness_t,
					 void *ptrs[3], size_t,
					 size_t);
struct pair_vector *igc_make_pair_vector (size_t,
					  hash_table_weakness_t);
void *igc_make_bytes (size_t nbytes);
struct image_cache *igc_make_image_cache (void);
struct interval *igc_make_interval (void);

Lisp_Object igc_make_string (EMACS_INT nchars, EMACS_INT nbytes,
			     bool unibyte, bool clear);
Lisp_Object igc_make_float (double val);
int igc_valid_lisp_object_p (Lisp_Object obj);
size_t igc_hash (Lisp_Object key);
specpdl_ref igc_park_arena (void);
void igc_postmortem (void);
union specbinding *igc_xpalloc_specpdl (union specbinding *pdlvec,
					ptrdiff_t *pdlvecsize,
					ptrdiff_t nitems_incr_min,
					ptrdiff_t nitems_max);
union specbinding *igc_alloc_specpdl (ptrdiff_t size);
void igc_thread_check_specpdl (struct thread_state *,
			       union specbinding *);
void igc_on_alloc_main_thread_bc (void);
void igc_on_staticpros_complete (void);
void igc_collect (bool incremental);
void igc_root_create_ambig (void *start, void *end, const char *debug_name);
void igc_root_create_exact (Lisp_Object *start, Lisp_Object *end);
void igc_root_create_exact_ptr2 (void *var_addr, const char *label);
#define igc_root_create_exact_ptr(var_addr) \
  igc_root_create_exact_ptr2 ((var_addr), "" #var_addr)
void igc_root_destroy_comp_unit (struct Lisp_Native_Comp_Unit *u);
void igc_root_destroy_comp_unit_eph (struct Lisp_Native_Comp_Unit *u);
void *igc_root_create_n (Lisp_Object start[], size_t n);
void igc_destroy_root_with_start (void *start);
size_t igc_header_size (void);
enum igc_obj_type igc_header_type (const union igc_header *h);
char *igc_dump_finish_obj (void *client, enum igc_obj_type type,
			   char *base, char *end);
void igc_dump_check_object_starts (Lisp_Object relocs, void *dump_base,
				   void *hot_start, void *hot_end,
				   void *cold_start, void *heap_end);
void *igc_make_dump (size_t nbytes);
void igc_switch_specpdl_rank (bool ambig);
Lisp_Object igc_discard_killed_buffers (Lisp_Object list);

#ifdef HAVE_NTGUI
/* Union that is expected to be aligned as MPS expects from stack bottom.  */
typedef union
{
  Lisp_Object o;
  void *p;
  char c;
} w32_aligned_stack_pos;

void * w32_add_non_lisp_thread (void *);
void w32_remove_non_lisp_thread (void *);
#endif

void igc_init_header (union igc_header *, enum igc_obj_type);
void igc_init_header_bytes (union igc_header *,
			    enum igc_obj_type type, size_t bytes);

extern void igc_scan_for_untraced_objects (void *start, void *end) EXTERNALLY_VISIBLE;

# define eassert_not_mps() eassert (false)
#else
# define igc_break() (void) 0
# define eassert_not_mps() (void) 0
#endif 	/* HAVE_MPS */

#endif	/* EMACS_IGC_H */
