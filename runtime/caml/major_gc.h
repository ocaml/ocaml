/**************************************************************************/
/*                                                                        */
/*                                 OCaml                                  */
/*                                                                        */
/*              Damien Doligez, projet Para, INRIA Rocquencourt           */
/*                                                                        */
/*   Copyright 1996 Institut National de Recherche en Informatique et     */
/*     en Automatique.                                                    */
/*                                                                        */
/*   All rights reserved.  This file is distributed under the terms of    */
/*   the GNU Lesser General Public License version 2.1, with the          */
/*   special exception on linking described in the file LICENSE.          */
/*                                                                        */
/**************************************************************************/

#ifndef CAML_MAJOR_GC_H
#define CAML_MAJOR_GC_H

#ifdef CAML_INTERNALS

#include <stdbool.h>
#include "domain_state.h"

typedef enum {
  Phase_sweep_main,
  Phase_sweep_and_mark_main,
  /* Sweeping and marking takes place, including ephemeron marking. */

  Phase_mark_final,
  /* Values with "first finalisers" (registered by Gc.finalise) are
   * identified to be run, marking their values. This may cause
   * further marking, and ephemeron marking. */

  Phase_sweep_ephe
  /* All marking has been finished. Ephemerons are swept and "last
   * finalisers" (Gc.finalise_last) are identified to be run. */
} gc_phase_t;

extern gc_phase_t caml_gc_phase;

Caml_inline int caml_marking_started(void)
{
  return caml_gc_phase != Phase_sweep_main;
}

Caml_inline bool caml_ephe_marking_ongoing(void)
{
  return
    caml_marking_started()
    && caml_gc_phase != Phase_sweep_ephe;
}

extern atomic_uintnat caml_gc_mark_phase_requested;
intnat caml_opportunistic_major_work_available (caml_domain_state*);
void caml_opportunistic_major_collection_slice (intnat);
/* auto-triggered slice from within the GC */
#define AUTO_TRIGGERED_MAJOR_SLICE -1
/* external triggered slice, but GC will compute the amount of work */
#define GC_CALCULATE_MAJOR_SLICE 0
void caml_major_collection_slice (intnat);
void caml_finish_sweeping(void);
void caml_finish_marking (void);
void caml_flush_alloc_counters (void);
int caml_init_major_gc(caml_domain_state*);
void caml_teardown_major_gc(void);
void caml_darken(void*, value, volatile value* ignored);
void caml_darken_cont(value);
void caml_mark_root(value, value*);
void caml_mark_roots_stw(int, caml_domain_state **);
void caml_finish_major_cycle(int force_compaction);
void caml_init_major_pacing (void);
#ifdef DEBUG
int caml_mark_stack_is_empty(void);
#endif
void caml_orphan_ephemerons(caml_domain_state*);
void caml_orphan_finalisers(caml_domain_state*);

typedef struct {
  atomic_uintnat percent_free;
  atomic_uintnat ephe_percent_free;
} caml_gc_pacing_params;
caml_gc_pacing_params caml_get_pacing_params (void);
void caml_set_pacing_params (caml_gc_pacing_params);
extern atomic_uintnat caml_small_heap_limit;

/* Reset any internal accounting the GC uses to set collection pacing.
 * For use at times when we have disturbed the usual pacing, for
 * example, after any synchronous major collection.
 */
void caml_reset_major_pacing(bool add_overhead);

/* This variable is only written with the world stopped,
   so it need not be atomic */
extern uintnat caml_major_cycles_completed;

/* Return the AWU factor k for off-heap allocations:
   1 word allocated on-heap yields 1 AWU
   1 word allocated off-heap yields k AWU
  This lets us use one counter for both on-heap and off-heap allocations,
  because the GC work-to-do is proportional to AWUs in all phases.
*/
double caml_gc_off_on_ratio(void);

static inline void Caml_update_major_alloc_on_heap(
       caml_domain_state *self, uintnat words, int direct)
{
  (self)->allocated_words_on_heap += (words);
  if (direct) {
    (self)->allocated_awu_direct += (words);
  }
  if ((self)->gc_policy & CAML_GC_RAMP_UP) {
    (self)->allocated_awu_suspended += (words);
  }
}

static inline void Caml_update_major_alloc_off_heap(
       caml_domain_state *self, uintnat words, int direct)
{
  (self)->allocated_words_off_heap += (words);
  if (direct || ((self)->gc_policy & CAML_GC_RAMP_UP)) {
    double pp_k = caml_gc_off_on_ratio();
    if (direct) {
      (self)->allocated_awu_direct += pp_k * (words);
    }
    if ((self)->gc_policy & CAML_GC_RAMP_UP) {
      (self)->allocated_awu_suspended += pp_k * (words);
    }
  }
}

#endif /* CAML_INTERNALS */

#endif /* CAML_MAJOR_GC_H */
