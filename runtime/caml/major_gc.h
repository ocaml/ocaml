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

/* The events of the opportunistic slices of one spin phase, which are
   logged as a single span. */
struct caml_opportunistic_events {
  bool span_open;     /* Has the span begun? */
  uintnat work_done;  /* Words of work done in the phase so far. */
};

/* Run an opportunistic slice, recording its events in [evs]. */
void caml_opportunistic_major_collection_slice(
  intnat, struct caml_opportunistic_events *evs);

/* Ends the span of [evs], if it has begun. Call this at the end of the
   spin phase. */
void caml_opportunistic_events_end(struct caml_opportunistic_events *);

/* Runs one bounded opportunistic slice if any work is available, recording
   it in [evs]; returns whether work was available. Used as spin work while
   waiting for synchronisation. */
bool caml_do_opportunistic_major_slice(caml_domain_state *,
                                       struct caml_opportunistic_events *evs);
/* auto-triggered slice from within the GC */
#define AUTO_TRIGGERED_MAJOR_SLICE -1
/* external triggered slice, but GC will compute the amount of work */
#define GC_CALCULATE_MAJOR_SLICE 0
void caml_major_collection_slice (intnat);
void caml_finish_sweeping(void);
void caml_finish_marking (void);
int caml_init_major_gc(caml_domain_state*);
void caml_teardown_major_gc(void);
void caml_darken(void*, value, volatile value* ignored);
void caml_darken_cont(value);
void caml_mark_root(value, value*);
void caml_mark_roots_stw(int, caml_domain_state **);
void caml_finish_major_cycle(int force_compaction);
void caml_init_major_pacing (void);
/* Reset any internal accounting the GC uses to set collection pacing.
 * For use at times when we have disturbed the usual pacing, for
 * example, after any synchronous major collection.
 */
void caml_reset_major_pacing(bool add_overhead);
#ifdef DEBUG
int caml_mark_stack_is_empty(void);
#endif
void caml_orphan_ephemerons(caml_domain_state*);
void caml_orphan_finalisers(caml_domain_state*);

/* This variable is only written with the world stopped,
   so it need not be atomic */
extern uintnat caml_major_cycles_completed;

Caml_inline void caml_update_major_allocated_words(
  caml_domain_state *self, intnat words, int direct
) {
  self->allocated_words += words;
  if (direct) {
    self->allocated_words_direct += words;
  }
  if (self->gc_policy & CAML_GC_RAMP_UP) {
    self->allocated_words_suspended += words;
  }
}

#endif /* CAML_INTERNALS */

#endif /* CAML_MAJOR_GC_H */
