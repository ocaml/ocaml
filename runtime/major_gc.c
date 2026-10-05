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

#define CAML_INTERNALS

#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <stdbool.h>

#include "caml/addrmap.h"
#include "caml/camlatomic.h"
#include "caml/config.h"
#include "caml/codefrag.h"
#include "caml/domain.h"
#include "caml/runtime_events.h"
#include "caml/fail.h"
#include "caml/fiber.h"
#include "caml/finalise.h"
#include "caml/globroots.h"
#include "caml/gc_stats.h"
#include "caml/memory.h"
#include "caml/memprof.h"
#include "caml/mlvalues.h"
#include "caml/platform.h"
#include "caml/roots.h"
#include "caml/signals.h"
#include "caml/shared_heap.h"
#include "caml/startup_aux.h"
#include "caml/weak.h"

/* The mark stack will be pruned if it grows bigger than
   1/caml_mark_stack_prune_factor of the domain's major heap size */
atomic_uintnat caml_mark_stack_prune_factor = 32;

/* This variable is only written with the world stopped, so it need not be
   atomic */
uintnat caml_major_cycles_completed = 0;

/* [num_domains_to_sweep] records the number of domains to sweep in the current
   major cycle. The number is set to the [num_domains_in_stw] at the start of
   the cycle and _strictly decreases_ to 0.

   Domains created in a given cycle will not have any sweep work in that cycle.
   Sweep changes GARBAGE coloured objects in the domain's own pools to FREE
   (not a distinct colour; object header is set to 0) and adds them to the free
   list. No object will have the GARBAGE colour in the domain's own pools since
   the domain starts with an empty pool with no objects and new objects are
   allocated with colour MARKED. Hence, they do not affect
   [num_domains_to_sweep].

   Terminating domains terminate after sweeping is complete for their domain.
   */
static atomic_uintnat num_domains_to_sweep;

/* [num_domains_to_mark] records the number of domains to mark in the current
   major cycle. The number is set to the [num_domains_in_stw] at the start of
   the cycle. The value of [num_domains_to_mark] may decrease or increase.

   [num_domains_to_mark] may grow larger than the value of [num_domains_in_stw]
   at the start of the cycle. This is because [caml_modify] may push a block
   into a potentially empty mark stack of the newly spawned domain.

   Terminating domains empty their mark stack before terminating. */
static atomic_uintnat num_domains_to_mark;

/* [num_domains_to_ephe_sweep] is set to the [participating_count] at the start
   of the [Phase_sweep_ephe] and strictly decreases. */
static atomic_uintnat num_domains_to_ephe_sweep;

/* [num_domains_to_final_update_first] and [num_domains_to_final_update_last]
   are initialised to [num_domains_in_stw] at the start of the cycle. Whenever
   a domain finishes processing its first or last finalisers, it decrements the
   appropriate counter.

   Newly created domains increment both counters. A terminating domain
   orphans its finalisers and then decrements the counters. The counters
   also increase when some orphaned finalisers are adopted by a terminating
   domain that had orphaned its finalisers. See [caml_final_domain_terminate]
   and [adopt_orphaned_work]. */
static atomic_uintnat num_domains_to_final_update_first;
static atomic_uintnat num_domains_to_final_update_last;

/* When domains terminate, they will orphan their finalisers. As mentioned in
   the comment attached to [num_domains_to_final_update_*] counters, a domain
   will decrement the counters when the corresponding finalisers are processed
   for that domain. We would like to preserve this invariant when adopting
   orphaned finalisers. To this end, we orphan and adopt finalisers only in
   [Phase_sweep_main] or [Phase_sweep_and_mark_main] when
   [num_domains_to_final_update_*] counters have not been decremented
   for the domain yet.

   [num_domains_orphaning_finalisers] keeps a count of the number of domains
   currently orphaning finalisers. This counter is only used in the
   [Phase_sweep_and_mark_main] to determine whether to proceed to
   [Phase_mark_final]. If domains are currently orphaning finalisers, we remain
   in [Phase_sweep_and_mark_main] so that the orphaned finalisers can be
   adopted before moving onto [Phase_mark_final] where the [GC.finalise]
   (finalise first) finalisers are processed. */
static atomic_uintnat num_domains_orphaning_finalisers = 0;

gc_phase_t caml_gc_phase;

/* The caml_gc_phase global is only ever updated at the end of the STW
   section, by the last domain leaving a barrier. This means that no
   synchronization is required on most accesses.

   We know of two situations in the runtime that could run in parallel
   with a phase update, and cannot safely access the gc phase:

   - The caml_domain_terminate logic runs after the thread has un-registered
     itself as a STW participant, so it may race with a STW section.
     Note: caml_domain_terminate doesn't do any GC work after un-registering.

   - Opportunistic collections may happen while a domain is waiting on
     a STW barrier, so it might race with the code running inside
     another in-STW barrier. (It is possible that a deeper analysis of
     the current runtime code would in fact rule out such a race, but
     it is simpler to avoid phase accesses during opportunistic
     collections.)
     Note: this cannot happen because caml_gc_phase is only ever
     changed in the final phase of the STW barrier when all other
     participants are blocked on the barrier.
 */

Caml_inline char caml_gc_phase_char(void) {
  switch (caml_gc_phase) {
    case Phase_sweep_main:
      return 'S';
    case Phase_sweep_and_mark_main:
      return 'M';
    case Phase_mark_final:
      return 'F';
    case Phase_sweep_ephe:
      return 'E';
    default:
      return 'U';
  }
}

static bool is_complete_phase_sweep_and_mark_main (void);
static bool is_complete_phase_mark_final (void);
static bool is_complete_phase_sweep_ephe (void);

static bool is_complete_last_phase (void) {
  return is_complete_phase_sweep_ephe();
}

/*******************************************************************************
 * Prefetching
 ******************************************************************************/

#define PREFETCH_BUFFER_SIZE  (1 << 8)
#define PREFETCH_BUFFER_MIN   64 /* keep pb at least this full */
#define PREFETCH_BUFFER_MASK  (PREFETCH_BUFFER_SIZE - 1)

typedef struct prefetch_buffer {
  uintnat enqueued;
  uintnat dequeued;
  uintnat waterline;
  value   buffer[PREFETCH_BUFFER_SIZE];
} prefetch_buffer_t;

Caml_inline bool pb_full(const prefetch_buffer_t *pb)
{
  return pb->enqueued == (pb->dequeued + PREFETCH_BUFFER_SIZE);
}

Caml_inline uintnat pb_size(const prefetch_buffer_t *pb)
{
  return pb->enqueued - pb->dequeued;
}

Caml_inline bool pb_above_waterline(const prefetch_buffer_t *pb)
{
  return ((pb->enqueued - pb->dequeued) > pb->waterline);
}

Caml_inline void pb_drain_mode(prefetch_buffer_t *pb)
{
  pb->waterline = 0;
}

Caml_inline void pb_fill_mode(prefetch_buffer_t *pb)
{
  pb->waterline = PREFETCH_BUFFER_MIN;
}

Caml_inline void pb_push(prefetch_buffer_t* pb, value v)
{
  CAMLassert(Is_block(v));
  CAMLassert(!Is_young(v));
  CAMLassert(v != Debug_free_major);
  CAMLassert(pb->enqueued < pb->dequeued + PREFETCH_BUFFER_SIZE);

  pb->buffer[pb->enqueued & PREFETCH_BUFFER_MASK] = v;
  pb->enqueued += 1;
}

Caml_inline value pb_pop(prefetch_buffer_t *pb)
{
  CAMLassert(pb->enqueued > pb->dequeued);

  value v = pb->buffer[pb->dequeued & PREFETCH_BUFFER_MASK];
  pb->dequeued += 1;
  return v;
}

Caml_inline void prefetch_block(value v)
{
  /* Prefetch a block so that scanning it later avoids cache misses.
     We will access at least the header, but we don't yet know how
     many of the fields we will access - the block might be already
     marked, not scannable, or very short. The compromise here is to
     prefetch the header and the first few fields.

     We issue two prefetches, with the second being a few words ahead
     of the first. Most of the time, these will land in the same
     cacheline, be coalesced by hardware, and so not cost any more
     than a single prefetch. Two memory operations are issued only
     when the two prefetches land in different cachelines.

     In the case where the block is not already in cache, and yet is
     already marked, not markable, or extremely short, then we waste
     somewhere between 1/8-1/2 of a prefetch operation (in expectation,
     depending on alignment, word size, and cache line size), which is
     cheap enough to make this worthwhile.

     The prefetches are prefetchr (read), not prefetchw (write). The
     major GC often writes mark bits but is readonly if no marking
     need be done (because a block is already marked, or statically
     allocated). In such cases, a prefetchw causes contention. */
  caml_prefetchr((const void *)Hp_val(v));
  caml_prefetchr((const void *)&Field(v, 3));
}

/*******************************************************************************
 * Handling work counters
 ******************************************************************************/

static uintnat mark_work_done_between_slices(void)
{
  uintnat work = Caml_state->mark_work_done_between_slices;
  Caml_state->mark_work_done_between_slices = 0;
  return work;
}

static uintnat sweep_work_done_between_slices(void)
{
  uintnat work = Caml_state->sweep_work_done_between_slices;
  Caml_state->sweep_work_done_between_slices = 0;
  return work;
}

/*******************************************************************************
 * Ephemerons
 ******************************************************************************/

/* Ephemerons are a generalization of weak pointers. See
 * weak.[ch]. This is a potted summary of ephemeron semantics:
 *
 *     Each ephemeron is a block, and has a number of keys and a
 *     single data value, all of which may be blocks.  An ephemeron
 *     does not keep its keys alive. An ephemeron keeps its data value
 *     alive iff the ephemeron itself, and _all_ of its keys, are
 *     alive.
 *
 * Each domain maintains two linked lists, "todo" and "live", which
 * together include all ephemerons created by that domain (or adopted
 * from another domain which has since terminated). New ephemerons are
 * created on a domain's "live" list. At the start of marking, the
 * domain moves its "live" list to its "todo" list.
 *
 * During marking, a domain may scan its "todo list" in order to mark
 * each ephemeron's data value if the ephemeron and all of its keys
 * are marked. This scanning process is called "ephemeron marking"
 * (although in fact the marking it does is of the _data values_ of
 * the ephemerons). If an ephemeron's data value is marked in this
 * process, the ephemeron is moved to the "live" list.
 *
 * If this "ephemeron marking" does mark a data value block, that
 * block may itself be an ephemeron or an ephemeron key, or cause
 * further marking including an ephemeron or key. So that may change
 * the fate of an ephemeron (whether its data value survives),
 * including one which has previously been examined during ephemeron
 * marking by this or another domain. Thus, whichever domain owns
 * _that_ ephemeron must scan its "todo" list again.
 *
 * For this reason, ephemeron marking in each major GC cycle proceeds
 * in a number of "rounds". A new round is begun whenever a domain
 * empties its mark stack. Ephemeron marking for a major GC cycle can
 * only be concluded when every domain with ephemerons to mark reaches
 * the end of ephemeron marking _for the same round_, without newly
 * marking anything on that round.
 *
 * This process necessarily terminates as (a) it can only change
 * blocks from unmarked to marked, (b) the heap is finite, and (c) a
 * new round is only begun by marking at least one block. In practice
 * it terminates very quickly.
 *
 * Whenever a domain starts ephemeron marking, it starts in "the
 * current round" - the round most recently begun by any domain
 * emptying its mark stack. If all a domain's ephemeron's data values
 * survive, so its "todo" list is empty, it doesn't need to do any more
 * ephemeron marking on any round.
 *
 * Ephemeron marking is incremental, concurrent, and parallel. Each
 * domain has a "cursor" to record its current position on its own
 * "todo" list.
 *
 * After ephemeron marking is complete, all marking for this major GC
 * cycle is complete: the fate of all blocks on the heap has been
 * determined. Then, in `Phase_sweep_ephe`, each domain performs
 * "ephemeron sweeping" by iterating through all its ephemerons
 * again. Any ephemeron block which is not marked is discarded; all
 * surviving ephemerons are cleaned (removing keys which are not
 * marked, and data values if they have any unmarked keys). Ephemeron
 * sweeping cannot mark blocks so does not need to take place in
 * rounds.
 *
 * Remark: if the data of ephemeron A is found to be alive before the
 * data of ephemeron B in the current major GC cycle, then A will
 * occur before B in the todo list for the next cycle. In other words,
 * ephemerons dynamically get sorted in dependency order, which
 * reduces the number of rounds necessary.
 * In the details, this dependency order is preserved because
 * `ephe_mark()` pushes the element of `todo` into `live`, which
 * reverses their order, but then `ephe_sweep()` moves `live` into
 * `todo` and pushes them into `live` again, which reverses their
 * order a second time.
*/

extern value caml_ephe_none; /* See weak.c */

static struct {
  atomic_uintnat num_domains_todo;
  /* Number of domains that have a non-empty todo list for ephemeron marking.
   * (unspecified outside the marking phase) */

  atomic_uintnat round;
  /* Current ephemeron round number */

  atomic_uintnat num_domains_done;
  /* Number of domains that have a non-empty todo list for ephemeron marking,
   * but have completed the current ephemeron marking round.
   * See [has_completed_last_ephe_round]. */

} ephe_round_info;
/* In the first major cycle, there is no ephemeron marking to be done. */

/* ephe_round_info is always updated with the critical section protected by
 * ephe_lock or in the global barrier. However, the fields may be read without
 * the lock. */
static caml_plat_mutex ephe_lock = CAML_PLAT_MUTEX_INITIALIZER;

/* Global (not per-domain) preparation work for ephemeron marking. */
static void global_prepare_for_ephe_marking (int num_domains_in_stw) {
  caml_atomic_counter_init(&ephe_round_info.num_domains_done, 0);
  caml_atomic_counter_init(&ephe_round_info.num_domains_todo,
                           num_domains_in_stw);
  caml_atomic_counter_init(&ephe_round_info.round, 1);
}

/* Prepare to mark ephemerons by making all 'live' ephes become 'todo' */
static void prepare_for_ephe_marking(caml_domain_state *domain)
{
  CAMLassert(domain->ephe_info->todo == (value) NULL);
  domain->ephe_info->todo = domain->ephe_info->live;
  domain->ephe_info->live = (value) NULL;
  domain->ephe_info->round = 0;
  domain->ephe_info->cursor.todop = NULL;
  domain->ephe_info->cursor.round = 0;

  if (!domain->ephe_info->todo) {
    caml_atomic_counter_decr(&ephe_round_info.num_domains_todo);
    CAMLassert(caml_atomic_counter_value(&ephe_round_info.num_domains_done) <=
               caml_atomic_counter_value(&ephe_round_info.num_domains_todo));
  }
}

/* Ownership of [ephe_lock] is required to call this function. */
static bool has_completed_last_ephe_round (caml_domain_state *domain_state)
{
  return (domain_state->ephe_info->round == ephe_round_info.round);
}

/* Move to the next global ephemeron round. Called when all domains
 * are done marking. */
static void ephe_next_round (void)
{
  caml_plat_lock_blocking(&ephe_lock);

  CAMLassert(caml_atomic_counter_value(&ephe_round_info.num_domains_done) <=
             caml_atomic_counter_value(&ephe_round_info.num_domains_todo));
  caml_atomic_counter_init(&ephe_round_info.num_domains_done, 0);
  (void)caml_atomic_counter_incr(&ephe_round_info.round);

  caml_plat_unlock(&ephe_lock);
}

/* Record that a domain's "todo" list has been empty during the
 * current major cycle. */

static void ephe_todo_list_emptied (caml_domain_state *domain_state)
{
  /* This function is intended to be used during ephemeron marking,
     not ephemeron sweeping. */
  CAMLassert (caml_ephe_marking_ongoing());

  caml_plat_lock_blocking(&ephe_lock);
  if (has_completed_last_ephe_round(domain_state)) {
    /* Undo the increment to [num_domains_done] */
    (void)caml_atomic_counter_decr(&ephe_round_info.num_domains_done);
  }
  (void)caml_atomic_counter_decr(&ephe_round_info.num_domains_todo);
  CAMLassert(caml_atomic_counter_value(&ephe_round_info.num_domains_done) <=
             caml_atomic_counter_value(&ephe_round_info.num_domains_todo));
  caml_plat_unlock(&ephe_lock);
}

/* Record that a domain finished ephemeron marking for the given
 * ephemeron round, without adding anything to its mark stack. */

static void record_ephe_marking_done (
  caml_domain_state *domain_state, uintnat round)
{
  CAMLassert (round <=
              caml_atomic_counter_value(&ephe_round_info.round));
  CAMLassert (domain_state->marking_done);

  if (round < caml_atomic_counter_value(&ephe_round_info.round)) {
    /* The world has already moved on to some other round */
    return;
  }

  /* Domain has finished marking ephemerons for the current round */
  caml_plat_lock_blocking(&ephe_lock);
  if (round == caml_atomic_counter_value(&ephe_round_info.round)) {
    /* Round hasn't just advanced. */
    domain_state->ephe_info->round = round;
    if (domain_state->ephe_info->todo) {
      (void)caml_atomic_counter_incr(&ephe_round_info.num_domains_done);
      CAMLassert(caml_atomic_counter_value(&ephe_round_info.num_domains_done) <=
                 caml_atomic_counter_value(&ephe_round_info.num_domains_todo));
    }
  }
  caml_plat_unlock(&ephe_lock);
}

/* Global (not per-domain) preparation work for ephemeron sweeping. */
static void global_prepare_for_ephe_sweeping (int participant_count)
{
  caml_atomic_counter_init(&num_domains_to_ephe_sweep, participant_count);
}

/* Prepare to sweep ephemerons by moving the ephemerons on the live
   list to the todo list. This is needed since the live list may
   contain ephemerons with unmarked keys, which need to be
   cleaned. */
static void prepare_for_ephe_sweeping (caml_domain_state *domain_state)
{
  domain_state->ephe_info->todo =
    caml_ephe_list_append(
      domain_state->ephe_info->todo,
      domain_state->ephe_info->live);
  domain_state->ephe_info->live = 0;

  /* If the todo list is empty, then the ephemeron has no sweeping work
   * to do. */
  if (domain_state->ephe_info->todo == 0) {
    (void)caml_atomic_counter_decr(&num_domains_to_ephe_sweep);
  }
}

enum mark_flag { MARK_DEFAULT, MARK_NO_FINISH };
static intnat mark(intnat budget, enum mark_flag flag);

// call this once after calling mark with MARK_NO_FINISH
static void mark_finish (void)
{
  (void)mark(1, MARK_DEFAULT);
}

#define EPHE_MARK_DEFAULT false
#define EPHE_MARK_FORCE_ALIVE true

/* Scan the 'todo' ephemeron list for the current domain, for
 * ephemeron round `round`, looking for data values which the
 * ephemeron preserves. Any such ephemerons are moved to the 'live'
 * list.
 *
 * If this domain has already scanned some ephemerons for this round,
 * continue from where it left off (using the cursor). Otherwise,
 * start from the head of the todo list.
 *
 * If `force_alive` is true (EPHE_MARK_FORCE_ALIVE) then mark all
 * ephemerons and their data values.
 *
 * Returns the remaining budget.
 */

static intnat ephe_mark (intnat budget, uintnat round,
                         /* Forces ephemerons and their data to be alive */
                         bool force_alive)
{
  value* prev_linkp;
  caml_domain_state* domain_state = Caml_state;
  size_t scanned = 0, preserved = 0;

  CAMLassert(caml_ephe_marking_ongoing());
  if (domain_state->ephe_info->cursor.round == round &&
      !force_alive) {
    prev_linkp = domain_state->ephe_info->cursor.todop;
  } else {
    prev_linkp = &domain_state->ephe_info->todo;
  }
  value next = *prev_linkp;
  bool must_mark_again = false;
  while (next != 0 && budget > 0) {

    /* TODO: this reproduces much of caml_ephe_clean; can we share code? */

    value ephe = next;
    next = Ephe_link(ephe);
    CAMLassert (Tag_val(ephe) == Abstract_tag);
    header_t hd = Hd_val(ephe);
    bool preserve_data = true;

    /* TODO: move to the 'live' list if the data value is already
     * marked? */

    if (force_alive)
      caml_darken (domain_state, ephe, 0);

    /* If ephemeron is unmarked, data is dead */
    if (is_unmarked(ephe)) preserve_data = false;

    mlsize_t i, size = Wosize_hd(hd);
    for (i = CAML_EPHE_FIRST_KEY; i < size; i++) {
      if (!preserve_data) break;
      value key = Field(ephe, i);
    ephemeron_again:
      if (key != caml_ephe_none && Is_block(key)) {
        if (Tag_val(key) == Forward_tag) {
          value f = Forward_val(key);
          if (Is_block(f)) {
            if (Tag_val(f) == Forward_tag || Tag_val(f) == Lazy_tag ||
                Tag_val(f) == Forcing_tag || Tag_val(f) == Double_tag) {
              /* Do not short-circuit the pointer */
            } else {
              Field(ephe, i) = key = f;
              goto ephemeron_again;
            }
          }
        } else if (Tag_val (key) == Infix_tag) {
          key -= Infix_offset_val (key);
        }
        /* Ephemerons with young keys cannot be in the todo set because
           they were allocated after last minor GC, which is after the
           start of the major GC cycle.
           Weak arrays can have young keys but they have no data, so it
           doesn't matter whether we decide to erase their data.
        */
        CAMLassert (!Is_young(key) || Ephe_data(ephe) == caml_ephe_none);
        if (is_unmarked (key))
          preserve_data = false;
      }
    }
    /* TODO: budget. The right thing is not obvious. See ocaml/ocaml#14610. */

    if (force_alive) preserve_data = true;

    if (preserve_data) {
      value data = Ephe_data(ephe);
      if (data != caml_ephe_none && Is_block(data)) {
        caml_darken (domain_state, data, 0);
        if (!domain_state->marking_done) {
          /* We try to mark the data fully (as budget allows); this
             can mark the keys of some ephemerons that are later in
             the todo list, which would otherwise have to wait for the
             next round.
             This is important in the happy path where ephemerons occur
             in the list in dependency order, so a single round suffices
             to mark all the live ones.
          */
          budget = mark(budget, MARK_NO_FINISH);
          must_mark_again = true;
        }
      }
      /* Move to 'live' list */
      caml_ephe_list_cons_inplace(ephe, &domain_state->ephe_info->live);
      /* Remove from 'todo' list */
      *prev_linkp = next;

      ++ preserved;
    } else {
      /* Leave this ephemeron on the 'todo' list */
      prev_linkp = &Ephe_link(ephe);
    }
    ++ scanned;
  }

  if (must_mark_again) {
    CAMLassert(!domain_state->marking_done);
    mark_finish();
  }

  caml_gc_log
  ("Mark Ephemeron: %s. Ephemeron round=%"CAML_PRIuNAT
   " examined=%" CAML_PRIuSZT " preserved=%" CAML_PRIuSZT " ",
   domain_state->ephe_info->cursor.round == round ?
     "Continued from cursor" : "Discarded cursor",
   round, scanned, preserved);

  domain_state->ephe_info->cursor.round = round;
  domain_state->ephe_info->cursor.todop = prev_linkp;

  return budget;
}

static intnat ephe_sweep (caml_domain_state* domain_state, intnat budget)
{
  CAMLassert (caml_gc_phase == Phase_sweep_ephe);

  while (domain_state->ephe_info->todo != 0 && budget > 0) {
    /* pop the first ephemeron from the todo list */
    value ephe = caml_ephe_list_pop(&domain_state->ephe_info->todo);

    CAMLassert (Tag_val(ephe) == Abstract_tag);
    if (is_unmarked(ephe)) {
      /* The whole ephemeron is dead; simply drop it. Do not decrease
         budget, as explained in the GC control loop design document. */
    } else {
      caml_ephe_clean(ephe);
      /* Move to live list */
      caml_ephe_list_cons_inplace(ephe, &domain_state->ephe_info->live);
      budget -= Whsize_val(ephe);
    }
  }
  return budget;
}

/*******************************************************************************
 * Orphaning and adoption
 ******************************************************************************/

/* These are biased data structures left over from terminating domains.

   Synchronization:
   - operations that mutate the structure
     (adding new orphaned values or adopting orphans)
     are protected from each other using [orphaned_lock];
     this is simpler than using atomic lists, and not performance-sensitive
   - the read-only function [no_orphaned_work()] uses atomic accesses
     to avoid taking a lock (it is called more often)
 */
static struct {
  value _Atomic ephe_list_live;
  struct caml_final_info * _Atomic final_info;
} orph_structs = {0, NULL};

static caml_plat_mutex orphaned_lock = CAML_PLAT_MUTEX_INITIALIZER;

#ifdef DEBUG
static void orph_ephe_list_verify_status (int status)
{
  caml_plat_lock_blocking(&orphaned_lock);

  value v = orph_structs.ephe_list_live;

  while (v) {
    CAMLassert (Tag_val(v) == Abstract_tag);
    CAMLassert (Has_status_val(v, status));
    v = Ephe_link(v);
  }
  caml_plat_unlock(&orphaned_lock);
}
#endif

static void commit_major_slice_work(intnat);

void caml_orphan_ephemerons (caml_domain_state* domain_state)
{
  CAMLassert (caml_gc_phase != Phase_sweep_main);

  struct caml_ephe_info* ephe_info = domain_state->ephe_info;
  if (ephe_info->todo == 0 &&
      ephe_info->live == 0)
    return;

  if (caml_ephe_marking_ongoing()) {
    if (ephe_info->todo) {
      /* Force all ephemerons and their data on todo list to be alive */
      while (ephe_info->todo) {
        ephe_mark(100000, 0, EPHE_MARK_FORCE_ALIVE);
      }
      ephe_todo_list_emptied (domain_state);
    }
  } else if (caml_gc_phase == Phase_sweep_ephe) {
    if (ephe_info->todo) {
      /* Ensure that the ephemerons of this domain are swept/cleaned, in
         case they stay orphaned until the next GC cycle. This mirrors
         the logic in [major_collection_slice] for [Phase_sweep_ephe]. */
      while (ephe_info->todo) {
        intnat budget = 100000;
        intnat leftover = ephe_sweep(domain_state, budget);
        commit_major_slice_work(budget - leftover);
      }
      (void)caml_atomic_counter_decr(&num_domains_to_ephe_sweep);
    }
  } else {
    /* other phases do not use a ephemeron todo-list */
    CAMLassert(ephe_info->todo == 0);
  }
  CAMLassert (ephe_info->todo == 0);

  if (ephe_info->live) {
    value live_tail = caml_ephe_list_tail(ephe_info->live);

    caml_plat_lock_blocking(&orphaned_lock);
    orph_structs.ephe_list_live = caml_ephe_list_append_seg(
      ephe_info->live, live_tail, orph_structs.ephe_list_live);
    ephe_info->live = 0;
    caml_plat_unlock(&orphaned_lock);
  }

  CAMLassert (ephe_info->live == 0);
  CAMLassert (ephe_info->todo == 0);
}

void caml_orphan_finalisers (caml_domain_state* domain_state)
{
  struct caml_final_info* f = domain_state->final_info;

  if (f->todo_head != NULL || f->first.size != 0 || f->last.size != 0) {
    /* have some final structures */
    (void)caml_atomic_counter_incr(&num_domains_orphaning_finalisers);
    /* At present, we only call this function (during
     * domain_terminate) after caml_finish_marking(), so should be in
     * Phase_sweep_and_mark_main. However, we shouldn't rely on that;
     * if we're not in a mark/sweep phase then we should force the
     * current cycle into one. */
    if (caml_gc_phase != Phase_sweep_main &&
        caml_gc_phase != Phase_sweep_and_mark_main) {
      /* Force a major GC cycle to simplify constraints for orphaning
         finalisers. See note attached to the declaration of
         [num_domains_orphaning_finalisers] variable in major_gc.c */
      caml_finish_major_cycle(0);
    }
    CAMLassert(caml_gc_phase == Phase_sweep_main ||
               caml_gc_phase == Phase_sweep_and_mark_main);
    CAMLassert (!f->updated_first);
    CAMLassert (!f->updated_last);

    /* Add the finalisers to [orph_structs] */
    caml_plat_lock_blocking(&orphaned_lock);
    f->next = orph_structs.final_info;
    orph_structs.final_info = f;
    caml_plat_unlock(&orphaned_lock);

    /* Create a dummy final info */
    f = domain_state->final_info = caml_alloc_final_info();
    (void)caml_atomic_counter_decr(&num_domains_orphaning_finalisers);
  }

  /* [caml_orphan_finalisers] is called in a while loop in
     [caml_domain_terminate].
     We take care to decrement the [num_domains_to_final_update*] counters only
     if we have not already decremented them for the current cycle. */
  if(!f->updated_first) {
    (void)caml_atomic_counter_decr(&num_domains_to_final_update_first);
    f->updated_first = 1;
  }
  if(!f->updated_last) {
    (void)caml_atomic_counter_decr(&num_domains_to_final_update_last);
    f->updated_last = 1;
  }
}

static int no_orphaned_work (void)
{
  return
    atomic_load_acquire(&orph_structs.ephe_list_live) == 0 &&
    atomic_load_acquire(&orph_structs.final_info) == NULL;
}

static void adopt_orphaned_work (void)
{
  caml_domain_state* domain_state = Caml_state;
  value orph_ephe_list_live;
  struct caml_final_info *f, *myf, *temp;

  /* There is no point for a terminating domain to adopt, unless it is the last
     one (runtime shutting down). */
  if (caml_domain_is_terminating() && !caml_domain_alone())
    return;

#ifdef DEBUG
  /* We mark ephemerons before orphaning them,
     and always re-adopt them during the same cycle. */
  orph_ephe_list_verify_status(caml_global_heap_state.MARKED);
#endif

  if (no_orphaned_work())
    return;

  caml_plat_lock_blocking(&orphaned_lock);

  orph_ephe_list_live = orph_structs.ephe_list_live;
  orph_structs.ephe_list_live = 0;

  f = orph_structs.final_info;
  orph_structs.final_info = NULL;

  caml_plat_unlock(&orphaned_lock);

  if (orph_ephe_list_live) {
    caml_ephe_list_append_inplace(
      orph_ephe_list_live,
      &domain_state->ephe_info->live);
  }

  while (f != NULL) {
    myf = domain_state->final_info;

    if (myf->updated_first){
      (void)caml_atomic_counter_incr(&num_domains_to_final_update_first);
      myf->updated_first = 0;
    }
    if (myf->updated_last){
      (void)caml_atomic_counter_incr(&num_domains_to_final_update_last);
      myf->updated_last = 0;
    }

    if (f->todo_head) {
      /* Adopt the finalising set. */
      if (myf->todo_tail == NULL) {
        CAMLassert(myf->todo_head == NULL);
        myf->todo_head = f->todo_head;
        myf->todo_tail = f->todo_tail;
      } else {
        myf->todo_tail->next = f->todo_head;
        myf->todo_tail = f->todo_tail;
      }
    }

    /* Adopt the finalisable set */
    if (f->first.young > 0) {
      caml_final_merge_finalisable (&f->first, &myf->first);
    }
    if (f->last.young > 0) {
      caml_final_merge_finalisable (&f->last, &myf->last);
    }

    temp = f;
    f = f->next;
    caml_stat_free (temp);
  }
}

/***********************************************************************
 * Pacing
 ***********************************************************************/

/* These counters keep track of how many words were allocated and
   how many of these allocations have been compensated by GC work.
   `alloc_counter` increases when we allocate: the number of words allocated
   is added to this counter.
   `work_counter` increases when the GC has done some work.
   The difference between the two is how much the GC is lagging behind
   (or in advance of) allocations.
   These counters can wrap around (see function `diffmod`) as long as they
   don't get too far apart.
*/
typedef struct {
  atomic_uintnat on_heap;
  atomic_uintnat off_heap;
  atomic_uintnat ephe;
} atomic_alloc_counter;
static atomic_alloc_counter alloc_counter;
static atomic_alloc_counter work_counter;

/* Total work done by the latest sweep phase, in units of allocations.
   Not atomic because it is only accessed in stw.
   This is used to set the idle phase length when restarting after a
   synchronous major GC.
*/
static uintnat latest_sweep_allocs;

/* Small-memory mode: at the end of sweeping, we will not switch to
   Phase_mark_and_sweep_main (and thus will stay in idle mode) until
   work_counter.on_heap+work_counter.off_heap has reached this value. */
static atomic_uintnat work_counter_min_before_mark;

/* Numbering the pacing phases */
typedef enum pacing_phase { pp_sweep = 0, pp_mark, pp_ephe } pacing_phase;
#define PP_NUM_PHASES 3

/* Circular buffer that holds the gc-work-done-in-advance and the
   alloc-counters-at-start-of-phase for the current pacing phase
   and the previous 2 pacing phases.
*/
static struct {
  atomic_double advance_work;
  caml_alloc_counter alloc_at_phase_start;
} pacing_ring [PP_NUM_PHASES];

static inline pacing_phase pp_next (pacing_phase p)
{
  return (p + 1) % PP_NUM_PHASES;
}

static inline pacing_phase pp_phase (void)
{
  switch (caml_gc_phase){
  case Phase_sweep_main: return pp_sweep;
  case Phase_sweep_and_mark_main: return pp_mark;
  case Phase_mark_final: return pp_mark;
  case Phase_sweep_ephe: return pp_ephe;
  }
  CAMLunreachable();
}

static void advance_pacing_ring (pacing_phase p)
{
  /* Make alloc_counter catch up if it is too much behind. */
  caml_alloc_counter *c = &pacing_ring[p].alloc_at_phase_start;
  if (c->on_heap > work_counter.on_heap) work_counter.on_heap = c->on_heap;
  if (c->off_heap > work_counter.off_heap) work_counter.off_heap = c->off_heap;
  if (c->ephe > work_counter.ephe) work_counter.ephe = c->ephe;

  /* update pacing ring */
  pacing_ring[p].advance_work = 0;
  Caml_ac_assign(*c, alloc_counter);
}

/* TODO find the right value for sigma. */
static double pp_sigma = 4.0;

/* Mutex to protect the following variables from concurrent updates. */
static caml_plat_mutex pp_lock = CAML_PLAT_MUTEX_INITIALIZER;

  /* Overhead settings for the major GC. */
  static caml_gc_pacing_params pp;

  /* Variables derived from the settings.
     See https://github.com/damiendoligez/gc-pacing with the following key:
     ' -> 1
     '' -> 2
     s -> pp_c[pp_sweep]
     m -> pp_c[pp_mark]
     w -> pp_c[pp_ephe]
  */
  static double pp_beta, pp_beta2, pp_gamma;
  static double pp_c[PP_NUM_PHASES], pp_c1[PP_NUM_PHASES], pp_c2[PP_NUM_PHASES];

/* end mutex */
atomic_uintnat caml_small_heap_limit = Small_heap_limit_def;
#define pp_Jdot caml_small_heap_limit

caml_gc_pacing_params caml_get_pacing_params (void)
{
  caml_gc_pacing_params res;
  caml_plat_lock_blocking (&pp_lock);
  res = pp;
  caml_plat_unlock (&pp_lock);
  return res;
}

void caml_set_pacing_params (caml_gc_pacing_params p)
{
  caml_plat_lock_blocking (&pp_lock);
  pp = p;
  pp_beta = pp.percent_free / 100.0;
  pp_beta2 = pp.ephe_percent_free / 100.0;
  pp_gamma = pp_beta2 / pp_beta * (pp_sigma + 1);
  double s = 1 + (2 * pp_sigma + 1) / pp_beta;
  pp_c[pp_sweep] = s;
  pp_c[pp_mark] = s / pp_sigma;
  pp_c[pp_ephe] = 2 * s / pp_gamma;
  double s1 = (2 * pp_sigma + 1) / pp_beta;
  pp_c1[pp_sweep] = s1;
  pp_c1[pp_mark] = s1 / pp_sigma;
  pp_c1[pp_ephe] = 2 * s1 / pp_gamma;
  double s2 = pp_sigma + 1;
  pp_c2[pp_sweep] = s2;
  pp_c2[pp_mark] = s2 / pp_sigma;
  pp_c2[pp_ephe] = 2 * s2 / pp_gamma + 1;
  caml_plat_unlock (&pp_lock);
  caml_gc_log("set GC pacing params: %"CAML_PRIuNAT" percent_free; %"
              CAML_PRIuNAT" ephe_percent_free; %g beta; %g beta''; %g gamma; "
              "%g s; %g m; %g w; %g s'; %g m'; %g w'; %g s''; %g m''; %g w''",
              pp.percent_free, pp.ephe_percent_free, pp_beta, pp_beta2,
              pp_gamma, pp_c[pp_sweep], pp_c[pp_mark], pp_c[pp_ephe],
              pp_c1[pp_sweep], pp_c1[pp_mark], pp_c1[pp_ephe],
              pp_c2[pp_sweep], pp_c2[pp_mark], pp_c2[pp_ephe]);
}

/***********************************************************************/

/* max and min functions */

static inline intnat max2 (intnat a, intnat b)
{
  if (a > b){
    return a;
  }else{
    return b;
  }
}

static inline intnat min2 (intnat a, intnat b)
{
  if (a < b){
    return a;
  }else{
    return b;
  }
}

/* Take two natural numbers n1 and n2 and let N = 2^{64}.
   Assume that n1 and n2 are not too far apart (less than N/2).
   Given unsigned numbers x1 = n1 modulo N and x2 = n2 modulo N, return
   the (signed) difference between n1 and n2.
*/
static inline intnat diffmod (uintnat x1, uintnat x2)
{
  return (intnat) (x1 - x2);
}

/* Initialize the counters for GC pacing.
   This is for use in caml_init_gc, when everything is still single-threaded.
*/
void caml_init_major_pacing (void)
{
  Caml_ac_clear (alloc_counter);
  Caml_ac_clear (work_counter);
  caml_gc_log ("work_counter: initialize to 0/0/0");
  latest_sweep_allocs = 0;
  work_counter_min_before_mark = caml_small_heap_limit;
  for (int i = 0; i < PP_NUM_PHASES; i++){
    pacing_ring[i].advance_work = 0;
    Caml_ac_clear (pacing_ring[i].alloc_at_phase_start);
  }
}

/* Reset the Idle phase target (work_counter_min_before_mark) after
 * a synchronous major GC.
 * add_overhead is true if the latest collection was fully synchronous
 * (with caml_gc_full_major) and thus the sweep phase counted only the
 * live data (with no floating garbage).
 */

void caml_reset_major_pacing(bool add_overhead)
{
  uintnat virtual_sweep_work = latest_sweep_allocs;
  uintnat w = work_counter.on_heap + work_counter.off_heap;
  if (add_overhead){
    virtual_sweep_work = (uintnat) (virtual_sweep_work * (1 + pp_beta));
  }
  work_counter_min_before_mark =
    w + max2 (virtual_sweep_work, caml_small_heap_limit);
}

/* The [log_events] parameter is used to disable writing to the ring
   to prevent spamming the ring with numerous events generated during
   an opportunistic GC slice.
 */
static void
update_major_slice_work(intnat howmuch,
                        bool log_events /* log events to the ring? */)
{
  caml_alloc_counter my_alloc_count;
  caml_alloc_counter my_alloc_direct_count;
  caml_alloc_counter my_alloc_suspended_count, my_alloc_resumed_count;
  caml_domain_state *d = Caml_state;

  /* Get the allocation counters since the last slice ... */
  my_alloc_count = *d->allocated_words;
  my_alloc_direct_count = *d->allocated_words_direct;
  my_alloc_suspended_count = *d->allocated_words_suspended;
  my_alloc_resumed_count = *d->allocated_words_resumed;

  /* ... and clear them. */
  Caml_ac_clear (*d->allocated_words);
  Caml_ac_clear (*d->allocated_words_direct);
  Caml_ac_clear (*d->allocated_words_suspended);
  Caml_ac_clear (*d->allocated_words_resumed);

  /* Transfer the domain-local allocation counters to the global counters,
     offset by the suspended/resumed counts. */
  atomic_fetch_add (&alloc_counter.on_heap,
    my_alloc_count.on_heap - my_alloc_suspended_count.on_heap
                           + my_alloc_resumed_count.on_heap);
  atomic_fetch_add (&alloc_counter.off_heap,
    my_alloc_count.off_heap - my_alloc_suspended_count.off_heap
                            + my_alloc_resumed_count.off_heap);
  atomic_fetch_add (&alloc_counter.ephe,
    my_alloc_count.ephe - my_alloc_suspended_count.ephe
                        + my_alloc_resumed_count.ephe);

  /* Update the domain's statistics and suspended-count difference. */
  d->stat_major_words += d->allocated_words->on_heap;
  Caml_ac_op (*d->current_ramp_up_allocated_words_diff,
              *d->current_ramp_up_allocated_words_diff, +,
              my_alloc_suspended_count);

  CAML_GC_MESSAGE(SLICESIZE, "allocated_words = %" CAML_PRIuNAT "/%"
                  CAML_PRIuNAT "/%" CAML_PRIuNAT "\n",
                  my_alloc_count.on_heap, my_alloc_count.off_heap,
                  my_alloc_count.ephe);
  CAML_GC_MESSAGE(SLICESIZE, "allocated_words_direct = %"
                  CAML_PRIuNAT "/%" CAML_PRIuNAT "/%" CAML_PRIuNAT "\n",
                  my_alloc_direct_count.on_heap, my_alloc_direct_count.off_heap,
                  my_alloc_direct_count.ephe);
  CAML_GC_MESSAGE(SLICESIZE, "allocated_words_suspended = %"
                  CAML_PRIuNAT "/%" CAML_PRIuNAT "/%" CAML_PRIuNAT "\n",
                  my_alloc_suspended_count.on_heap,
                  my_alloc_suspended_count.off_heap,
                  my_alloc_suspended_count.ephe);
  CAML_GC_MESSAGE(SLICESIZE, "allocated_words_resumed = %"
                  CAML_PRIuNAT "/%" CAML_PRIuNAT "/%" CAML_PRIuNAT "\n",
                  my_alloc_resumed_count.on_heap,
                  my_alloc_resumed_count.off_heap,
                  my_alloc_resumed_count.ephe);

  /* Update counters with work done in advance and work done between slices
     before computing the work to do for this slice. */
  commit_major_slice_work(0);

  if (howmuch == AUTO_TRIGGERED_MAJOR_SLICE ||
      howmuch == GC_CALCULATE_MAJOR_SLICE) {
    Caml_ac_assign(*d->slice_target, alloc_counter);
    d->slice_budget = 0;
  }else{
    /* forced or opportunistic GC slice with explicit quantity */
    /* slice_target is already reached */
    Caml_ac_assign(*d->slice_target, work_counter);
    d->slice_budget = howmuch;
  }

  caml_gc_log("Updated major work: [%c] "
              " %" CAML_PRIuNAT "/%" CAML_PRIuNAT "/%" CAML_PRIuNAT
                " allocated, "
              " %" CAML_PRIuNAT "/%" CAML_PRIuNAT "/%" CAML_PRIuNAT
                " allocated (direct), "
              " %" CAML_PRIuNAT "/%" CAML_PRIuNAT "/%" CAML_PRIuNAT
                " allocated (suspended), "
              " %" CAML_PRIuNAT "/%" CAML_PRIuNAT "/%" CAML_PRIuNAT
                " allocated (resumed), "
              " %" CAML_PRIuNAT "/%" CAML_PRIuNAT "/%" CAML_PRIuNAT
                " alloc counter, "
              " %" CAML_PRIuNAT "/%" CAML_PRIuNAT "/%" CAML_PRIuNAT
                " work counter, "
              " %" CAML_PRIuNAT "/%" CAML_PRIuNAT "/%" CAML_PRIuNAT
                " slice target, "
              " %" CAML_PRIdNAT " slice budget",
              caml_gc_phase_char(),
              my_alloc_count.on_heap, my_alloc_count.off_heap,
              my_alloc_count.ephe,
              my_alloc_direct_count.on_heap, my_alloc_direct_count.off_heap,
              my_alloc_direct_count.ephe,
              my_alloc_suspended_count.on_heap,
              my_alloc_suspended_count.off_heap,
              my_alloc_suspended_count.ephe,
              my_alloc_resumed_count.on_heap, my_alloc_resumed_count.off_heap,
              my_alloc_resumed_count.ephe,
              alloc_counter.on_heap, alloc_counter.off_heap, alloc_counter.ephe,
              work_counter.on_heap, work_counter.off_heap, work_counter.ephe,
              d->slice_target->on_heap, d->slice_target->off_heap,
              d->slice_target->ephe,
              d->slice_budget
              );

  if (log_events) {
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOCATED_ON_HEAP, my_alloc_count.on_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOCATED_OFF_HEAP, my_alloc_count.off_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOCATED_EPHE, my_alloc_count.ephe);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOCATED_DIRECT_ON_HEAP,
                    my_alloc_direct_count.on_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOCATED_DIRECT_OFF_HEAP,
                    my_alloc_direct_count.off_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOCATED_DIRECT_EPHE,
                    my_alloc_direct_count.ephe);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOCATED_SUSPENDED_ON_HEAP,
                    my_alloc_suspended_count.on_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOCATED_SUSPENDED_OFF_HEAP,
                    my_alloc_suspended_count.off_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOCATED_SUSPENDED_EPHE,
                    my_alloc_suspended_count.ephe);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOCATED_RESUMED_ON_HEAP,
                    my_alloc_resumed_count.on_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOCATED_RESUMED_OFF_HEAP,
                    my_alloc_resumed_count.off_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOCATED_RESUMED_EPHE,
                    my_alloc_resumed_count.ephe);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOC_ON_HEAP, alloc_counter.on_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOC_OFF_HEAP, alloc_counter.off_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_ALLOC_EPHE, alloc_counter.ephe);
    CAML_EV_COUNTER(EV_C_MAJOR_WORK_ON_HEAP, work_counter.on_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_WORK_OFF_HEAP, work_counter.off_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_WORK_EPHE, work_counter.ephe);
    CAML_EV_COUNTER(EV_C_MAJOR_SLICE_TARGET_ON_HEAP, d->slice_target->on_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_SLICE_TARGET_OFF_HEAP,
                    d->slice_target->off_heap);
    CAML_EV_COUNTER(EV_C_MAJOR_SLICE_TARGET_EPHE, d->slice_target->ephe);
    CAML_EV_COUNTER(EV_C_MAJOR_SLICE_BUDGET, d->slice_budget);
  }
}

#define Chunk_size 0x4000

typedef enum {
  Slice_uninterruptible,
  Slice_interruptible,
  Slice_opportunistic
} collection_slice_mode;

static inline double translate (pacing_phase ph, intnat on, intnat off,
                                intnat ephe)
{
  return pp_c[ph] * on + pp_c1[ph] * off + pp_c2[ph] * ephe;
}

static intnat get_major_slice_work(collection_slice_mode mode){
  if (mode == Slice_interruptible && caml_incoming_interrupts_queued())
    return 0;

  /* calculate how much work remains to do for this slice */

  /* first alloc-driven bugdet */

  caml_domain_state *d = Caml_state;
  pacing_phase ph = pp_phase ();

  intnat d_on =
    max2(0, diffmod (d->slice_target->on_heap, work_counter.on_heap));
  intnat d_off =
    max2(0, diffmod (d->slice_target->off_heap, work_counter.off_heap));
  intnat d_ephe =
    max2(0, diffmod (d->slice_target->ephe, work_counter.ephe));

  /* It is very important to be rounding up here, otherwise the slice
     will stop just short of spending the bugdet and then loop for
     a long time on the remainder. */
  intnat budget = (intnat) ceil(translate(ph, d_on, d_off, d_ephe));

  /* The slice budget is the max of the alloc-driven budget and
     the explicit budget (d->slice_budget), and we return only one chunk
     of that amount. */

  intnat chunk_budget = min2(max2(budget, d->slice_budget), Chunk_size);

  CAML_GC_MESSAGE(SLICESIZE,
                  "compute slice budget: %"CAML_PRIdNAT" alloc-driven; %"
                  CAML_PRIdNAT" explicit; %"CAML_PRIdNAT" chunk;"
                  " %"CAML_PRIdNAT" on-heap; %"CAML_PRIdNAT" off-heap; %"
                  CAML_PRIdNAT" ephemeron; %d phase",
                  budget, d->slice_budget, chunk_budget, d_on, d_off, d_ephe,
                  (int) ph);

  return chunk_budget;
}

/* Translate back from GC work amount to allocation units.
   inputs:
   p = current GC phase
   w = amount of work to translate back
   diffs = difference between work counters and alloc counters
   outputs:
   diffs = translated amounts of work
   w = overflow work, if any
*/
static void translate_back (pacing_phase p, double *w,
                            caml_alloc_counter *diffs)
{
  intnat d_on = diffs->on_heap;
  intnat d_off = diffs->off_heap;
  intnat d_ephe = diffs->ephe;
  if (d_on < 0) d_on = 0;
  if (d_off < 0) d_off = 0;
  if (d_ephe < 0) d_ephe = 0;
  double diff_work = translate (p, d_on, d_off, d_ephe);
  CAMLassert (diff_work >= 0);
  if (diff_work > *w){
    double p = *w / diff_work;
    diffs->on_heap = (uintnat) (diffs->on_heap * p);
    diffs->off_heap = (uintnat) (diffs->off_heap * p);
    diffs->ephe = (uintnat) (diffs->ephe * p);
    *w = 0;
  }else{
    *w -= diff_work;
  }
}

/* Register the work done by a chunk of slice.
   Clear requested_global_major_slice if the work counter has caught up with
   the slice's target counter.
   Try to maintain the invariants:
   - advance_work > 0 => work_counter >= alloc_counter
   - work_counter <= alloc_counter
   However, unprotected concurrent access means we might overshoot by some
   small amount.
 */
static void commit_major_slice_work(intnat words_done)
{
  caml_domain_state *d = Caml_state;
  caml_alloc_counter diff;
  double w;

  CAML_GC_MESSAGE(SLICESIZE,
                  "Commit major slice work: [%c]  %"CAML_PRIdNAT" words_done",
                  caml_gc_phase_char (), words_done);

  uintnat local_work[PP_NUM_PHASES];
  local_work[pp_sweep] = sweep_work_done_between_slices();
  local_work[pp_mark] = mark_work_done_between_slices();
  local_work[pp_ephe] = 0;
  pacing_phase ph = pp_phase ();
  local_work[ph] += words_done;
  for (int i = 0; i < PP_NUM_PHASES; i++){
    /* Start with the oldest phase, finish with the current one. */
    ph = pp_next (ph);
    while (1){
      double adv = pacing_ring[ph].advance_work;
      w = local_work[ph] + adv;
      if (w == 0) break;
      atomic_alloc_counter wc = work_counter;
      atomic_alloc_counter ac = alloc_counter;
      Caml_ac_op(diff, ac, -, wc);
      translate_back (ph, &w, &diff);
      if (atomic_compare_exchange_weak
            (&pacing_ring[ph].advance_work, &adv, w)){
        (void)atomic_fetch_add (&work_counter.on_heap, diff.on_heap);
        (void)atomic_fetch_add (&work_counter.off_heap, diff.off_heap);
        (void)atomic_fetch_add (&work_counter.ephe, diff.ephe);
        CAML_GC_MESSAGE(SLICESIZE,
                        "Commit major slice work: %"CAML_PRIuNAT" on; %"
                        CAML_PRIuNAT" off; %"CAML_PRIuNAT" ephe",
                        diff.on_heap, diff.off_heap, diff.ephe);
        break;
      }
    }
  }

  diff.on_heap = d->slice_budget;
  diff.off_heap = 0;
  diff.ephe = 0;
  w = (double) words_done;
  translate_back (ph, &w, &diff);
  d->slice_budget -= diff.on_heap;

  if (diffmod (d->slice_target->on_heap, work_counter.on_heap) <= 0
      && diffmod (d->slice_target->off_heap, work_counter.off_heap) <= 0
      && diffmod (d->slice_target->ephe, work_counter.ephe) <= 0){
    /* We've done enough work by ourselves, no need to interrupt the other
       domains. */
    d->requested_global_major_slice = 0;
  }
}

/*******************************************************************************
 * Marking
 ******************************************************************************/

/* NB the MARK_STACK_INIT_SIZE must be larger than the number of objects
   that can be in a pool, see POOL_WSIZE */
#define MARK_STACK_INIT_SIZE (1 << 12)

/* The mark stack consists of two parts:
   1. the stack - a dynamic array of spans of fields that need to be marked, and
   2. the compressed stack - a bitset of fields that need to be marked.

   The stack is bounded relative to the heap size. When the stack
   overflows the bound, then entries from the stack are compressed and
   transferred into the compressed stack, expect for "large" entries,
   spans of more than BITS_PER_WORD entries, that are more compactly
   represented as spans and remain on the uncompressed stack.

   When the stack is empty, the compressed stack is processed.
   The compressed stack iterator marks the point up to which
   compressed stack entries have already been processed.
*/

typedef struct {
  value_ptr start;
  value_ptr end;
} mark_entry; /* represents fields in the span [start, end) */

struct mark_stack {
  mark_entry* stack;
  uintnat count;
  uintnat size;
  struct addrmap compressed_stack;
  addrmap_iterator compressed_stack_iter;
};

#ifdef DEBUG
#define Is_markable(v) \
    (CAMLassert (v != Debug_free_major), \
     Is_block(v) && !Is_young(v))
#else
#define Is_markable(v) (Is_block(v) && !Is_young(v))
#endif

/* Compressed mark stack

   We use a bitset, implemented as a hashtable storing word-sized
   integers (uintnat). Each integer represents a "chunk" of addresses
   that may or may not be present in the stack.
 */
static const uintnat chunk_mask = ~(uintnat)(BITS_PER_WORD-1);
static inline uintnat ptr_to_chunk(value_ptr ptr) {
  return ((uintnat)(ptr) / sizeof(value)) & chunk_mask;
}
static inline uintnat ptr_to_chunk_offset(value_ptr ptr) {
  return ((uintnat)(ptr) / sizeof(value)) & ~chunk_mask;
}
static inline value_ptr chunk_and_offset_to_ptr(uintnat chunk, uintnat offset) {
  return (value_ptr)((chunk + offset) * sizeof(value));
}

Caml_inline int add_addr(struct addrmap* amap, value_ptr ptr) {
  uintnat chunk = ptr_to_chunk(ptr);
  uintnat offset = ptr_to_chunk_offset(ptr);
  uintnat flag = (uintnat)1 << offset;
  int new_entry = 0;

  value* amap_pos = caml_addrmap_insert_pos(amap, chunk);

  if (*amap_pos == ADDRMAP_NOT_PRESENT) {
    new_entry = 1;
    *amap_pos = 0;
  }

  CAMLassert(ptr == chunk_and_offset_to_ptr(chunk, offset));

  if (!(*amap_pos & flag)) {
    *amap_pos |= flag;
  }

  return new_entry;
}

static void mark_stack_prune(struct mark_stack* stk)
{
  /* Since addrmap is (currently) using open address hashing, we cannot insert
     new compressed stack entries into an existing, partially-processed
     compressed stack. Thus, we create a new compressed stack and insert the
     unprocessed entries of the existing compressed stack into the new one. */
  uintnat old_compressed_entries = 0;
  struct addrmap new_compressed_stack = ADDRMAP_INIT;
  for (addrmap_iterator it = stk->compressed_stack_iter;
       caml_addrmap_iter_ok(&stk->compressed_stack, it);
       it = caml_addrmap_next(&stk->compressed_stack, it)) {
    value k = caml_addrmap_iter_key(&stk->compressed_stack, it);
    value v = caml_addrmap_iter_value(&stk->compressed_stack, it);
    caml_addrmap_insert(&new_compressed_stack, k, v);
    ++old_compressed_entries;
  }
  if (old_compressed_entries > 0) {
    caml_gc_log("Preserved %" CAML_PRIuNAT " compressed entries",
                old_compressed_entries);
  }
  caml_addrmap_clear(&stk->compressed_stack);
  stk->compressed_stack = new_compressed_stack;

  /* scan mark stack and compress entries */
  uintnat new_stk_count = 0, compressed_entries = 0, total_words = 0;
  for (uintnat i = 0; i < stk->count; i++) {
    mark_entry me = stk->stack[i];
    total_words += me.end - me.start;
    if (me.end - me.start > BITS_PER_WORD) {
      /* keep entry in the stack as more efficient and move to front */
      stk->stack[new_stk_count++] = me;
    } else {
      while(me.start < me.end) {
        compressed_entries += add_addr(&stk->compressed_stack,
                                       me.start);
        me.start++;
      }
    }
  }

  caml_gc_log("Compressed %" CAML_PRIuNAT " mark stack words into "
              "%" CAML_PRIuNAT " mark stack entries and "
              "%" CAML_PRIuNAT " compressed entries",
              total_words, new_stk_count,
              compressed_entries+old_compressed_entries);

  stk->count = new_stk_count;
  CAMLassert(stk->count < stk->size);

  /* setup the compressed stack iterator */
  stk->compressed_stack_iter = caml_addrmap_iterator(&stk->compressed_stack);
}

static void realloc_mark_stack (struct mark_stack* stk)
{
  mark_entry* new;
  uintnat mark_stack_large_bsize = 0;
  uintnat mark_stack_bsize = stk->size * sizeof(mark_entry);
  uintnat local_heap_bsize = caml_heap_size(Caml_state->shared_heap);
  uintnat factor = caml_mark_stack_prune_factor;

  /* When the mark stack might not increase, we count the large mark entries
     to adjust our allocation. This is needed because large mark stack entries
     will not compress and because we are using a domain local heap bound we
     need to fit large blocks into the local mark stack. See PR#11284 */
  if (factor > 0 && mark_stack_bsize >= local_heap_bsize / factor) {
    for (uintnat i = 0; i < stk->count; ++i) {
      mark_entry* me = &stk->stack[i];
      if (me->end - me->start > BITS_PER_WORD)
        mark_stack_large_bsize += sizeof(mark_entry);
    }
  }

  if (factor == 0 ||
      mark_stack_bsize - mark_stack_large_bsize < local_heap_bsize / factor) {
    uintnat target_bsize = (mark_stack_bsize - mark_stack_large_bsize) * 2
                              + mark_stack_large_bsize;
    caml_gc_log ("Growing mark stack to %" CAML_PRIuNAT "k bytes"
                 "(large block %" CAML_PRIuNAT "k bytes)\n",
                 target_bsize / 1024, mark_stack_large_bsize / 1024);

    new = (mark_entry*) caml_stat_resize_noexc ((char*) stk->stack,
                                                target_bsize);
    if (new != NULL) {
      stk->stack = new;
      stk->size = target_bsize / sizeof(mark_entry);
      return;
    }
    caml_gc_log ("No room for growing mark stack. Compressing..\n");
  }

  caml_gc_log ("Mark stack size is %" CAML_PRIuNAT " bytes (> major heap size "
               "of this domain %" CAML_PRIuNAT " bytes / 32). Compressing...\n",
               mark_stack_bsize,
               local_heap_bsize);
  mark_stack_prune(stk);
}

/* This function is used for reads that may race with a concurrent `caml_modify`
   from the mutator. Without this, TSan would flag it as a race (see section
   3.2 of comment in tsan.c); however, we have decided that these races are
   benign. We therefore use this function instead, ensuring that the read is
   not seen by TSan. */
static CAMLno_tsan
#if defined(WITH_THREAD_SANITIZER)
Caml_noinline
#endif
value volatile_load_uninstrumented(volatile value* p) {
  return *p;
}

Caml_inline void mark_stack_push_range(struct mark_stack* stk,
                                       value_ptr start, value_ptr end)
{
  mark_entry* me;

  if (stk->count == stk->size)
    realloc_mark_stack(stk);

  me = &stk->stack[stk->count++];
  me->start = start;
  me->end = end;
}

/* returns the work done by skipping unmarkable objects */
static intnat mark_stack_push_block(struct mark_stack* stk, value block)
{
  int i, end;
  uintnat block_wsz = Wosize_val(block), offset = 0;

  if (Tag_val(block) == Closure_tag) {
    /* Skip the code pointers and integers at beginning of closure;
       start scanning at the first word of the environment part. */
    offset = Start_env_closinfo(Closinfo_val(block));

    CAMLassert(offset <= Wosize_val(block)
      && offset >= Start_env_closinfo(Closinfo_val(block)));
  }

  CAMLassert(Has_status_val(block, caml_global_heap_state.MARKED));
  CAMLassert(Is_block(block));
  CAMLassert(!Is_young(block));
  CAMLassert(Tag_val(block) != Infix_tag);
  CAMLassert(Scannable_val(block));
  CAMLassert(Tag_val(block) != Cont_tag);

  /* Optimisation to avoid pushing small, unmarkable objects such as
     [Some 42] into the mark stack. */
  end = (block_wsz < 8 ? block_wsz : 8);

  for (i = offset; i < end; i++) {
    value v = volatile_load_uninstrumented(&Field(block, i));

    if (Is_markable(v))
      break;
  }

  if (i == block_wsz){
    /* nothing left to mark and credit header */
    return Whsize_wosize(block_wsz - offset);
  }

  mark_stack_push_range(stk,
                        Op_val(block) + i,
                        Op_val(block) + block_wsz);

  /* take credit for the work we skipped due to the optimisation.
     we will take credit for the header later as part of marking. */
  return i - offset;
}

/* This function shrinks the mark stack back to the MARK_STACK_INIT_SIZE size
   and is called at domain termination via caml_finish_marking. */
static void shrink_mark_stack (void)
{
  struct mark_stack* stk = Caml_state->mark_stack;
  uintnat init_stack_bsize = MARK_STACK_INIT_SIZE * sizeof(mark_entry);
  mark_entry* shrunk_stack;

  caml_gc_log ("Shrinking mark stack to %" CAML_PRIuNAT "k bytes\n",
               init_stack_bsize / 1024);

  shrunk_stack = (mark_entry*) caml_stat_resize_noexc ((char*) stk->stack,
                                              init_stack_bsize);
  if (shrunk_stack != NULL) {
    stk->stack = shrunk_stack;
    stk->size = MARK_STACK_INIT_SIZE;
  }else{
    caml_gc_log ("Mark stack shrinking failed");
  }
}

void caml_darken_cont(value cont);

/* Mark a single block's header. Lifted from the various marking
 * functions to ensure the lazy logic is consistently correct.
 * Return the final header value (whose colour and tag may have
 * changed). */

Caml_inline header_t mark_header(value block, header_t hd, status marked)
{
  header_t marked_hd;
again:
  marked_hd = With_status_hd(hd, marked);
  if (Tag_hd(hd) == Lazy_tag || Tag_hd(hd) == Forcing_tag) {
    /* To detect and mitigate a race against some other domain
     * short-circuiting a lazy block, we compare-and-swap */
    if (!atomic_compare_exchange_strong(Hp_atomic_val(block), &hd, marked_hd)) {
      hd = Hd_val(block);
      goto again;
    }
  } else {
    atomic_store_relaxed(Hp_atomic_val(block), marked_hd);
  }
  return marked_hd;
}

static void mark_slice_darken(struct mark_stack* stk, value child,
                              intnat* work)
{
  header_t chd;

  if (Is_markable(child)){

  /* This part of the code is duplicated in do_some_marking for performance
   * reasons.
   * Changes here should probably be reflected in do_some_marking. */
  /* Annotating an acquire barrier on the header because TSan does not see the
   * happens-before relationship established by address dependencies with
   * initializing writes in shared_heap.c allocation (#12894) */
    CAML_TSAN_ANNOTATE_HAPPENS_AFTER(Hp_val(child));
    chd = Hd_val(child);
    if (Tag_hd(chd) == Infix_tag) {
      child -= Infix_offset_hd(chd);
      chd = Hd_val(child);
    }
    CAMLassert(!Has_status_hd(chd, caml_global_heap_state.GARBAGE));
    if (Has_status_hd(chd, caml_global_heap_state.UNMARKED)){
      Caml_state->stat_blocks_marked++;
      if (Tag_hd(chd) == Cont_tag){
        caml_darken_cont(child);
        *work -= Wosize_hd(chd);
      } else {
        chd = mark_header(child, chd, caml_global_heap_state.MARKED);
        if(Scannable_hd(chd)) {
          *work -= mark_stack_push_block(stk, child);
        } else {
          *work -= Wosize_hd(chd);
        }
      }
    }
  }
}

Caml_noinline static intnat do_some_marking(struct mark_stack* stk,
                                            intnat budget) {
  prefetch_buffer_t pb = { .enqueued = 0, .dequeued = 0,
                           .waterline = PREFETCH_BUFFER_MIN };
  mark_entry me;
  /* These global values are cached in locals,
     so that they can be stored in registers */
  struct global_heap_state heap_state = caml_global_heap_state;
  uintnat blocks_marked = 0;

  while (1) {
    if (pb_above_waterline(&pb)) {
      /* Dequeue from prefetch buffer */
      value block = pb_pop(&pb);
      CAMLassert(Is_markable(block));

      /* This part of the code is a duplicate of mark_slice_darken for
       * performance reasons.
       * Changes here should probably be reflected here in mark_slice_darken.*/
      /* Annotating an acquire barrier on the header because TSan does not see
       * the happens-before relationship established by address dependencies
       * with initializing writes in shared_heap.c allocation (#12894) */
      CAML_TSAN_ANNOTATE_HAPPENS_AFTER(Hp_val(block));
      header_t hd = Hd_val(block);

      if (Tag_hd(hd) == Infix_tag) {
        block -= Infix_offset_hd(hd);
        hd = Hd_val(block);
      }

      CAMLassert(!Has_status_hd(hd, heap_state.GARBAGE));
      if (!Has_status_hd(hd, heap_state.UNMARKED)) {
        /* Already black, nothing to do */
        continue;
      }
      blocks_marked++;

      if (Tag_hd(hd) == Cont_tag) {
        caml_darken_cont(block);
        budget -= Whsize_hd(hd);
        continue;
      }
      hd = mark_header(block, hd, caml_global_heap_state.MARKED);
      budget--; /* header word */
      if (!Scannable_hd(hd)) {
        /* Nothing to scan here */
        budget -= Wosize_hd(hd);
        continue;
      }

      me.start = Op_val(block);
      me.end = me.start + Wosize_hd(hd);

      if (Tag_hd(hd) == Closure_tag) {
        uintnat env_offset = Start_env_closinfo(Closinfo_val(block));
        budget -= env_offset;
        me.start += env_offset;
      }
    }
    else if (budget <= 0 || stk->count == 0) {
      if (pb.waterline > 0) {
        /* Dequeue from pb even when close to empty, because
           we have nothing else to do */
        pb_drain_mode(&pb);
        continue;
      }
      else {
        /* Couldn't find work with pb in draining mode,
           so there's nothing to do */
        break;
      }
    }
    else {
      me = stk->stack[--stk->count];
    }

    value_ptr scan_end = me.end;
    if (scan_end - me.start > budget) {
      intnat scan_len = budget < 0 ? 0 : budget;
      scan_end = me.start + scan_len;
    }

    for (; me.start < scan_end; me.start++) {
      CAMLassert(budget >= 0);

      value child = volatile_load_uninstrumented(me.start);

      budget--;
      if (Is_markable(child)) {
        if (pb_full(&pb))
          break;
        prefetch_block(child);
        pb_push(&pb, child);
      }
    }

    if (me.start < me.end) {
      /* Didn't finish scanning this object, either because budget <= 0,
         or the prefetch buffer filled up. Leave the rest on the stack. */
      mark_stack_push_range(stk, me.start, me.end);
      caml_prefetchr((void*)(me.start + 1));

      if (pb_size(&pb) > PREFETCH_BUFFER_MIN) {
        /* We may have just discovered more work when we were about to run out.
           Reset waterline so that we try to refill the buffer again. */
        pb_fill_mode(&pb);
      }
    }
  }

  Caml_state->stat_blocks_marked += blocks_marked;
  CAMLassert(pb_size(&pb) == 0);
  return budget;
}

/* mark until the budget runs out or marking is done.

   if flag == MARK_NO_FINISH, then the caller promises that mark will be
   called again within the same GC slice, in MARK_DEFAULT mode, with a nonzero
   budget. You can use [mark_finish()] which will use a budget of 1.

   This allows the MARK_NO_FINISH call to skip the end-of-marking work
   (setting marking_done and advancing the ephemeron round), since it will be
   handled by the next MARK_DEFAULT call. */
static intnat mark(intnat budget, enum mark_flag flag) {
  caml_domain_state *domain_state = Caml_state;
  CAMLassert(caml_marking_started());
  while (budget > 0 && !domain_state->marking_done) {
    budget = do_some_marking(domain_state->mark_stack, budget);
    if (budget > 0) {
      struct mark_stack* mstk = domain_state->mark_stack;
      addrmap_iterator it = mstk->compressed_stack_iter;
      if (caml_addrmap_iter_ok(&mstk->compressed_stack, it)) {
        uintnat chunk = caml_addrmap_iter_key(&mstk->compressed_stack, it);
        uintnat bitset = caml_addrmap_iter_value(&mstk->compressed_stack, it);

        /* NB: must update the iterator here, as possible that
           mark_slice_darken could lead to the mark stack being pruned
           and invalidation of the iterator */
        mstk->compressed_stack_iter =
                      caml_addrmap_next(&mstk->compressed_stack, it);

        for(int ofs=0; ofs<BITS_PER_WORD; ofs++) {
          if(bitset & ((uintnat)1 << ofs)) {
            value_ptr p = chunk_and_offset_to_ptr(chunk, ofs);
            mark_slice_darken(domain_state->mark_stack, *p, &budget);
          }
        }
      } else if (flag == MARK_NO_FINISH) {
        break;
      } else {
        domain_state->marking_done = 1;
        /* If we are the last domain with marking work left,
           it means that everyone is now done with marking,
           and we should ask for a new round of ephemeron marking.

           We must do this check _before_ decrementing
           [num_domains_to_mark], otherwise other domains could
           observe a state where all marking is done and the round has
           not been incremented, and move to the next phase.
        */
        uintnat domains_still_marking =
          caml_atomic_counter_value(&num_domains_to_mark);
        do {
          if (domains_still_marking == 1) {
            /* We wait until all domains are done with their marking
               work to ask for a new round of ephemeron marking, to
               avoid useless rounds that would start with incomplete
               marking information, and have to be followed by more runs
               as more domains finish marking. */
            ephe_next_round ();
          }
          /* [compare_exchange_strong] will succeed if
             [num_domains_to_mark] is unchanged, and otherwise update
             [domains_still_marking] to its new value. */
        } while (!atomic_compare_exchange_strong(
                   &num_domains_to_mark,
                   &domains_still_marking,
                   domains_still_marking - 1));
      }
    }
  }
  return budget;
}

static scanning_action_flags darken_scanning_flags = 0;

void caml_darken_cont(value cont)
{
  CAMLassert(Is_block(cont));
  CAMLassert(!Is_young(cont));
  CAMLassert(Tag_val(cont) == Cont_tag);
  {
    SPIN_WAIT {
      header_t hd = atomic_load_relaxed(Hp_atomic_val(cont));
      CAMLassert(!Has_status_hd(hd, caml_global_heap_state.GARBAGE));
      if (Has_status_hd(hd, caml_global_heap_state.MARKED)) {
        /* Perform an acquire load to synchronize with the marking domain */
        hd = atomic_load_acquire(Hp_atomic_val(cont));
        if (Has_status_hd(hd, caml_global_heap_state.MARKED))
          break;
      }
      if (Has_status_hd(hd, caml_global_heap_state.UNMARKED) &&
          atomic_compare_exchange_strong(
              Hp_atomic_val(cont), &hd,
              With_status_hd(hd, NOT_MARKABLE))) {
        value stk = Field(cont, 0);
        if (Ptr_val(stk) != NULL)
          caml_scan_stack(&caml_darken, darken_scanning_flags, Caml_state,
                          Ptr_val(stk), 0);
        atomic_store_release(Hp_atomic_val(cont),
                             With_status_hd(hd, caml_global_heap_state.MARKED));
        Caml_state->mark_work_done_between_slices += Whsize_hd(hd);
      }
    }
  }
}

void caml_darken(void* state, value v, volatile value* ignored) {
  header_t hd;
  if (!Is_markable (v)) return; /* foreign stack, at least */

  CAMLassert(caml_marking_started());
  hd = Hd_val(v);
  if (Tag_hd(hd) == Infix_tag) {
    v -= Infix_offset_hd(hd);
    hd = Hd_val(v);
  }
  if (Has_status_hd(hd, caml_global_heap_state.UNMARKED)) {
    caml_domain_state* domain_state = (caml_domain_state*)state;
    if (domain_state->marking_done) {
      (void)caml_atomic_counter_incr(&num_domains_to_mark);
      domain_state->marking_done = 0;
    }
    if (Tag_hd(hd) == Cont_tag) {
      caml_darken_cont(v);
    } else {
      hd = mark_header(v, hd, caml_global_heap_state.MARKED);
      if (Scannable_hd(hd)) {
        mark_stack_push_block(domain_state->mark_stack, v);
        Caml_state->mark_work_done_between_slices += 1; /* just the header */
      } else {
        Caml_state->mark_work_done_between_slices += Whsize_hd(hd);
      }
    }
  }
}

/*******************************************************************************
 * Major GC cycle
 ******************************************************************************/

/* True when some domain wants to enter Phase_sweep_and_mark_main */
atomic_uintnat caml_gc_mark_phase_requested;

static void request_mark_phase (void)
{
  if (caml_gc_phase == Phase_sweep_main &&
      atomic_load_relaxed(&caml_gc_mark_phase_requested) == 0)
    atomic_store_release(&caml_gc_mark_phase_requested, 1);
}

void caml_mark_roots_stw (int participant_count,
                          caml_domain_state** barrier_participants)
{
  if (caml_gc_phase != Phase_sweep_main)
    return;

  static atomic_uintnat global_roots_status;
  /* The above atomic has one of the following values */
  enum {
    WAITING, /* The global roots have not yet been marked */
    MARKING, /* One domain is marking the global roots */
    MARKED   /* All global roots have been marked */
  };

  /* Synchronise and change the phase */
  Caml_global_barrier_if_final(participant_count) {
    caml_gc_phase = Phase_sweep_and_mark_main;
    caml_gc_log("work_counter: %" CAML_PRIuNAT "/%" CAML_PRIuNAT "/%"
                CAML_PRIuNAT " at root marking",
                work_counter.on_heap, work_counter.off_heap,
                work_counter.ephe);
    atomic_store_relaxed(&global_roots_status, WAITING);

    caml_alloc_counter c;
    Caml_ac_op(c, work_counter, -, pacing_ring[pp_sweep].alloc_at_phase_start);
    latest_sweep_allocs = c.on_heap + c.off_heap;
    advance_pacing_ring(pp_mark);

    global_prepare_for_ephe_marking(participant_count);
  }

  caml_domain_state* domain = Caml_state;

  prepare_for_ephe_marking(domain);

  /* Orphaned work may contain roots so we adopt them first.

     Note: we do not adopt inside the barrier because terminating
     domains do not adopt, so we must try to adopt on each domain to
     ensure that at least one does.

     Note: we adopt after [prepare_for_ephe_marking] so that the adoption
     code observes the ephe-marking state correctly set up, same as when
     it is called from a major slice.
  */
  adopt_orphaned_work();

  CAML_EV_BEGIN(EV_MAJOR_MARK_ROOTS);
  {
    uintnat work_status = WAITING; /* Temporary for compare-and-swap */
    /* The domain which does the compare-and-swap then marks the
     * global roots.
     * Ambitious TODO: make global root marking incremental, parallel,
     * and concurrent. */
    if (atomic_load_relaxed(&global_roots_status) == WAITING &&
        atomic_compare_exchange_strong(&global_roots_status,
                                       &work_status, MARKING)) {
      caml_scan_global_roots(&caml_darken, domain);
      atomic_store_release(&global_roots_status, MARKED);
    }
  }
  /* Locals, C locals, systhreads & finalisers */
  caml_do_roots (&caml_darken, darken_scanning_flags, domain, domain, 0);
  CAML_EV_END(EV_MAJOR_MARK_ROOTS);

  CAML_EV_BEGIN(EV_MAJOR_MEMPROF_ROOTS);
  caml_memprof_scan_roots(caml_darken, darken_scanning_flags, domain,
                          domain, false);
  CAML_EV_END(EV_MAJOR_MEMPROF_ROOTS);

  caml_gc_log("Marking started, %ld entries on mark stack",
              (long)domain->mark_stack->count);

  /* Wait until global roots are marked before leaving the slice,
     using the time to do some opportunistic work. Mutators can alter
     the set of global roots, so they should not run while global
     roots are being marked. But a domain's local roots can only be
     changed by that domain, so it's OK for other domains to leave the
     STW. */

  if (atomic_load_acquire(&global_roots_status) != MARKED) {
    CAML_EV_BEGIN(EV_MAJOR_MARK_OPPORTUNISTIC);
    SPIN_WAIT {
      caml_opportunistic_major_collection_slice(1000);
      if (atomic_load_acquire(&global_roots_status) == MARKED)
        break;
    }
    CAML_EV_END(EV_MAJOR_MARK_OPPORTUNISTIC);
  }
}

static void cycle_major_heap_from_stw_single(
  caml_domain_state* domain,
  uintnat num_domains_in_stw)
{
  /* Cycle major heap */
  /* FIXME: delete caml_cycle_heap_from_stw_single
     and have per-domain copies of the data? */
  caml_cycle_heap_from_stw_single();
  caml_gc_log("GC cycle %" CAML_PRIuNAT " completed (heap cycled)",
              caml_major_cycles_completed);

  caml_major_cycles_completed++;
  CAML_GC_MESSAGE(MAJOR, "Starting major GC cycle\n");

  if (atomic_load_relaxed(&caml_verb_gc) & CAML_GC_MSG_STATS) {
    struct gc_stats s;
    intnat heap_words, not_garbage_words, swept_words;

    caml_compute_gc_stats(&s);
    heap_words = s.heap_stats.pool_words + s.heap_stats.large_words;
    not_garbage_words = s.heap_stats.pool_live_words
      + s.heap_stats.large_words;
    swept_words = domain->swept_words;  /* FIXME this looks very wrong. */
    caml_gc_log ("heap_words: %" CAML_PRIdNAT " "
                 "not_garbage_words %" CAML_PRIdNAT " "
                 "swept_words %" CAML_PRIdNAT,
                 heap_words, not_garbage_words, swept_words);

    static struct {
      intnat heap_words;
      intnat not_garbage_words;
    } last_cycle = {0, 0};

    if (last_cycle.heap_words != 0) {
      /* At the end of a major cycle, no object has colour MARKED.

         [not_garbage_words] counts all objects which are UNMARKED.
         Importantly, this includes both live objects and objects which are
         unreachable in the current cycle (i.e, garbage). But we don't get
         to know which objects are garbage until the end of the next cycle.

         live_words@N = not_garbage_words@N - swept_words@N+1

         space_overhead@N =
         100.0 * (heap_words@N - live_words@N) / live_words@N

         FIXME this became wrong when we added the mark-delay optimization.
      */
      intnat live_words = last_cycle.not_garbage_words - swept_words;
      double space_overhead = 100.0 * (double)(last_cycle.heap_words
                                               - live_words) / live_words;

      caml_gc_log("Previous cycle's space_overhead: %lf", space_overhead);
    }
    last_cycle.heap_words = heap_words;
    last_cycle.not_garbage_words = not_garbage_words;
  }

  domain->swept_words = 0;

  caml_atomic_counter_init(&num_domains_to_sweep, num_domains_in_stw);
  caml_atomic_counter_init(&num_domains_to_mark, num_domains_in_stw);

  caml_gc_phase = Phase_sweep_main;
  advance_pacing_ring (pp_sweep);
  caml_gc_log ("alloc_counter at start of sweep: %"
               CAML_PRIuNAT "/%" CAML_PRIuNAT "/%" CAML_PRIuNAT,
               pacing_ring[pp_sweep].alloc_at_phase_start.on_heap,
               pacing_ring[pp_sweep].alloc_at_phase_start.off_heap,
               pacing_ring[pp_sweep].alloc_at_phase_start.ephe);

  work_counter_min_before_mark =
    work_counter.on_heap + work_counter.off_heap + caml_small_heap_limit;

  atomic_store(&caml_gc_mark_phase_requested, 0);

  caml_atomic_counter_init(&num_domains_to_final_update_first,
                           num_domains_in_stw);
  caml_atomic_counter_init(&num_domains_to_final_update_last,
                           num_domains_in_stw);

  caml_code_fragment_cleanup_from_stw_single();
}

struct cycle_callback_params {
  int force_compaction;
};

static atomic_bool can_cycle_all_domains;

static void stw_try_cycle_all_domains(
  caml_domain_state* domain, void* args,
  int participating_count,
  caml_domain_state** participating)
{
  /* We copy params because the stw leader may leave early. No barrier needed
     because there's one in the minor gc and after. */
  struct cycle_callback_params params = *((struct cycle_callback_params*)args);

  /* It is possible that a domain invalidated the end-of-phase
     condition while we were waiting for the STW section to start.
     In this case we return immediately without actually ending the cycle. */
  Caml_global_barrier_if_final(participating_count) {
    /* We check [is_complete_last_phase] from within the STW section.
       Otherwise a domain could make the last phase incomplete before joining
       the STW section, invalidating the previous checks of other domains.

       We check inside a barrier. Otherwise a domain could see an incomplete
       phase, leave the STW section, and then make the last phase
       complete. This would result in inconsistent behaviors with respects to
       domains that have not reached the check yet -- some domains would exit
       and some would stay and complete the cycle, which is incorrect. */
    can_cycle_all_domains = is_complete_last_phase();
  }
  if (!can_cycle_all_domains) return;

  /* TODO: Not clear this memprof work is really part of the "cycle"
   * operation. It's more like ephemeron-cleaning really. An earlier
   * version had a separate callback for this, but resulted in
   * failures because using caml_try_run_on_all_domains() on it would
   * mysteriously put all domains back into mark/sweep.
   */
  CAML_EV_BEGIN(EV_MAJOR_MEMPROF_CLEAN);
  caml_memprof_after_major_gc(domain);
  CAML_EV_END(EV_MAJOR_MEMPROF_CLEAN);

  CAML_EV_BEGIN(EV_MAJOR_GC_CYCLE_DOMAINS);

  CAMLassert(domain == Caml_state);
  CAMLassert(caml_atomic_counter_value(&ephe_round_info.num_domains_todo) ==
             caml_atomic_counter_value(&ephe_round_info.num_domains_done));
  CAMLassert(caml_atomic_counter_value(&num_domains_to_mark) == 0);
  CAMLassert(caml_atomic_counter_value(&num_domains_to_sweep) == 0);

  caml_empty_minor_heap_no_major_slice_from_stw
                        (domain, (void*)0, participating_count, participating);

  CAML_EV_BEGIN(EV_MAJOR_GC_STW);
  Caml_global_barrier_if_final(participating_count) {
    cycle_major_heap_from_stw_single(domain, (uintnat) participating_count);
  }

  /* If the heap is to be verified, do it before the domains continue
     running OCaml code. */
  if (caml_params->verify_heap) {
    caml_verify_heap_from_stw(domain);
    caml_gc_log("Heap verified");
    /* This global barrier avoids races between the verify_heap code
       and the rest of the STW critical section, for example the parts
       that mark global roots. */
    caml_global_barrier(participating_count);
  }

  caml_cycle_heap(domain->shared_heap);

  /* Compact here if requested (or, in some future version, if the heap overhead
      is too high). */
  if (params.force_compaction) {
    caml_compact_heap(domain, participating_count, participating);
  }

  /* Update GC stats (as these could have significantly changed if there was a
      compaction) */
  caml_collect_gc_stats_sample_stw(domain);

  /* Collect domain-local stats to emit to runtime events */
  struct heap_stats local_stats;
  caml_collect_heap_stats_sample(Caml_state->shared_heap, &local_stats);

  CAML_EV_COUNTER(EV_C_MAJOR_HEAP_POOL_WORDS,
                  (uintnat)local_stats.pool_words);
  CAML_EV_COUNTER(EV_C_MAJOR_HEAP_POOL_LIVE_WORDS,
                  (uintnat)local_stats.pool_live_words);
  CAML_EV_COUNTER(EV_C_MAJOR_HEAP_LARGE_WORDS,
                  (uintnat)local_stats.large_words);
  CAML_EV_COUNTER(EV_C_MAJOR_HEAP_POOL_FRAG_WORDS,
                  (uintnat)(local_stats.pool_frag_words));
  CAML_EV_COUNTER(EV_C_MAJOR_HEAP_POOL_LIVE_BLOCKS,
                  (uintnat)local_stats.pool_live_blocks);
  CAML_EV_COUNTER(EV_C_MAJOR_HEAP_LARGE_BLOCKS,
                  (uintnat)local_stats.large_blocks);

  domain->sweeping_done = 0;
  domain->marking_done = 0;

  /* Finalisers */
  domain->final_info->updated_first = 0;
  domain->final_info->updated_last = 0;

  /* To ensure a mutator doesn't resume while global roots are being marked.
     Mutators can alter the set of global roots, to preserve its correctness,
     they should not run while global roots are being marked.*/
  caml_global_barrier(participating_count);

  /* Someone should flush the allocation stats we gathered during the cycle */
  if( participating[0] == domain ) {
    CAML_EV_ALLOC_FLUSH();
  }

  CAML_EV_END(EV_MAJOR_GC_STW);
  CAML_EV_END(EV_MAJOR_GC_CYCLE_DOMAINS);
}

/*******************************************************************************
 * Major GC phases
 ******************************************************************************/

static bool is_complete_phase_sweep_and_mark_main (void)
{
  return
    /* Marking is done */
    caml_gc_phase == Phase_sweep_and_mark_main &&
    caml_atomic_counter_value (&num_domains_to_sweep) == 0 &&
    caml_atomic_counter_value (&num_domains_to_mark) == 0 &&

    /* No domains are orphaning finalisers. */
    caml_atomic_counter_value (&num_domains_orphaning_finalisers) == 0 &&

    /* Ephemeron marking is done */
    caml_atomic_counter_value(&ephe_round_info.num_domains_todo) ==
    caml_atomic_counter_value(&ephe_round_info.num_domains_done) &&

    /* All orphaned ephemerons have been adopted */
    no_orphaned_work();
}

static bool is_complete_phase_mark_final (void)
{
  return
    /* updated finalise first values */
    caml_gc_phase == Phase_mark_final &&
    caml_atomic_counter_value(&num_domains_to_final_update_first) == 0 &&

    /* Marking is done */
    caml_atomic_counter_value(&num_domains_to_mark) == 0 &&

    /* Ephemeron marking is done */
    caml_atomic_counter_value(&ephe_round_info.num_domains_todo) ==
    caml_atomic_counter_value(&ephe_round_info.num_domains_done) &&

    /* All orphaned ephemerons have been adopted */
    no_orphaned_work();
}

static bool is_complete_phase_sweep_ephe (void)
{
  return
    /* All domains have swept their ephemerons */
    caml_gc_phase == Phase_sweep_ephe &&
    caml_atomic_counter_value(&num_domains_to_ephe_sweep) == 0 &&

    /* All domains have updated finalise last values */
    caml_atomic_counter_value(&num_domains_to_final_update_last) == 0 &&

    /* All orphaned structures have been adopted */
    no_orphaned_work();
}

static void stw_try_complete_gc_phase(
  caml_domain_state* domain, void* unused,
  int participant_count,
  caml_domain_state** participating)
{
  CAML_EV_BEGIN(EV_MAJOR_GC_PHASE_CHANGE);

  Caml_global_barrier_if_final(participant_count) {
    if (is_complete_phase_sweep_and_mark_main()) {
      caml_gc_phase = Phase_mark_final;
    } else if (is_complete_phase_mark_final()) {
      caml_gc_phase = Phase_sweep_ephe;
      global_prepare_for_ephe_sweeping(participant_count);
      advance_pacing_ring(pp_ephe);
    }
  }

  if (caml_gc_phase == Phase_sweep_ephe) {
    prepare_for_ephe_sweeping(domain);
  }

  CAML_EV_END(EV_MAJOR_GC_PHASE_CHANGE);
}

/*******************************************************************************
 * Major GC slices
 ******************************************************************************/

intnat caml_opportunistic_major_work_available (caml_domain_state* domain_state)
{
  return !domain_state->sweeping_done ||
    (caml_marking_started() && !domain_state->marking_done);
}

static char collection_slice_mode_char(collection_slice_mode mode)
{
  switch(mode) {
    case Slice_uninterruptible:
      return 'u';
    case Slice_interruptible:
      return 'i';
    case Slice_opportunistic:
      return 'o';
    default:
      return ' ';
  }
}

static void major_collection_slice(intnat howmuch,
                                   int participant_count,
                                   caml_domain_state** barrier_participants,
                                   collection_slice_mode mode,
                                   int force_compaction)
{
  caml_domain_state* domain_state = Caml_state;
  intnat sweep_work = 0, mark_work = 0;
  intnat ephe_mark_work = 0, ephe_sweep_work = 0;
  uintnat blocks_marked_before = domain_state->stat_blocks_marked;
  uintnat saved_ephe_round;
  uintnat saved_major_cycle = caml_major_cycles_completed;
  intnat budget;

  int log_events = mode != Slice_opportunistic ||
                   (atomic_load_relaxed(&caml_verb_gc) &
                    CAML_GC_MSG_SLICESIZE);

  update_major_slice_work(howmuch, log_events);

  /* When a full slice of major GC work is done,
     or the slice is interrupted (in mode Slice_interruptible),
     get_major_slice_work(mode) will return a budget <= 0 */

  /* shortcut out if there is no opportunistic work to be done
   * NB: needed particularly to avoid caml_ev spam when polling */
  if (mode == Slice_opportunistic &&
      !caml_opportunistic_major_work_available(domain_state)) {
    commit_major_slice_work (0);
    return;
  }

  if (log_events) CAML_EV_BEGIN(EV_MAJOR_SLICE);
  call_timing_hook(&caml_major_slice_begin_hook);

  adopt_orphaned_work();

  if (!domain_state->sweeping_done) {
    if (log_events) CAML_EV_BEGIN(EV_MAJOR_SWEEP);

    while (!domain_state->sweeping_done &&
           (budget = get_major_slice_work(mode)) > 0) {
      intnat left = caml_sweep(domain_state->shared_heap, budget);
      intnat work_done = budget - left;

      sweep_work += work_done;
      commit_major_slice_work (work_done);
      if (work_done == 0) {
        domain_state->sweeping_done = 1;
        (void)caml_atomic_counter_decr(&num_domains_to_sweep);
      }
    }

    if (log_events) CAML_EV_END(EV_MAJOR_SWEEP);
  }

  if (domain_state->sweeping_done && !caml_marking_started()) {
    /* We do not immediately trigger a minor GC, but instead wait for
     * the next one to happen normally. This gives some chance that
     * other domains will finish sweeping as well.
     * TODO: consider sharing sweep work between domains. */
    /* TODO: this code doesn't play well with the overlap between
       sweeping and marking (when a domain finishes its sweeping work
       long before another). We need to do load-balancing on the
       sweep work to have all domains switch to Idle (and then Mark)
       at the same time. (Needed for performance, not for safety.)
     */
    uintnat wkcnt = work_counter.on_heap + work_counter.off_heap;
    intnat idle = diffmod (work_counter_min_before_mark, wkcnt);
    /* Idle work consumes slice budget, so explicit slices make
       progress */
    intnat idle_work = 0;
    while (idle > 0) {
      intnat todo = min2 (get_major_slice_work(mode), idle);
      if (todo <= 0) break;
      commit_major_slice_work (todo);
      idle_work += todo;
      wkcnt = work_counter.on_heap + work_counter.off_heap;
      idle = diffmod (work_counter_min_before_mark, wkcnt);
    }
    if (idle_work > 0) {
      CAML_GC_MESSAGE(SLICESIZE, "Idle phase: %" CAML_PRIdNAT "%s", idle_work,
                  idle <= 0 ? " [finished]" : "");
    }
    if (idle <= 0) {
      /* Idle phase is finished (or never existed), we should start marking. */
      request_mark_phase();
      /* Marking begins at the next minor GC. Request one if we did no
         sweep work in this slice, so non-allocating programs still
         make progress. */
      if (sweep_work == 0) caml_request_minor_gc ();
    }
  }

mark_again:
  /* We adopt a second time here so that if a domain goes back to
     marking several times, it has a chance to adopt on each
     iteration. */
  adopt_orphaned_work();

  if (caml_marking_started() &&
      !domain_state->marking_done &&
      get_major_slice_work(mode) > 0) {
    if (log_events) CAML_EV_BEGIN(EV_MAJOR_MARK);

    while (!domain_state->marking_done &&
           (budget = get_major_slice_work(mode)) > 0) {
      intnat left = mark(budget, MARK_DEFAULT);
      intnat work_done = budget - left;
      /* It is possible to call caml_darken directly during marking,
         if we e.g. discover a continuation and mark its stack.
         This work should count towards this slice */
      work_done += mark_work_done_between_slices();

      mark_work += work_done;
      commit_major_slice_work(work_done);
    }

    if (log_events) CAML_EV_END(EV_MAJOR_MARK);
  }

  if (mode != Slice_opportunistic && caml_marking_started()) {
    /* Finalisers */

    /* TODO: various improvement work here:
     * - updating finalisers should be made incremental;
     * - we should measure and account for the work of it against work meters.
     * - but until it is made incremental, don't gate it on available work.
     *   because we have to do it (and therefore advance the phase) in domains
     *   which don't allocate. */

    if (caml_gc_phase == Phase_mark_final &&
        caml_final_update_first(domain_state)) {
      /* This domain has updated finalise first values */
      (void)caml_atomic_counter_decr(&num_domains_to_final_update_first);
      if (!domain_state->marking_done &&
          get_major_slice_work(mode) > 0)
        goto mark_again;
    }

    /* TODO finaliser improvement work as listed above. */

    if (caml_gc_phase == Phase_sweep_ephe &&
        caml_final_update_last(domain_state)) {
      /* This domain has updated finalise last values */
      (void)caml_atomic_counter_decr(&num_domains_to_final_update_last);
      /* Updating last cannot cause any marking */
    }

    /* Ephemerons */
    if (caml_ephe_marking_ongoing()) {
      /* Ephemeron Marking */
      saved_ephe_round = caml_atomic_counter_value(&ephe_round_info.round);
      if (domain_state->ephe_info->todo != (value) NULL &&
          saved_ephe_round > domain_state->ephe_info->round &&
          get_major_slice_work(mode) > 0) {
        CAML_EV_BEGIN(EV_MAJOR_EPHE_MARK);

        int ephe_completed_marking = 0;
        while (domain_state->ephe_info->todo != (value) NULL &&
               saved_ephe_round > domain_state->ephe_info->round &&
               (budget = get_major_slice_work(mode)) > 0) {
          intnat left = ephe_mark(budget, saved_ephe_round, EPHE_MARK_DEFAULT);
          intnat work_done = budget - left;
          /* ephe_mark calls caml_darken directly. We must count its
             work for this slice. */
          work_done += mark_work_done_between_slices();
          ephe_mark_work += work_done;
          commit_major_slice_work (work_done);

          // FIXME: Can we delete this?
          if (left > 0) {
            ephe_completed_marking = 1;
            break;
          }
        }

        CAML_EV_END(EV_MAJOR_EPHE_MARK);

        if (domain_state->ephe_info->todo == (value)NULL) {
          ephe_todo_list_emptied (domain_state);
        }

        if (ephe_completed_marking) {
          if (!domain_state->marking_done)
            goto mark_again;
          else
            record_ephe_marking_done(domain_state, saved_ephe_round);
        }
      }
    }

    if (caml_gc_phase == Phase_sweep_ephe) {
      /* Ephemeron Sweeping */

      if (domain_state->ephe_info->todo != 0) {
        /* Sweep the ephemeron todo list */
        CAML_EV_BEGIN(EV_MAJOR_EPHE_SWEEP);

        while (domain_state->ephe_info->todo != 0 &&
               (budget = get_major_slice_work(mode)) > 0) {
          intnat left = ephe_sweep(domain_state, budget);
          intnat work_done = budget - left;
          ephe_sweep_work += work_done;
          commit_major_slice_work(work_done);
        }

        CAML_EV_END(EV_MAJOR_EPHE_SWEEP);
        if (domain_state->ephe_info->todo == 0) {
          (void)caml_atomic_counter_decr(&num_domains_to_ephe_sweep);
        }
      }
    }

    /* Complete GC phase */

    /* TODO: move this outside the containing if so that it's possible
     * in opportunistic slices? */
    if (is_complete_phase_sweep_and_mark_main() ||
        is_complete_phase_mark_final ()) {
      CAMLassert (caml_gc_phase != Phase_sweep_ephe);
      if (barrier_participants) {
        stw_try_complete_gc_phase(
          domain_state,
          (void*)0,
          participant_count,
          barrier_participants);
      } else {
        caml_try_run_on_all_domains (&stw_try_complete_gc_phase, 0, 0);
      }
      if (get_major_slice_work(mode) > 0) goto mark_again;
    }
  }

  call_timing_hook(&caml_major_slice_end_hook);
  if (log_events) {
    if (sweep_work > 0) {
      CAML_EV_COUNTER(EV_C_MAJOR_SLICE_SWEEP_WORK, sweep_work);
    }
    if (mark_work > 0) {
      CAML_EV_COUNTER(EV_C_MAJOR_SLICE_MARK_WORK, mark_work);
    }
    if (ephe_mark_work > 0) {
      CAML_EV_COUNTER(EV_C_MAJOR_SLICE_EPHE_MARK_WORK, ephe_mark_work);
    }
    if (ephe_sweep_work > 0) {
      CAML_EV_COUNTER(EV_C_MAJOR_SLICE_EPHE_SWEEP_WORK, ephe_sweep_work);
    }
    CAML_EV_END(EV_MAJOR_SLICE);
  }

  caml_gc_log("Major slice [%c%c%c]: %" CAML_PRIdNAT " sweep, "
              "% " CAML_PRIdNAT " mark (%" CAML_PRIuNAT " blocks)",
              collection_slice_mode_char(mode),
              !caml_incoming_interrupts_queued() ? '.' : '*',
              caml_gc_phase_char(),
              sweep_work, mark_work,
              domain_state->stat_blocks_marked - blocks_marked_before);

  if (mode != Slice_opportunistic && is_complete_last_phase()) {
    /* To handle the case where multiple domains try to finish the major cycle
       simultaneously, we loop until the current cycle has ended, ignoring
       whether [caml_try_run_on_all_domains] succeeds.

       If the phase becomes incomplete again (for example if a domain
       adds orphaned work), we give up on finishing the cycle now. */

    saved_major_cycle = caml_major_cycles_completed;

    struct cycle_callback_params params;
    params.force_compaction = force_compaction;

    while (saved_major_cycle == caml_major_cycles_completed
           && is_complete_last_phase())
    {
      if (barrier_participants) {
        stw_try_cycle_all_domains
              (domain_state, (void*)&params,
                participant_count, barrier_participants);
      } else {
        caml_try_run_on_all_domains
              (&stw_try_cycle_all_domains, (void*)&params, 0);
      }
    }
  }
}

void caml_opportunistic_major_collection_slice(intnat howmuch)
{
  major_collection_slice(howmuch, 0, 0, Slice_opportunistic, 0);
}

void caml_major_collection_slice(intnat howmuch)
{
  uintnat major_slice_epoch = atomic_load (&caml_major_slice_epoch);

  /* if this is an auto-triggered GC slice, make it interruptible */
  if (howmuch == AUTO_TRIGGERED_MAJOR_SLICE) {
    major_collection_slice(
        AUTO_TRIGGERED_MAJOR_SLICE,
        0,
        0,
        Slice_interruptible,
        0
        );
    if (caml_incoming_interrupts_queued()) {
      caml_gc_log("Major slice interrupted, rescheduling major slice");
      caml_request_major_slice(0);
    }
  } else {
    /* TODO: could make forced API slices interruptible, but would need to do
       accounting or pass up interrupt */
    major_collection_slice(howmuch, 0, 0, Slice_uninterruptible, 0);
  }
  /* Record that this domain has completed a major slice for this minor cycle.
   */
  Caml_state->major_slice_epoch = major_slice_epoch;
}

/*******************************************************************************
 * Major GC API
 ******************************************************************************/

struct finish_major_cycle_params {
  uintnat saved_major_cycles;
  int force_compaction;
};

static void stw_finish_major_cycle (caml_domain_state* domain, void* arg,
                                         int participating_count,
                                         caml_domain_state** participating)
{
  /* We must copy params because the leader may exit this
    before other domains do. There is at least one barrier somewhere
    in the major cycle ending, so we don't need one immediately
    after this. */
  struct finish_major_cycle_params params =
      *((struct finish_major_cycle_params*)arg);

  CAMLassert (domain == Caml_state);

  /* We are in a STW critical section here. There is no obvious call
     to a barrier at the end of the callback, but the [while] loop
     will only terminate when [caml_major_cycles_completed] is
     incremented, and this happens in [cycle_all_domains] inside
     a barrier. */
  request_mark_phase();
  caml_empty_minor_heap_no_major_slice_from_stw
    (domain, (void*)0, participating_count, participating);
  CAMLassert (caml_marking_started());

  CAML_EV_BEGIN(EV_MAJOR_FINISH_CYCLE);
  while (params.saved_major_cycles == caml_major_cycles_completed) {
    major_collection_slice(10000000, participating_count, participating,
                           Slice_uninterruptible, params.force_compaction);
  }
  CAML_EV_END(EV_MAJOR_FINISH_CYCLE);
}

void caml_finish_major_cycle (int force_compaction)
{
  uintnat saved_major_cycles = caml_major_cycles_completed;

  while( saved_major_cycles == caml_major_cycles_completed ) {
    struct finish_major_cycle_params params;
    params.force_compaction = force_compaction;
    params.saved_major_cycles = caml_major_cycles_completed;

    caml_try_run_on_all_domains(&stw_finish_major_cycle, (void*)&params, 0);
  }
}

#ifdef DEBUG
int caml_mark_stack_is_empty(void)
{
  return Caml_state->mark_stack->count == 0;
}
#endif

static void empty_mark_stack (void)
{
  while (!Caml_state->marking_done){
    /* while, not if: it is possible for caml_empty_minor_heaps_once
       to actually do a full major GC cycle, and end up returning with
       caml_marking_started false, because the next cycle has started */
    while (!caml_marking_started()) {
      request_mark_phase();
      /* This calls caml_mark_roots_stw with the minor heap empty */
      caml_empty_minor_heaps_once();
    }
    mark(1000, MARK_DEFAULT);
    caml_handle_incoming_interrupts();
  }

  if (Caml_state->stat_blocks_marked)
    caml_gc_log("Finished marking major heap. Marked %" CAML_PRIuNAT " blocks",
                Caml_state->stat_blocks_marked);
  Caml_state->stat_blocks_marked = 0;
}

void caml_finish_marking (void)
{
  if (!Caml_state->marking_done) {
    CAML_EV_BEGIN(EV_MAJOR_FINISH_MARKING);
    empty_mark_stack();
    shrink_mark_stack();
    CAMLassert(Caml_state->marking_done);
    CAML_EV_END(EV_MAJOR_FINISH_MARKING);
  }
}

void caml_finish_sweeping (void)
{
  if (Caml_state->sweeping_done) return;
  CAML_EV_BEGIN(EV_MAJOR_FINISH_SWEEPING);
  while (!Caml_state->sweeping_done) {
    if (caml_sweep(Caml_state->shared_heap, 10) > 0) {
      /* just finished sweeping */
      CAMLassert(Caml_state->sweeping_done == 0);
      Caml_state->sweeping_done = 1;
      (void)caml_atomic_counter_decr(&num_domains_to_sweep);
      break;
    }
    caml_handle_incoming_interrupts();
  }
  CAML_EV_END(EV_MAJOR_FINISH_SWEEPING);
}

void caml_flush_alloc_counters (void)
{
  /* We call update_major_slice_work to update the statistics and
     transfer the domain's allocation counters to the global counters.
     It will also compute slice_target and slice_budget, but we don't
     need them.
  */
  update_major_slice_work (1, true);
}

int caml_init_major_gc(caml_domain_state* d) {
  d->mark_stack = caml_stat_alloc_noexc(sizeof(struct mark_stack));
  if(d->mark_stack == NULL) {
    return -1;
  }
  d->mark_stack->stack =
    caml_stat_alloc_noexc(MARK_STACK_INIT_SIZE * sizeof(mark_entry));
  if(d->mark_stack->stack == NULL) {
    caml_stat_free(d->mark_stack);
    d->mark_stack = NULL;
    return -1;
  }
  d->mark_stack->count = 0;
  d->mark_stack->size = MARK_STACK_INIT_SIZE;
  caml_addrmap_init(&d->mark_stack->compressed_stack);
  d->mark_stack->compressed_stack_iter =
                  caml_addrmap_iterator(&d->mark_stack->compressed_stack);

  caml_alloc_counter * c[6];
  for (int i = 0; i < 6; i++){
    c[i] = caml_stat_calloc_noexc(1, sizeof(caml_alloc_counter));
    if (c[i] == NULL){
      for (int j = 0; j < i; j++) caml_stat_free(c[j]);
      return -1;
    }
  }
  d->allocated_words = c[0];
  d->allocated_words_direct = c[1];
  d->allocated_words_suspended = c[2];
  d->allocated_words_resumed = c[3];
  d->current_ramp_up_allocated_words_diff = c[4];
  d->slice_target = c[5];

  if (caml_gc_phase == Phase_sweep_main) {
    /* This fresh domain will allocate UNMARKED until we start
     * marking, so must mark in this cycle. */
    d->sweeping_done = 1;
    d->marking_done = 0;
    (void)caml_atomic_counter_incr(&num_domains_to_mark);
  } else {
    /* This fresh domain will allocate MARKED in this cycle,
     * so doesn't need to mark. */
    d->sweeping_done = 1;
    d->marking_done = 1;
  }

  /* Finalisers. Fresh domains participate in updating finalisers. */
  d->final_info = caml_alloc_final_info ();
  if(d->final_info == NULL) {
    caml_stat_free(d->mark_stack->stack);
    caml_stat_free(d->mark_stack);
    return -1;
  }
  d->ephe_info = caml_alloc_ephe_info();
  if(d->ephe_info == NULL) {
    caml_stat_free(d->final_info);
    caml_stat_free(d->mark_stack->stack);
    caml_stat_free(d->mark_stack);
    d->final_info = NULL;
    d->mark_stack = NULL;
    return -1;
  }
  (void)caml_atomic_counter_incr(&num_domains_to_final_update_first);
  (void)caml_atomic_counter_incr(&num_domains_to_final_update_last);

  return 0;
}

void caml_teardown_major_gc(void) {
  caml_domain_state* d = Caml_state;

  /* The allocation counters must have been transferred to the global
     counters before we get here.
  */
  CAMLassert (d->allocated_words->on_heap == 0);
  CAMLassert (d->allocated_words->off_heap == 0);
  CAMLassert (d->allocated_words->ephe == 0);
  CAMLassert (d->allocated_words_direct->on_heap == 0);
  CAMLassert (d->allocated_words_direct->off_heap == 0);
  CAMLassert (d->allocated_words_direct->ephe == 0);
  CAMLassert (d->allocated_words_suspended->on_heap == 0);
  CAMLassert (d->allocated_words_suspended->off_heap == 0);
  CAMLassert (d->allocated_words_suspended->ephe == 0);
  CAMLassert (d->allocated_words_resumed->on_heap == 0);
  CAMLassert (d->allocated_words_resumed->off_heap == 0);
  CAMLassert (d->allocated_words_resumed->ephe == 0);

  caml_stat_free(d->allocated_words);
  caml_stat_free(d->allocated_words_direct);
  caml_stat_free(d->allocated_words_suspended);
  caml_stat_free(d->allocated_words_resumed);
  caml_stat_free(d->current_ramp_up_allocated_words_diff);
  caml_stat_free(d->slice_target);

  CAMLassert(!caml_addrmap_iter_ok(&d->mark_stack->compressed_stack,
                                   d->mark_stack->compressed_stack_iter));
  caml_addrmap_clear(&d->mark_stack->compressed_stack);
  CAMLassert(d->mark_stack->count == 0);
  caml_stat_free(d->mark_stack->stack);
  caml_stat_free(d->mark_stack);
  d->mark_stack = NULL;
}
