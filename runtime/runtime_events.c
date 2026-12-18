/**************************************************************************/
/*                                                                        */
/*                                 OCaml                                  */
/*                                                                        */
/*                          Sadiq Jaffer, Opsian                          */
/*                                                                        */
/*   Copyright 2021 Opsian Ltd                                            */
/*                                                                        */
/*   All rights reserved.  This file is distributed under the terms of    */
/*   the GNU Lesser General Public License version 2.1, with the          */
/*   special exception on linking described in the file LICENSE.          */
/*                                                                        */
/**************************************************************************/

#define CAML_INTERNALS

#include "caml/runtime_events.h"
#include "caml/alloc.h"
#include "caml/callback.h"
#include "caml/custom.h"
#include "caml/fail.h"
#include "caml/memory.h"
#include "caml/mlvalues.h"
#include "caml/osdeps.h"
#include "caml/platform.h"
#include "caml/startup_aux.h"

#include <assert.h>
#include <fcntl.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <process.h>
#include <processthreadsapi.h>
#include <wtypes.h>
#else
#include <sys/mman.h>
#include <unistd.h>
#endif

#define RUNTIME_EVENTS_VERSION 1

/* A maximum-length custom event value must fit in a single ring message,
   once padded to a whole number of 64-bit elements and given its header and
   timestamp. */
static_assert((RUNTIME_EVENTS_MAX_CUSTOM_VALUE_BYTES + sizeof(uint64_t))
                  / sizeof(uint64_t) + 2
              <= RUNTIME_EVENTS_MAX_MSG_LENGTH,
              "a custom event value of RUNTIME_EVENTS_MAX_CUSTOM_VALUE_BYTES "
              "must fit in a ring message of RUNTIME_EVENTS_MAX_MSG_LENGTH");

/*
This file contains the implementation for runtime_events's producer. The
consumer can be found in runtime_events_consumer.

Runtime_events is a transport for tracing and counter events from the OCaml
runtime. When enabled the caml_ev_* probes emit events that get written to
per-domain memory-mapped ring buffers. Consumers can be written that use the
OCaml or C apis to consume these events asynchronously. This can be done both
inside or outside the process.

The ring buffer is structured as a flight recorder, overwriting old data when
there is insufficient space to write new events. This enables users to
potentially only read the ring when some anomalous event occurs. No coordination
is needed with consumers who read the events - they detect races with the
producer and discard events when that happens.

The producer code is contained here. If runtime events are started by the
OCAML_RUNTIME_EVENTS_START environment variable, a <pid>.events file is created
in the current directory (overridable by setting OCAML_RUNTIME_EVENTS_DIR), so
that external consumers can read it. Otherwise, the ring buffers are placed in
anonymous shared memory, which can only be read from within the process.
This memory contains a ring buffer for each possible domain
(caml_params->max_domains). It is laid out in a structure that enables sparsity.
On-disk (or in-memory) footprint is proportional to the max number of
concurrent domains the process has ever run.

On disk structure:

----------------------------------------------------------------
| File header (version, offsets, etc..)                        |
----------------------------------------------------------------
| Ring 0..caml_params->max_domains metadata                     |
| (head and tail indexes, one per cache line)                  |
----------------------------------------------------------------
| Ring 0..caml_params->max_domains data                         |
| (actual ring data, default 2^16 words = 512k bytes)          |
----------------------------------------------------------------
| Custom event IDs                                             |
| 2^13 char[128] = 1M bytes                                    |
----------------------------------------------------------------
*/

typedef enum { EV_RUNTIME, EV_USER } ev_category;

struct runtime_events_mapping {
  struct runtime_events_metadata_header *base;
  size_t size;
  atomic_uintnat refcount;
};

/* These store state for the current ring buffers open for writing */
static struct runtime_events_mapping *current_mapping = NULL;
static struct runtime_events_metadata_header *current_metadata = NULL;
static char_os *runtime_events_path;
static char_os *current_ring_loc = NULL;

#ifdef _WIN32
static HANDLE ring_file_handle;
static HANDLE ring_handle;
#endif

/* This comes from OCAMLRUNPARAMs and is initialised in
   caml_runtime_events_init */
static int ring_size_words;

/* This is set if the OCAML_RUNTIME_EVENTS_PRESERVE environment
  variable is present and determines whether the ring buffer is
  cleaned up on program exit or not. It may be preserved to allow
  tooling to analyse very short running programs where there would
  be a race to read their ring buffers. */
static int preserve_ring = 0;

/* This is set when an events ring buffer file is created. Otherwise, the
   runtime API creates an in-memory buffer on the first call to
   caml_runtime_events_start */
static int external_ring = 0;

static atomic_uintnat runtime_events_enabled = 0;
static atomic_uintnat runtime_events_paused = 0;

static atomic_uintnat runtime_custom_event_index = 0;

/* List of globally known events. This is used to figure which event has a
   given string ID. */
static value user_events = Val_none;
static caml_plat_mutex user_events_lock;

/* Custom type write buffer */
static void write_to_ring(ev_category category, ev_message_type type,
                          int event_id, int event_length, uint64_t *content,
                          int word_offset);

static void events_register_write_buffer(int index, value event_name);
static void runtime_events_create_from_stw_single(void);

static void stw_teardown_runtime_events(
  caml_domain_state *domain_state,
  void *remove_file_data, int num_participating,
  caml_domain_state **participating_domains);

void caml_runtime_events_init(void) {

  caml_plat_mutex_init(&user_events_lock);
  caml_register_generational_global_root(&user_events);

  runtime_events_path = caml_secure_getenv(T("OCAML_RUNTIME_EVENTS_DIR"));

  if (runtime_events_path) {
    /* caml_secure_getenv's return shouldn't be cached */
    runtime_events_path = caml_stat_strdup_os(runtime_events_path);
  }

  ring_size_words = 1 << caml_params->runtime_events_log_wsize;

  preserve_ring =
            caml_secure_getenv(T("OCAML_RUNTIME_EVENTS_PRESERVE")) ? 1 : 0;

  external_ring =
            caml_secure_getenv(T("OCAML_RUNTIME_EVENTS_START")) ? 1 : 0;

  if (external_ring) {
    runtime_events_create_from_stw_single();
    /* stw_single: mutators and domains have not started yet. */
  }
}

/* teardown the ring buffers. This must be called from a stop-the-world
   unless we are sure there is only a single domain running (e.g after a fork)
*/
static void runtime_events_teardown_from_stw_single(int remove_file) {
    caml_runtime_events_release_mapping(current_mapping);
    current_mapping = NULL;
    current_metadata = NULL;

#ifdef _WIN32
    if (ring_file_handle != INVALID_HANDLE_VALUE) {
      CloseHandle(ring_file_handle);
    }
    CloseHandle(ring_handle);
#endif

    if (current_ring_loc != NULL) {
      if( remove_file ) {
#ifdef _WIN32
        DeleteFile(current_ring_loc);
#else
        unlink(current_ring_loc);
#endif
      }
      caml_stat_free(current_ring_loc);
      current_ring_loc = NULL;
    }

    atomic_store_release(&runtime_events_enabled, 0);
}

CAMLexport struct runtime_events_mapping *
caml_runtime_events_acquire_mapping(void **map, size_t *size)
{
  /* The runtime lock must be held, so [current_mapping] cannot be torn down
     concurrently */
  struct runtime_events_mapping *mapping = current_mapping;
  if (mapping != NULL) {
    (void)caml_atomic_counter_incr(&mapping->refcount);
    *map = mapping->base;
    *size = mapping->size;
  }
  return mapping;
}

CAMLexport void
caml_runtime_events_release_mapping(struct runtime_events_mapping *mapping)
{
  if (caml_atomic_counter_decr(&mapping->refcount) == 0) {
#ifdef _WIN32
    UnmapViewOfFile(mapping->base);
#else
    /* This cast is necessary for compatibility with Illumos' non-POSIX
      mmap/munmap */
    munmap((void*)mapping->base, mapping->size);
#endif
    caml_stat_free(mapping);
  }
}

void caml_runtime_events_post_fork(void) {
  /* We are here in the child process after a call to fork (which can only
     happen when there is a single domain) and no mutator code that can spawn a
     new domain can have run yet. Let's be double sure. */
  CAMLassert(caml_domain_alone());

  if (atomic_load_acquire(&runtime_events_enabled)) {
    /* In the child we need to tear down the various structures used for the
    existing runtime_events from the parent. In doing so we need to make sure we
    don't remove the runtime_events file itself as that may still be used by
    the parent. */
    runtime_events_teardown_from_stw_single(0 /* don't remove the file */);
    /* stw_single: mutators and domains have not started after the fork yet. */

    /* We still have the path and ring size from our parent */
    caml_runtime_events_start();
  }
}

/* Write a lifecycle event and then trigger a stop-the-world to tear down the
  ring buffers.

  This is idempotent: the teardown clears [runtime_events_enabled], so a
  second call returns without doing anything. Callers rely on that, as the
  ring is torn down by whichever of [caml_domain_terminate] and
  [caml_do_exit] is reached first. The guard is also what makes the call safe
  once the last domain has terminated, since [caml_try_run_on_all_domains]
  could no longer run. */
void caml_runtime_events_destroy(void) {
  if (atomic_load_acquire(&runtime_events_enabled)) {
    write_to_ring(
      EV_RUNTIME, (ev_message_type){.runtime=EV_LIFECYCLE}, EV_RING_STOP, 0,
      NULL, 0);

    /* clean up runtime_events when we exit if we haven't been instructed to
      preserve the file. */
    int remove_file = preserve_ring ? 0 : 1;
    do {
      caml_try_run_on_all_domains(&stw_teardown_runtime_events,
                                  &remove_file, NULL);
    }
    while( atomic_load_acquire(&runtime_events_enabled) );
  }
}

/* Create the initial runtime_events ring buffers. This must be called from
  within a stop-the-world section if we cannot be sure there is only a single
  domain running. */
static void runtime_events_create_from_stw_single(void) {
  /* Don't initialise runtime_events twice */
  if (!atomic_load_acquire(&runtime_events_enabled)) {
    size_t ring_headers_length, ring_data_length;
    struct runtime_events_mapping *mapping;
#ifdef _WIN32
    DWORD pid = GetCurrentProcessId();
#else
    long int pid = getpid();
#endif

    if (external_ring) {
      int path_len, err;

      if (runtime_events_path) {
        path_len = snprintf_os(NULL, 0, T("%s/%ld.events"),
                               runtime_events_path, pid);
      } else {
        path_len = snprintf_os(NULL, 0, T("%ld.events"), pid);
      }
      if (path_len < 0) {
        caml_fatal_error("runtime_events: cannot format the ring buffer path");
      }

      /* The length is in char_os, which is wider than a byte on Windows. */
      current_ring_loc = caml_stat_alloc((path_len + 1) * sizeof(char_os));

      if (runtime_events_path) {
        err = snprintf_os(current_ring_loc, path_len + 1,
                          T("%s/%ld.events"), runtime_events_path, pid);
      } else {
        err = snprintf_os(current_ring_loc, path_len + 1,
                          T("%ld.events"), pid);
      }
      if (err != path_len) {
        caml_fatal_error("runtime_events: cannot format the ring buffer path");
      }
    }

    /* Computed in 64 bits: max_domains * ring_size_bytes can exceed the range
       of a 32-bit size_t at large OCAMLRUNPARAM e or d settings, so the result
       is checked before it is narrowed. */
    uint64_t ring_total_size =
        (uint64_t)RUNTIME_EVENTS_MAX_CUSTOM_EVENTS *
          sizeof(struct runtime_events_custom_event) +
        (uint64_t)caml_params->max_domains *
          ((uint64_t)ring_size_words * sizeof(uint64_t) +
                        sizeof(struct runtime_events_buffer_header)) +
        sizeof(struct runtime_events_metadata_header);

    if (ring_total_size > SIZE_MAX) {
      caml_fatal_error("Ring buffer of %" PRIu64 " bytes exceeds the address "
                       "space, reduce OCAMLRUNPARAM e or d", ring_total_size);
    }

    size_t current_ring_total_size = (size_t)ring_total_size;

#ifdef _WIN32
    if (current_ring_loc != NULL) {
      ring_file_handle = CreateFile(
        current_ring_loc,
        GENERIC_READ | GENERIC_WRITE,
        FILE_SHARE_READ | FILE_SHARE_WRITE,
        NULL,
        CREATE_ALWAYS,
        FILE_ATTRIBUTE_NORMAL,
        NULL
      );

      if (ring_file_handle == INVALID_HANDLE_VALUE) {
        char* ring_loc_u8 = caml_stat_strdup_of_os(current_ring_loc);
        if (ring_loc_u8) {
          caml_fatal_error("Couldn't open ring buffer file: %s",
                           ring_loc_u8);
          caml_stat_free(ring_loc_u8);
        } else {
          caml_fatal_error("Couldn't open ring buffer file");
        }
      }
    } else {
      /* the mapping is backed by Window's system paging file */
      ring_file_handle = INVALID_HANDLE_VALUE;
    }

    /* Shifting a 32-bit size_t by 32 is undefined, so widen first. */
    ring_handle = CreateFileMapping(
      ring_file_handle,
      NULL,
      PAGE_READWRITE,
      (DWORD)((uint64_t)current_ring_total_size >> 32),
      (DWORD)(current_ring_total_size & 0xFFFFFFFF),
      NULL
    );

    if (ring_handle == NULL) {
      caml_fatal_error("Could not create file mapping");
    }

    current_metadata = MapViewOfFile(
      ring_handle,
      FILE_MAP_ALL_ACCESS,
      0,
      0,
      0
    );

    if( current_metadata == NULL ) {
      caml_fatal_error("failed to map view of file");
    }
#else
    void *map;

    if (current_ring_loc != NULL) {
      int ring_fd =
          open(current_ring_loc, O_RDWR | O_CREAT, (S_IRUSR | S_IWUSR));

      if (ring_fd < 0) {
        caml_fatal_error("Couldn't open ring buffer loc: %s",
                          current_ring_loc);
      }

      if (ftruncate(ring_fd, current_ring_total_size) < 0) {
        caml_fatal_error("Can't resize ring buffer");
      }

      map = mmap(NULL, current_ring_total_size,
                 PROT_READ | PROT_WRITE, MAP_SHARED, ring_fd, 0);

      close(ring_fd);
    } else {
      /* use MAP_SHARED so forked children share this mapping
         (like the mapped events file) */
      map = mmap(NULL, current_ring_total_size, PROT_READ | PROT_WRITE,
                 MAP_SHARED | MAP_ANONYMOUS, -1, 0);
    }

    if (map == MAP_FAILED) {
      caml_fatal_error("Unable to mmap ring buffer");
    }

    current_metadata = map;
#endif
    ring_headers_length =
        caml_params->max_domains * sizeof(struct runtime_events_buffer_header);
    ring_data_length =
        caml_params->max_domains * ring_size_words * sizeof(uint64_t);

    current_metadata->version = RUNTIME_EVENTS_VERSION;
    current_metadata->max_domains = caml_params->max_domains;
    current_metadata->ring_header_size_bytes =
        sizeof(struct runtime_events_buffer_header);
    current_metadata->ring_size_bytes =
        ring_size_words * sizeof(uint64_t);
    current_metadata->ring_size_elements = ring_size_words;
    current_metadata->headers_offset =
        sizeof(struct runtime_events_metadata_header);

    /* strictly we can calculate this in a consumer but for simplicity we
        store it in the metadata header */
    current_metadata->data_offset =
      current_metadata->headers_offset + ring_headers_length;
    current_metadata->custom_events_offset =
      current_metadata->data_offset + ring_data_length;


    for (int domain_num = 0; domain_num < caml_params->max_domains;
         domain_num++) {
      /* we initialise each ring's metadata. We use the offset to the headers
         and then find the slot for each of domain in caml_params->max_domains
         */
      struct runtime_events_buffer_header *ring_buffer =
          (struct runtime_events_buffer_header
                *)((char *)current_metadata +
                  current_metadata->headers_offset +
                  domain_num * sizeof(struct runtime_events_buffer_header));

      ring_buffer->ring_head = 0;
      ring_buffer->ring_tail = 0;
    }

    mapping = caml_stat_alloc_noexc(sizeof(struct runtime_events_mapping));
    if (mapping == NULL) {
      caml_fatal_error("Unable to allocate ring buffer mapping");
    }
    mapping->base = current_metadata;
    mapping->size = current_ring_total_size;
    /* the reference held by the runtime */
    caml_atomic_counter_init(&mapping->refcount, 1);
    current_mapping = mapping;

    // at the same instant: snapshot user_events list and set
    // runtime_events_enabled to 1
    /* calling from STW */
    caml_plat_lock_blocking(&user_events_lock);
    value current_user_event = user_events;
    atomic_store_release(&runtime_events_enabled, 1);
    caml_plat_unlock(&user_events_lock);

    atomic_store_release(&runtime_events_paused, 0);

    caml_ev_lifecycle(EV_RING_START, pid);


    while (Is_some (current_user_event)) {
      value event = Field(current_user_event, 0);
      events_register_write_buffer(Int_val(Field(event, 0)), Field(event, 1));
      current_user_event = Field(current_user_event, 1);
    }


  }
}

/* create/teardown STWs

   The STW API does have an enter barrier before the handler code is
   run, however, the enter barrier itself calls the runtime events API
   after arrival, which may otherwise race with code inside the STW
   section. Thus, the barrier in the STWs below is needed both to
   ensure that all domains have actually reached the handler before we
   start/stop (to avoid the aforementioned race), and of course to
   ensure that the setup/teardown is observed by all domains returning
   from the STW. */

/* Stop the world section which calls [runtime_events_create_raw], used when we
   can't be sure there is only a single domain running. */
static void stw_create_runtime_events(
  caml_domain_state *domain_state, void *unused,
  int num_participating,
  caml_domain_state **participating_domains)
{
  /* Everyone must be stopped for starting and stopping runtime_events */
  Caml_global_barrier_if_final(num_participating) {
    runtime_events_create_from_stw_single();
  }
}

/* Stop-the-world which calls the teardown code */
static void stw_teardown_runtime_events(
  caml_domain_state *domain_state,
  void *remove_file_data, int num_participating,
  caml_domain_state **participating_domains)
{
  Caml_global_barrier_if_final(num_participating) {
    int remove_file = *(int*)remove_file_data;
    runtime_events_teardown_from_stw_single(remove_file);
  }
}

CAMLexport void caml_runtime_events_start(void) {
  while (!atomic_load_acquire(&runtime_events_enabled)) {
    caml_try_run_on_all_domains(&stw_create_runtime_events, NULL, NULL);
  }
}

CAMLexport void caml_runtime_events_pause(void) {
  if (!atomic_load_acquire(&runtime_events_enabled)) return;

  uintnat not_paused = 0;

  if( atomic_compare_exchange_strong(&runtime_events_paused, &not_paused, 1) ) {
    caml_ev_lifecycle(EV_RING_PAUSE, 0);
  }
}

CAMLexport void caml_runtime_events_resume(void) {
  if (!atomic_load_acquire(&runtime_events_enabled)) return;

  uintnat paused = 1;

  if( atomic_compare_exchange_strong(&runtime_events_paused, &paused, 0) ) {
    caml_ev_lifecycle(EV_RING_RESUME, 0);
  }
}

static inline int ring_is_active(void) {
    return
      atomic_load_relaxed(&runtime_events_enabled)
      && !atomic_load_relaxed(&runtime_events_paused);
}

CAMLexport int caml_runtime_events_are_active(void) {
  return (ring_is_active ());
}

/* Make the three functions above callable from OCaml */

CAMLprim value caml_ml_runtime_events_start(value vunit) {
  caml_runtime_events_start(); return Val_unit;
}

CAMLprim value caml_ml_runtime_events_pause(value vunit) {
  caml_runtime_events_pause(); return Val_unit;
}

CAMLprim value caml_ml_runtime_events_resume(value vunit) {
  caml_runtime_events_resume(); return Val_unit;
}

CAMLprim value caml_ml_runtime_events_path(value vunit) {
  CAMLparam0();
  CAMLlocal2 (res, str);
  res = Val_none;
  if (atomic_load_acquire(&runtime_events_enabled)
      && current_ring_loc != NULL) {
    /* The allocation might GC, which could allow another domain to
     * nuke current_ring_loc, so we snapshot it first. */
    char_os *current_ring_loc_str = caml_stat_strdup_os(current_ring_loc);
    str = caml_copy_string_of_os(current_ring_loc_str);
    caml_stat_free(current_ring_loc_str);
    res = caml_alloc_some(str);
  }

  CAMLreturn(res);
}

CAMLprim value caml_ml_runtime_events_are_active(void) {
  return Val_bool(caml_runtime_events_are_active());
}


static struct runtime_events_buffer_header *get_ring_buffer_by_domain_id
                                                              (int domain_id) {
  return (
      struct runtime_events_buffer_header *)((char *)current_metadata +
                            current_metadata->headers_offset +
                            domain_id *
                                current_metadata->ring_header_size_bytes);
}

static void write_to_ring(ev_category category, ev_message_type type,
                          int event_id, int event_length, uint64_t *content,
                          int word_offset) {

  /* account for header and timestamp (which are both uint64) */
  uint64_t length_with_header_ts = event_length + 2;

  /* We must fatal error if the event cannot fit in the ring buffer.
     Otherwise the loop below loops forever. In practice only the
     alloc event can hit this, which is emitted by the instrumented
     runtime. But users can also create arbitrarily sized events.
     Closes #13335.

     An event is only written whole, so one that would straddle the end of
     the ring is preceded by padding and written at the start instead. The
     loop below therefore has to fit the event plus that padding, and the
     padding can be one word short of the event itself. Half the ring is the
     largest event that always fits. Closes #15043. */
  if (2 * length_with_header_ts > ring_size_words) {
    int min_e = 0;
    while ((1ULL << min_e) < 2 * length_with_header_ts) min_e++;
    caml_fatal_error(
        "runtime_events: event of %" PRIu64 " words does not fit in the ring "
        "buffer (%d words, from OCAMLRUNPARAM=e=%" CAML_PRIuNAT "). "
        "Use OCAMLRUNPARAM=e=%d or higher.",
        length_with_header_ts, ring_size_words,
        caml_params->runtime_events_log_wsize, min_e);
  }

  /* there is a ring buffer (made up of header and data) for each domain */
  struct runtime_events_buffer_header *domain_ring_header =
      get_ring_buffer_by_domain_id(Caml_state->id);

  /* get the pointer to the data for this domain's ring buffer */
  uint64_t *ring_ptr = (uint64_t *)((char*)current_metadata +
                                    current_metadata->data_offset
                        + Caml_state->id * current_metadata->ring_size_bytes);

  /* the head and tail indexes for the current domain's ring buffer (out of
      the header) */
  uint64_t ring_head = atomic_load_acquire(&domain_ring_header->ring_head);
  uint64_t ring_tail = atomic_load_acquire(&domain_ring_header->ring_tail);

  /* since rings can only be powers of two in size, we use this mask to cheaply
    convert the head and tail indexes in to the physical offset in the ring
    buffer's data. */
  uint64_t ring_mask = current_metadata->ring_size_elements - 1;
  uint64_t ring_tail_offset = ring_tail & ring_mask;

  /* we avoid writing events that straddle the end of the ring buffer */
  uint64_t ring_distance_to_end =
      current_metadata->ring_size_elements - ring_tail_offset;
  /* when we might write an event that is bigger than the physical size
    remaining we add a padding event instead and then write the actual
    event to the start of the ring buffer */
  uint64_t padding_required = 0;

  uint64_t timestamp = caml_time_counter();

  /* length must be less than 2^10 */
  CAMLassert(event_length < RUNTIME_EVENTS_MAX_MSG_LENGTH);
  /* Runtime event with type EV_INTERNAL and id 0 is reserved for padding */
  CAMLassert(
    !(category == EV_RUNTIME && type.runtime == EV_INTERNAL && event_id == 0));

  /* work out if padding is required */
  if (ring_distance_to_end < length_with_header_ts) {
    padding_required = ring_distance_to_end;
  }

  /* First we check if a write would take us over the head */
  int head_advanced = 0;
  while ((ring_tail + length_with_header_ts + padding_required) - ring_head >=
         ring_size_words) {
    /* The write would over-write some old bit of data. Need to advance the
      head. */
    uint64_t head_header = ring_ptr[ring_head & ring_mask];

    ring_head += RUNTIME_EVENTS_ITEM_LENGTH(head_header);

    // advance the ring head
    atomic_store_release(&domain_ring_header->ring_head, ring_head);
    head_advanced = 1;
  }

  if (head_advanced) {
    /* The head advance must become visible before the stores that overwrite
       the slots it released. atomic_store_release orders accesses before the
       store, not after it, so without this fence a consumer can observe the
       overwriting stores while the old ring_head is still visible. It then
       reads overwritten data and cannot tell, because the head it re-reads
       says the slot was never released. */
    atomic_thread_fence(memory_order_release);
  }

  if (padding_required > 0) {
    ring_ptr[ring_tail_offset] =
        (ring_distance_to_end
         << 54); /* Padding header with size ring_distance_to_end
                    Readers will skip the message and go straight
                    to the beginning of the ring. */

    ring_tail += ring_distance_to_end;

    atomic_store_release(&domain_ring_header->ring_tail, ring_tail);

    ring_tail_offset = 0;
  }

  /* Below we write the header. See runtime_events.h for the layout structure
     of event headers.
  */

  ring_ptr[ring_tail_offset++] =
    RUNTIME_EVENTS_HEADER(
      length_with_header_ts,
      category == EV_RUNTIME,
      (category == EV_RUNTIME ? type.runtime : type.user),
      event_id);

  ring_ptr[ring_tail_offset++] = timestamp;
  if (content != NULL) {
    memcpy(&ring_ptr[ring_tail_offset], content + word_offset,
           event_length * sizeof(uint64_t));
  }
  atomic_store_release(&domain_ring_header->ring_tail,
                       ring_tail + length_with_header_ts);
}

/* Functions for putting runtime data on to the runtime_events */

void caml_ev_begin(ev_runtime_phase phase) {
  if ( ring_is_active() ) {
    write_to_ring(EV_RUNTIME, (ev_message_type){.runtime=EV_BEGIN}, phase, 0,
                  NULL, 0);
  }
}

void caml_ev_end(ev_runtime_phase phase) {
  if ( ring_is_active() ) {
    write_to_ring(EV_RUNTIME, (ev_message_type){.runtime=EV_EXIT}, phase, 0,
                  NULL, 0);
  }
}

void caml_ev_counter(ev_runtime_counter counter, uint64_t val) {
  if ( ring_is_active() ) {
    uint64_t buf[1];
    buf[0] = val;

    write_to_ring(
      EV_RUNTIME, (ev_message_type){.runtime=EV_COUNTER}, counter, 1, buf, 0);
  }
}

void caml_ev_lifecycle(ev_lifecycle lifecycle, int64_t data) {
  if ( ring_is_active() ) {
    write_to_ring(EV_RUNTIME, (ev_message_type){.runtime=EV_LIFECYCLE},
                  lifecycle, 1, (uint64_t *)&data, 0);
  }
}

static uint64_t alloc_buckets[RUNTIME_EVENTS_NUM_ALLOC_BUCKETS] = { 0, };

void caml_ev_alloc(uint64_t sz) {
  if ( !ring_is_active() )
    return;

  if (sz < 10 * RUNTIME_EVENTS_NUM_ALLOC_BUCKETS_SINGLE) {
    ++alloc_buckets[sz];
  } else if (sz - 10 * RUNTIME_EVENTS_NUM_ALLOC_BUCKETS_SINGLE
             < 10 * RUNTIME_EVENTS_NUM_ALLOC_BUCKETS_DECADE){
    ++alloc_buckets[sz / 10 + 9 * RUNTIME_EVENTS_NUM_ALLOC_BUCKETS_SINGLE];
  } else {
    ++alloc_buckets[RUNTIME_EVENTS_NUM_ALLOC_BUCKETS - 1];
  }
}

void caml_ev_alloc_flush(void) {
  if ( !ring_is_active() )
    return;

  write_to_ring(EV_RUNTIME, (ev_message_type){.runtime=EV_ALLOC}, 0,
                  RUNTIME_EVENTS_NUM_ALLOC_BUCKETS, alloc_buckets, 0);

  for (int i = 1; i < RUNTIME_EVENTS_NUM_ALLOC_BUCKETS; i++) {
    alloc_buckets[i] = 0;
  }
}

/* Registers the [index] -> [event_name] mapping in the dedicated space in the
   ring buffer */
void events_register_write_buffer(int idx, value event_name) {
  struct runtime_events_custom_event *custom_event =
    &((struct runtime_events_custom_event *)
      ((char *)current_metadata + current_metadata->custom_events_offset))[idx];

  strncpy(custom_event->name, String_val(event_name),
          RUNTIME_EVENTS_CUSTOM_EVENT_ID_LENGTH - 1);
}

CAMLprim value caml_runtime_events_user_register(value event_name,
  value event_tag, value event_type)
{
  CAMLparam3(event_name, event_tag, event_type);
  CAMLlocal2(list_item, event);

  uintnat index = atomic_fetch_add(&runtime_custom_event_index, 1);

  if (index >= RUNTIME_EVENTS_MAX_CUSTOM_EVENTS) {
    /* Saturate so that rejected calls cannot wrap the counter and reissue
       an id. */
    atomic_store_relaxed(&runtime_custom_event_index,
                         RUNTIME_EVENTS_MAX_CUSTOM_EVENTS);
    caml_invalid_argument(
      "Runtime_events.User.register: maximum number of custom events exceeded");
  }

  int length = caml_string_length(event_name);
  if (length > RUNTIME_EVENTS_CUSTOM_EVENT_ID_LENGTH - 1) {
    caml_invalid_argument(
      "Runtime_events.User.register: maximum length for event name exceeded");
  }

  if (!caml_string_is_c_safe(event_name)) {
    caml_invalid_argument(
      "Runtime_events.User.register: event name has null characters");
  }

  // type 'a t = {
  //  id: int;
  //  name: string;
  //  typ: 'a Type.t;
  //  tag: tag;
  //}
  event = caml_alloc_small(4, 0);
  Field(event, 0) = Val_int((intnat) index);
  Field(event, 1) = event_name;
  Field(event, 2) = event_type;
  Field(event, 3) = event_tag;


  /* Pre-allocate to avoid STW while holding [user_events_lock]. */
  list_item = caml_alloc_small(2, 0);

  /* [user_events_lock] can be acquired during STW, so we must use
     caml_plat_lock_blocking and be careful to avoid triggering any
     STW while holding it */
  caml_plat_lock_blocking(&user_events_lock);
  // critical section: when we update the user_events list we need to make sure
  // it is not updated while we construct the pointer to the next element

  if (atomic_load_acquire(&runtime_events_enabled)) {
    // Ring buffer is already available, we register the name
    events_register_write_buffer((int) index, event_name);
  }

  // event is added to the list of known events
  Field(list_item, 0) = event;
  Field(list_item, 1) = user_events;
  caml_modify_generational_global_root(&user_events, list_item);
  // end critical section
  caml_plat_unlock(&user_events_lock);

  CAMLreturn(event);
}

CAMLprim value caml_runtime_events_user_write(
  value write_buffer, value event, value event_content)
{
  CAMLparam3(write_buffer, event, event_content);
  CAMLlocal3(event_id, event_type, res);

  if ( !ring_is_active() )
    CAMLreturn(Val_unit);

  /* event type:
  type 'a t = {
    id: int;
    name: string;
    typ: 'a Type.t;
    tag: 'a tag option;
  }
  */
  event_id = Field(event, 0);

  event_type = Field(event, 2);
  /* event_type type:
  type 'a t =
  | Unit : unit t
  | Int : int t
  | Span : span t
  | Custom : 'a custom -> 'a t
  */

  // Check if event is custom or not.
  if (Is_block(event_type)) {
    // Custom { serialize; deserialize; id }
    value record = Field(event_type, 0);
    value serializer = Field(record, 0);

    /* The encoder may fill the buffer to RUNTIME_EVENTS_MAX_CUSTOM_VALUE_BYTES
       maximum, and the padding count is written one element beyond it. */
    CAMLassert(caml_string_length(write_buffer)
               >= RUNTIME_EVENTS_MAX_CUSTOM_VALUE_BYTES + sizeof(uint64_t));

    res = caml_callback2(serializer, write_buffer, event_content);

    /* Need to check whether the ring is active again as the ring might
     * potentially have been destroyed during the callback. */
    if ( !ring_is_active() )
      CAMLreturn(Val_unit);

    intnat len_bytes = Long_val(res);

    /* [encode] returns the number of bytes it wrote. The write buffer is
       RUNTIME_EVENTS_MAX_CUSTOM_VALUE_BYTES plus one element to hold the
       trailing padding count, so a longer value overflows the consumer
       read buffer. */
    if (len_bytes < 0 || len_bytes > RUNTIME_EVENTS_MAX_CUSTOM_VALUE_BYTES) {
      caml_invalid_argument(
        "Runtime_events.User.write: encode returned an invalid length");
    }

    uintnat len_64bit_word = (len_bytes + sizeof(uint64_t)) / sizeof(uint64_t);
    uintnat offset_index = len_64bit_word * sizeof(uint64_t) - 1;
    Bytes_val(write_buffer)[offset_index] = offset_index - len_bytes;
    write_to_ring(EV_USER, (ev_message_type){.user=EV_USER_MSG_TYPE_CUSTOM},
      Int_val(event_id), len_64bit_word, (uint64_t *) Bytes_val(write_buffer),
      0);

  } else {
    // Unit | Int | Span

    int event_type_id = Int_val(event_type);

    // Unit
    if (event_type_id == EV_USER_ML_TYPE_UNIT) {
      write_to_ring(EV_USER, (ev_message_type){.user=EV_USER_MSG_TYPE_UNIT},
        Int_val(event_id), 0, NULL, 0);
    }

    // Int
    if (event_type_id == EV_USER_ML_TYPE_INT) {
      uint64_t c_event_content = Long_val(event_content);
      write_to_ring(EV_USER, (ev_message_type){.user=EV_USER_MSG_TYPE_INT},
        Int_val(event_id), 1, &c_event_content, 0);
    }

    // Span
    if (event_type_id == EV_USER_ML_TYPE_SPAN) {
      // event_content type is Begin | End
      ev_user_message_type message_type;
      if (Int_val(event_content) == 0) {
        message_type = EV_USER_MSG_TYPE_SPAN_BEGIN;
      } else {
        message_type = EV_USER_MSG_TYPE_SPAN_END;
      }
      write_to_ring(EV_USER, (ev_message_type){.user=message_type},
        Int_val(event_id), 0, NULL, 0);
    }
  }

  CAMLreturn (Val_unit);
}

/* Find which event has the given name using the list of globally known events.
   If the event is not globally known but the type is one of the known types,
   then it can be partially reconstructed, the only missing information being
   the associated tag. This function returns an event structure, except when the
   event is unknown and the event type id is EV_USER_ML_TYPE_CUSTOM. */
CAMLexport value caml_runtime_events_user_resolve(
  char* event_name, ev_user_ml_type event_type_id)
{
  CAMLparam0();
  CAMLlocal3(event, cur_event_name, ml_event_name);

  // TODO: it might be possible to atomic load instead
  caml_plat_lock_blocking(&user_events_lock);
  value current_user_event = user_events;
  caml_plat_unlock(&user_events_lock);

  // which try to find an event with the matching name
  while (Is_some (current_user_event)) {
    event = Field(current_user_event, 0);
    cur_event_name = Field(event, 1);

    if (strncmp(String_val(cur_event_name), event_name,
                RUNTIME_EVENTS_CUSTOM_EVENT_ID_LENGTH) == 0) {
      CAMLreturn(event);
    }

    current_user_event = Field(current_user_event, 1);
  }

  if (event_type_id != EV_USER_ML_TYPE_CUSTOM) {
    // the event is not known, but its type is known
    // as we know the event type the event can be reconstructed
    value event_type = Val_int(event_type_id);
    uintnat event_name_len = strnlen(event_name,
                                      RUNTIME_EVENTS_CUSTOM_EVENT_ID_LENGTH);
    ml_event_name = caml_alloc_initialized_string(event_name_len, event_name);
    event = caml_runtime_events_user_register(ml_event_name, Val_none,
                                              event_type);

    CAMLreturn(event);
  }

  CAMLreturn (Val_none);
}
