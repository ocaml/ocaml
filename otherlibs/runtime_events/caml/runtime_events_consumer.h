/**************************************************************************/
/*                                                                        */
/*                                 OCaml                                  */
/*                                                                        */
/*                          Sadiq Jaffer, Opsian                          */
/*                                                                        */
/*   Copyright 2022 Opsian Ltd                                            */
/*                                                                        */
/*   All rights reserved.  This file is distributed under the terms of    */
/*   the GNU Lesser General Public License version 2.1, with the          */
/*   special exception on linking described in the file LICENSE.          */
/*                                                                        */
/**************************************************************************/

#ifndef CAML_RUNTIME_EVENTS_CONSUMER_H
#define CAML_RUNTIME_EVENTS_CONSUMER_H

/* This file contains the runtime_events consumer functionality. For producer
   functionality and functions for starting/pausing/resuming runtime events
   see `caml/runtime_events.h`. */

#include "caml/runtime_events.h"

#ifdef __cplusplus
extern "C" {
#endif

/* Create a cursor to read events from an runtime_events. Cursors can be created
   for runtime_events in and out of process. An runtime_events may have
   multiple cursors reading from it at any point in time and a program may have
   multiple cursors open concurrently (for example if multiple consumers want
   different sets of events). To create one for the current process, pass
   [runtime_events_path] as NULL and a [pid] < 0. Otherwise
   [runtime_events_path] is a path to a directory containing the .events
   files. [pid] is the process id (or equivalent) of the startup OCaml process.
   The resulting cursor can be used with `caml_runtime_events_read_poll` to read
   events from the runtime_events ring-buffers. */
CAMLextern runtime_events_error
caml_runtime_events_create_cursor(const char_os* runtime_events_path, int pid,
                             struct caml_runtime_events_cursor **cursor_res);

/* The following functions set callbacks on the cursor to be called with
   matching events when the cursor is polled. These return an int, 1 if
   processing should continue or 0 if the cursor poll should stop at the
   current event */

/* Set the runtime_begin event callback on the cursor */
CAMLextern void caml_runtime_events_set_runtime_begin(
    struct caml_runtime_events_cursor *cursor,
    int (*f)(int domain_id, void *callback_data, uint64_t timestamp,
             ev_runtime_phase phase));

/* Set the runtime_end event callback on the cursor */
CAMLextern void caml_runtime_events_set_runtime_end(
    struct caml_runtime_events_cursor *cursor,
    int (*f)(int domain_id, void *callback_data, uint64_t timestamp,
             ev_runtime_phase phase));

/* Set the runtime_counter event callback on the cursor */
CAMLextern void caml_runtime_events_set_runtime_counter(
    struct caml_runtime_events_cursor *cursor,
    int (*f)(int domain_id, void *callback_data, uint64_t timestamp,
             ev_runtime_counter counter, uint64_t val));

/* Set the alloc event callback on the cursor */
CAMLextern void
caml_runtime_events_set_alloc(struct caml_runtime_events_cursor *cursor,
                              int (*f)(int domain_id, void *callback_data,
                                       uint64_t timestamp, uint64_t *sz));

/* Set the lifecycle event callback on the cursor */
CAMLextern void caml_runtime_events_set_lifecycle(
    struct caml_runtime_events_cursor *cursor,
    int (*f)(int domain_id, void *callback_data, int64_t timestamp,
              ev_lifecycle lifecycle, int64_t data));

/* Set the lost events callback on the cursor */
CAMLextern void caml_runtime_events_set_lost_events(
    struct caml_runtime_events_cursor *cursor,
    int (*f)(int domain_id, void *callback_data, uint64_t lost_words));

/* The following functions set the user event callbacks on the cursor, one for
   each kind of event type. [event_id] and [event_name] identify the event, as
   registered with [Runtime_events.User.register]. */

/* Set the callback for user events of type [Runtime_events.Type.unit] */
CAMLextern void caml_runtime_events_set_user_unit(
    struct caml_runtime_events_cursor *cursor,
    int (*f)(int domain_id, void *callback_data, int64_t timestamp,
             uintnat event_id, char* event_name));

/* Set the callback for user events of type [Runtime_events.Type.span] */
CAMLextern void caml_runtime_events_set_user_span(
    struct caml_runtime_events_cursor *cursor,
    int (*f)(int domain_id, void *callback_data, int64_t timestamp,
             uintnat event_id, char* event_name, ev_user_span span));

/* Set the callback for user events of type [Runtime_events.Type.int] */
CAMLextern void caml_runtime_events_set_user_int(
    struct caml_runtime_events_cursor *cursor,
    int (*f)(int domain_id, void *callback_data, int64_t timestamp,
             uintnat event_id, char* event_name, uint64_t val));

/* Set the callback for user events of types created with
   [Runtime_events.Type.register]. [event_data] holds the encoded value, padded
   to [event_data_len] 64-bit words. The last byte of the last word is the
   number of padding bytes that precede it. */
CAMLextern void caml_runtime_events_set_user_custom(
    struct caml_runtime_events_cursor *cursor,
    int (*f)(int domain_id, void *callback_data, int64_t timestamp,
             uintnat event_id, char* event_name,
             uintnat event_data_len, uint64_t* event_data));

/* frees a cursor obtained from caml_runtime_events_creator_cursor */
CAMLextern void
caml_runtime_events_free_cursor(struct caml_runtime_events_cursor *cursor);

/* polls the runtime_events pointed to by [cursor] and calls the appropriate
   callback for each new event up to at most [max_events] times. 0 for
   [max_events] indicates no limit to the number of callbacks. Returns the
   number of events consumed in [events_consumed], if set. [callback_data] is
   passed to any callbacks run for events. */
CAMLextern runtime_events_error caml_runtime_events_read_poll(
    struct caml_runtime_events_cursor *cursor,
    void *callback_data,
    uintnat max_events, uintnat *events_consumed);

#ifdef __cplusplus
}
#endif

#endif /* CAML_RUNTIME_EVENTS_CONSUMER_H */
