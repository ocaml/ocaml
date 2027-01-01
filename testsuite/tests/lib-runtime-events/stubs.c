#define CAML_NAME_SPACE

#include <caml/alloc.h>
#include <caml/runtime_events.h>
#include <caml/runtime_events_consumer.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#include <assert.h>
#include <string.h>

struct counters {
    int minor_started;
    int major_started;
    int minors;
    int majors;
};

void start_runtime_events() {
    caml_runtime_events_start();
}

int ev_begin(int domain_id, void* callback_data,
                uint64_t timestamp, ev_runtime_phase phase) {
    struct counters* tmp_counters = (struct counters*)callback_data;
    switch( phase ) {
        case EV_MINOR:
            tmp_counters->minor_started = 1;
            break;
        case EV_MAJOR:
            tmp_counters->major_started = 1;
            break;
        default:
            break;
    }

    return 1;
}

int ev_end(int domain_id, void* callback_data, uint64_t timestamp,
                ev_runtime_phase phase) {
    struct counters* tmp_counters = (struct counters*)callback_data;
    switch( phase ) {
        case EV_MINOR:
            assert(tmp_counters->minor_started);
            tmp_counters->minor_started = 0;
            tmp_counters->minors++;
            break;
        case EV_MAJOR:
            assert(tmp_counters->major_started);
            tmp_counters->major_started = 0;
            tmp_counters->majors++;
            break;
        default:
            break;
    }

    return 1;
}

value get_event_counts(void) {
    CAMLparam0();
    CAMLlocal1(counts_tuple);
    runtime_events_error res;
    uintnat events_consumed;

    struct counters tmp_counters = { 0 };

    counts_tuple = caml_alloc_small(2, 0);

    struct caml_runtime_events_cursor* cursor;

    res = caml_runtime_events_create_cursor(NULL, -1, &cursor);

    if( res != E_SUCCESS ) {
        caml_failwith("Runtime_events.get_event_counts: invalid or non-existent cursor");
    }

    caml_runtime_events_set_runtime_begin(cursor, &ev_begin);
    caml_runtime_events_set_runtime_end(cursor, &ev_end);

    res = caml_runtime_events_read_poll(cursor, &tmp_counters, 0,
                                   &events_consumed);

    if( res != E_SUCCESS ) {
        caml_failwith("Runtime_events.get_event_counts: error reading from rings");
    }

    Field(counts_tuple, 0) = Val_long(tmp_counters.minors);
    Field(counts_tuple, 1) = Val_long(tmp_counters.majors);

    caml_runtime_events_free_cursor(cursor);

    CAMLreturn(counts_tuple);
}

/* Checks that every callback setter declared in runtime_events_consumer.h can
   be used from C, and that user events reach the right callback. */

struct seen {
    int begins;
    int ends;
    int counters;
    int lifecycles;
    int units;
    int span_begins;
    int span_ends;
    int ints;
    int customs;
};

static int on_begin(int domain_id, void* callback_data, uint64_t timestamp,
                    ev_runtime_phase phase) {
    ((struct seen*)callback_data)->begins++;
    return 1;
}

static int on_end(int domain_id, void* callback_data, uint64_t timestamp,
                  ev_runtime_phase phase) {
    ((struct seen*)callback_data)->ends++;
    return 1;
}

static int on_counter(int domain_id, void* callback_data, uint64_t timestamp,
                      ev_runtime_counter counter, uint64_t val) {
    ((struct seen*)callback_data)->counters++;
    return 1;
}

/* Only called with the instrumented runtime */
static int on_alloc(int domain_id, void* callback_data, uint64_t timestamp,
                    uint64_t* sz) {
    return 1;
}

static int on_lifecycle(int domain_id, void* callback_data, int64_t timestamp,
                        ev_lifecycle lifecycle, int64_t data) {
    ((struct seen*)callback_data)->lifecycles++;
    return 1;
}

/* Only called if the ring overflows */
static int on_lost_events(int domain_id, void* callback_data,
                          uint64_t lost_words) {
    return 1;
}

static int on_user_unit(int domain_id, void* callback_data, int64_t timestamp,
                        uintnat event_id, char* event_name) {
    assert(strcmp(event_name, "test.unit") == 0);
    ((struct seen*)callback_data)->units++;
    return 1;
}

static int on_user_span(int domain_id, void* callback_data, int64_t timestamp,
                        uintnat event_id, char* event_name,
                        ev_user_span span) {
    struct seen* seen = (struct seen*)callback_data;
    assert(strcmp(event_name, "test.span") == 0);
    if( span == EV_USER_SPAN_BEGIN ) {
        seen->span_begins++;
    } else {
        assert(span == EV_USER_SPAN_END);
        seen->span_ends++;
    }
    return 1;
}

static int on_user_int(int domain_id, void* callback_data, int64_t timestamp,
                       uintnat event_id, char* event_name, uint64_t val) {
    assert(strcmp(event_name, "test.int") == 0);
    assert(val == 17);
    ((struct seen*)callback_data)->ints++;
    return 1;
}

static int on_user_custom(int domain_id, void* callback_data,
                          int64_t timestamp, uintnat event_id,
                          char* event_name, uintnat event_data_len,
                          uint64_t* event_data) {
    const unsigned char* data = (const unsigned char*)event_data;
    uintnat last = event_data_len * sizeof(uint64_t) - 1;
    assert(strcmp(event_name, "test.custom") == 0);
    /* the last byte is the number of padding bytes before it */
    assert(last - data[last] == strlen("hello"));
    assert(memcmp(data, "hello", strlen("hello")) == 0);
    ((struct seen*)callback_data)->customs++;
    return 1;
}

value check_all_callbacks(value unit) {
    CAMLparam1(unit);
    struct caml_runtime_events_cursor* cursor;
    struct seen seen = { 0 };

    if( caml_runtime_events_create_cursor(NULL, -1, &cursor) != E_SUCCESS ) {
        caml_failwith("check_all_callbacks: cannot create cursor");
    }

    caml_runtime_events_set_runtime_begin(cursor, &on_begin);
    caml_runtime_events_set_runtime_end(cursor, &on_end);
    caml_runtime_events_set_runtime_counter(cursor, &on_counter);
    caml_runtime_events_set_alloc(cursor, &on_alloc);
    caml_runtime_events_set_lifecycle(cursor, &on_lifecycle);
    caml_runtime_events_set_lost_events(cursor, &on_lost_events);
    caml_runtime_events_set_user_unit(cursor, &on_user_unit);
    caml_runtime_events_set_user_span(cursor, &on_user_span);
    caml_runtime_events_set_user_int(cursor, &on_user_int);
    caml_runtime_events_set_user_custom(cursor, &on_user_custom);

    if( caml_runtime_events_read_poll(cursor, &seen, 0, NULL) != E_SUCCESS ) {
        caml_failwith("check_all_callbacks: error reading from rings");
    }
    caml_runtime_events_free_cursor(cursor);

    assert(seen.begins > 0);
    assert(seen.ends > 0);
    assert(seen.counters > 0);
    assert(seen.lifecycles > 0);
    assert(seen.units == 1);
    assert(seen.span_begins == 1);
    assert(seen.span_ends == 1);
    assert(seen.ints == 1);
    assert(seen.customs == 1);

    CAMLreturn(Val_unit);
}
