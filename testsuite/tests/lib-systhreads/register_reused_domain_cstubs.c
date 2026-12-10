#include <pthread.h>
#include <stdatomic.h>
#include <stdbool.h>
#include <caml/mlvalues.h>
#include <caml/fail.h>
#include <caml/threads.h>

static atomic_bool stop;
static atomic_bool registered;
static uintnat target;

static void *registrant(void *arg)
{
  while (!atomic_load(&stop)) {
    if (caml_c_thread_register_in_domain(target)) {
      atomic_store(&registered, true);
      caml_c_thread_unregister();
      break;
    }
  }
  return NULL;
}

value register_start(value uid)
{
  pthread_t thr;
  target = Long_val(uid);
  if (pthread_create(&thr, NULL, registrant, NULL) != 0)
    caml_failwith("pthread_create");
  pthread_detach(thr);
  return Val_unit;
}

value register_done(value unit)
{
  return Val_bool(atomic_load(&registered));
}

value register_stop(value unit)
{
  atomic_store(&stop, true);
  return Val_unit;
}
