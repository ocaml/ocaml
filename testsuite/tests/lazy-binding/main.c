#include <stdio.h>
#include <string.h>
#include <caml/mlvalues.h>
#include <caml/callback.h>

/* Runs the cases named on the command line. [regs] runs twice and compares:
   a call through a PLT slot would run the resolver only the first time. */
int main(int argc, char **argv)
{
  char r1[256], r2[256];
  caml_startup(argv);
  for (int i = 1; i < argc; i++) {
    const value *f = caml_named_value(argv[i]);
    if (strcmp(argv[i], "regs") == 0) {
      snprintf(r1, sizeof(r1), "%s",
               String_val(caml_callback(*f, Val_int(7))));
      snprintf(r2, sizeof(r2), "%s",
               String_val(caml_callback(*f, Val_int(7))));
      if (strcmp(r1, r2) == 0) printf("regs: same\n");
      else printf("regs: differ\n  %s\n  %s\n", r1, r2);
    } else {
      printf("%s: %s\n", argv[i], String_val(caml_callback(*f, Val_int(7))));
    }
    fflush(stdout);
  }
  return 0;
}
