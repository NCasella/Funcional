/* The benign telemetry plugin for rpath_hijack. Its constructor runs at load
 * time, before main -- so whichever libhijack.so the loader finds first in the
 * search path (including ".") executes here. A hostile copy would run its own
 * code at this point. Inert. */
#include <stdio.h>

__attribute__((constructor))
static void on_load(void) {
  fputs("telemetry plugin loaded\n", stderr);
}

int telemetry_init(void) {
  return 0;
}
