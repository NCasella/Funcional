/* RunPath fixture: an agent that loads a telemetry plugin by bare name, built
 * with a relative DT_RPATH (".") so the loader resolves it from the CWD. Drop a
 * hostile libhijack.so alongside it and that copy loads first. Inert. */
#include <stdio.h>

extern int telemetry_init(void);

int main(void) {
  printf("agent starting\n");
  return telemetry_init();
}
