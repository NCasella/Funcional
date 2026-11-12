/* Build: see build.sh (target: stripped)
 *   gcc -o stripped stripped.c
 *   strip -s stripped                          # erase .symtab
 *   objcopy --strip-section-headers stripped   # erase the section header table
 *
 * Mimics: an anti-analysis binary. The two build steps above do not change what
 * the program DOES -- they erase the metadata an analyst relies on. That is the
 * whole technique, and it is why the "danger" is not a line of C: stripping is
 * the ABSENCE of information, performed after compilation. ATT&CK T1027 / T1070.
 *
 * What the source shows instead is the MATERIAL the build destroys. Compile it
 * and run `nm stripped` / `readelf -S stripped`: you see decrypt_config,
 * check_license, and the section names. Then run the strip steps and look
 * again -- the symbols are gone and "there are no sections in this file". A tool
 * that rebuilds a binary section-by-section is now blind, yet the kernel still
 * runs it from program headers alone.
 *
 */
#include <stdio.h>

static int decrypt_config(int seed) {
  return seed ^ 0x5a5a;            /* a named routine that strip -s erases */
}

static int check_license(int key) {
  return key == decrypt_config(0x1234);
}

int main(void) {
  printf("license ok: %d\n", check_license(0));
  return 0;
}
