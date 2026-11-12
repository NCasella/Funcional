/* SectionEntropy fixture: the config is RC4-encrypted into the .sealed section,
 * so `strings` finds none of it and the section's entropy sits near 8.0. Inert --
 * unseal_config decrypts it in memory with the embedded key and prints the first
 * line; nothing is executed. */
#include <stdio.h>
#include <string.h>

#define SEALED_SIZE 8192

static const unsigned char seal_key[] = "fixture-key";

__attribute__((section(".sealed")))
unsigned char sealed_config[SEALED_SIZE] = { 1 };

static void swap_bytes(unsigned char *a, unsigned char *b) {
  unsigned char t = *a;
  *a = *b;
  *b = t;
}

static void schedule_key(unsigned char state[256], const unsigned char *key, size_t key_len) {
  for (int i = 0; i < 256; i++) state[i] = (unsigned char)i;
  for (int i = 0, j = 0; i < 256; i++) {
    j = (j + state[i] + key[i % key_len]) & 0xff;
    swap_bytes(&state[i], &state[j]);
  }
}

static void apply_keystream(unsigned char state[256], const unsigned char *in,
                            unsigned char *out, size_t len) {
  for (size_t n = 0, i = 0, j = 0; n < len; n++) {
    i = (i + 1) & 0xff;
    j = (j + state[i]) & 0xff;
    swap_bytes(&state[i], &state[j]);
    out[n] = in[n] ^ state[(state[i] + state[j]) & 0xff];
  }
}

static void unseal_config(unsigned char *plaintext) {
  unsigned char state[256];
  schedule_key(state, seal_key, sizeof seal_key - 1);
  apply_keystream(state, sealed_config, plaintext, SEALED_SIZE);
}

int main(void) {
  static unsigned char config[SEALED_SIZE];
  unseal_config(config);
  const unsigned char *line_end = memchr(config, '\n', SEALED_SIZE);
  int first_line_len = line_end ? (int)(line_end - config) : 0;
  printf("unsealed config: %.*s\n", first_line_len, (const char *)config);
  return 0;
}
