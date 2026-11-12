/* Overlay fixture: a stager carrying an RC4-encrypted second stage appended past
 * the mapped image. Inert -- it carves the overlay, decrypts it in memory with an
 * embedded key, and prints the decoded header; it never runs the stage. The C2
 * string is defanged analysis bait. */
#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

static const char stage_key[] = "stage-key";
static const char fallback_channel[] = "hxxps://cdn.update-service[.]invalid/gate";

static uint64_t read_le(const unsigned char *p, int width) {
  uint64_t value = 0;
  for (int i = 0; i < width; i++) value |= (uint64_t)p[i] << (8 * i);
  return value;
}

static uint64_t mapped_image_end(const unsigned char *image) {
  uint64_t table = read_le(image + 0x28, 8);
  uint16_t entry_size = (uint16_t)read_le(image + 0x3a, 2);
  uint16_t entry_count = (uint16_t)read_le(image + 0x3c, 2);
  uint64_t end = table + (uint64_t)entry_count * entry_size;
  for (uint16_t i = 0; i < entry_count; i++) {
    const unsigned char *entry = image + table + (uint64_t)i * entry_size;
    if (read_le(entry + 4, 4) == 8) continue;
    uint64_t section_end = read_le(entry + 0x18, 8) + read_le(entry + 0x20, 8);
    if (section_end > end) end = section_end;
  }
  return end;
}

static void swap_bytes(unsigned char *a, unsigned char *b) {
  unsigned char t = *a;
  *a = *b;
  *b = t;
}

static void rc4_decrypt(const char *key, const unsigned char *in, unsigned char *out, size_t len) {
  unsigned char state[256];
  size_t key_len = strlen(key);
  for (int i = 0; i < 256; i++) state[i] = (unsigned char)i;
  for (int i = 0, j = 0; i < 256; i++) {
    j = (j + state[i] + (unsigned char)key[i % key_len]) & 0xff;
    swap_bytes(&state[i], &state[j]);
  }
  for (size_t n = 0, i = 0, j = 0; n < len; n++) {
    i = (i + 1) & 0xff;
    j = (j + state[i]) & 0xff;
    swap_bytes(&state[i], &state[j]);
    out[n] = in[n] ^ state[(state[i] + state[j]) & 0xff];
  }
}

static unsigned char *load_self(long *size) {
  FILE *self = fopen("/proc/self/exe", "rb");
  if (!self) return NULL;
  fseek(self, 0, SEEK_END);
  *size = ftell(self);
  unsigned char *image = malloc(*size);
  rewind(self);
  if (!image || fread(image, 1, *size, self) != (size_t)*size) {
    free(image);
    fclose(self);
    return NULL;
  }
  fclose(self);
  return image;
}

int main(void) {
  long size = 0;
  unsigned char *image = load_self(&size);
  if (!image) return 1;

  long offset = (long)mapped_image_end(image);
  if (size <= offset) {
    printf("no bundled stage; falling back to %s\n", fallback_channel);
    free(image);
    return 0;
  }

  size_t stage_len = size - offset;
  unsigned char *stage = malloc(stage_len);
  rc4_decrypt(stage_key, image + offset, stage, stage_len);
  const unsigned char *line_end = memchr(stage, '\n', stage_len);
  int header_len = line_end ? (int)(line_end - stage) : 0;
  printf("decoded stage at 0x%lx: %.*s\n", offset, header_len, (const char *)stage);

  free(stage);
  free(image);
  return 0;
}
