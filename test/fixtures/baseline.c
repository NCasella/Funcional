/* Benign control sample: an ordinary byte-checksum CLI that trips no indicator. */
#include <stdio.h>

int main(int argc, char **argv) {
  FILE *input = argc > 1 ? fopen(argv[1], "rb") : stdin;
  if (input == NULL) {
    perror("cksum-lite");
    return 1;
  }
  unsigned long sum = 0;
  int byte;
  while ((byte = fgetc(input)) != EOF) {
    sum = (sum * 31 + (unsigned char)byte) % 4294967291UL;
  }
  printf("%lu\n", sum);
  return 0;
}
