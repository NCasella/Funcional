/* SegmentWX fixture: an unpacker stub whose own code is writable and executable
 * (one RWX PT_LOAD via -Wl,-N), so it can rewrite its instructions at run time --
 * the mechanism packers and decryptor stubs rely on. Inert: it patches one
 * immediate and exits 42 to prove the rewrite ran. Also the base of combo. */

static unsigned char stub[] = { 0xb8, 0x00, 0x00, 0x00, 0x00, 0xc3 };

static void sys_exit(int code) {
  __asm__ volatile ("syscall" :: "a"(60), "D"(code) : "memory");
}

void _start(void) {
  int (*run)(void) = (int (*)(void))stub;
  int before = run();
  stub[1] = 42;
  int after = run();
  sys_exit(before + after);
}
