#!/usr/bin/env bash
# Rebuild the crafted fixture corpus. Each binary is INERT: its structure trips
# an indicator; none runs a real payload or touches the network, and the C2-style
# strings are defanged bait. Outputs are *.out (gitignored).
#
# Usage: ./build.sh [OUTDIR]   (OUTDIR defaults to this script's directory)
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
out="${1:-$here}"
mkdir -p "$out"

rc4_seal() {  # key plaintext size target
  python3 -I - "$1" "$2" "$3" "$4" <<'EOF'
import sys
key, line, size, target = sys.argv[1].encode(), sys.argv[2].encode(), int(sys.argv[3]), sys.argv[4]
plaintext = (line * (size // len(line) + 1))[:size]
state = list(range(256))
j = 0
for i in range(256):
    j = (j + state[i] + key[i % len(key)]) % 256
    state[i], state[j] = state[j], state[i]
i = j = 0
sealed = bytearray()
for b in plaintext:
    i = (i + 1) % 256
    j = (j + state[i]) % 256
    state[i], state[j] = state[j], state[i]
    sealed.append(b ^ state[(state[i] + state[j]) % 256])
open(target, "wb").write(sealed)
EOF
}

# -- baseline: an ordinary dynamically-linked PIE that trips no indicator.
gcc -o "$out/baseline.out" "$here/baseline.c"

# -- SegmentWX: selfmod rewrites its own RWX code (exit 42); combo reuses it with
#    e_entry redirected out of every mapped region to also trip EntryNotInExecLoad.
gcc -nostdlib -static -Wl,-N -o "$out/selfmod.out" "$here/selfmod.c"
gcc -nostdlib -static -Wl,-N -Wl,-e,0x999999 -o "$out/combo.out" "$here/selfmod.c"

# -- EntryNotInExecLoad: e_entry redirected onto a data variable.
gcc -Wl,-e,infection_marker -o "$out/entry_data.out" "$here/entry_data.c"

# -- Overlay: an RC4-encrypted stage appended past the mapped image.
rc4_seal "stage-key" $'stage=cron-persist\nc2=hxxps://cdn.update-service[.]invalid/gate\nsleep=3600\n' 8192 "$out/stage.bin"
gcc -o "$out/dropper.out" "$here/dropper.c"
cat "$out/stage.bin" >> "$out/dropper.out"

# -- SectionEntropy: a config sealed with RC4 into the .sealed section.
rc4_seal "fixture-key" $'c2=hxxps://cdn.update-service[.]invalid/gate\nsleep=3600\nkey=DEMO-0000-0000\n' 8192 "$out/sealed.bin"
gcc -o "$out/packed.out" "$here/packed.c"
objcopy --update-section .sealed="$out/sealed.bin" "$out/packed.out"

# -- SectionHeadersStripped + NoSymbolTable (not yet wired into extractIndicators).
gcc -o "$out/stripped.out" "$here/stripped.c"
strip -s "$out/stripped.out"
objcopy --strip-section-headers "$out/stripped.out"

# -- RunPath: a bare-name plugin dependency resolved via a relative DT_RPATH.
gcc -shared -fPIC -o "$out/libhijack.so" "$here/hijack_lib.c"
gcc -o "$out/rpath_hijack.out" "$here/rpath_hijack.c" -L"$out" -lhijack \
    -Wl,--disable-new-dtags -Wl,-rpath,.

# -- kitchen-sink: one sample stacking sealed section + strip + rpath + overlay.
gcc -o "$out/kitchen_sink.out" "$here/packed.c" \
    -Wl,--disable-new-dtags -Wl,-rpath,.
objcopy --update-section .sealed="$out/sealed.bin" "$out/kitchen_sink.out"
strip -s "$out/kitchen_sink.out"
objcopy --strip-section-headers "$out/kitchen_sink.out"
cat "$out/stage.bin" >> "$out/kitchen_sink.out"

rm -f "$out/stage.bin" "$out/sealed.bin"
echo "built corpus in $out"
