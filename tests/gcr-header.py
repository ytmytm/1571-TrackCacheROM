"""Check the GCR header at the ROM handoff on a cache hit (issue #2)."""
from pathlib import Path
import sys

from py65.devices.mpu6502 import MPU


def check(rom, native):
    entry, resume = (0x960d, 0x970a) if native else (0xf4d1, 0xf4ed)
    cpu = MPU(pc=entry)
    mem = cpu.memory
    mem[0x8000:] = rom
    mem[0x30:0x34] = [0, 3, 0x0a, 0]  # BUFPNT, HDRPNT
    mem[0x7efd:0x7f00] = [0 if native else 0xff, 2, 17]  # mode, count, track
    mem[0x7f00:0x7f02] = [6, 12]
    mem[0x18:0x1a] = [18, 1]  # stale decoded header
    for sector in (12, 6):
        mem[0x0a:0x0c] = [17, sector]
        cpu.pc = entry
        for _ in range(3000):
            if cpu.pc == resume:
                break
            cpu.step()
        else:
            raise AssertionError(f'no cache return at ${resume:04x}')
        actual = mem[0x18:0x1a]
        assert actual == [17, sector], (hex(resume), actual, [17, sector])


for path in sys.argv[1:] or ['1571-rom.310654-05-patched.bin', '1571cr-rom.318047-01-patched.bin']:
    image = Path(path).read_bytes()
    for native in (False, True):
        check(image, native)
        print(path, '1571' if native else '1541', 'OK')
