"""Run the 310654-05 Burst write and verify code with py65 and scripted WD inputs."""
from pathlib import Path
import sys

from py65.devices.mpu6502 import MPU


def write(rom, size, fault):
    cpu = MPU(pc=0x8e45)
    mem = cpu.memory
    mem[0x8000:] = rom
    mem[0x44], mem[0x271] = size // 256, 255
    mem[0x5e] = 0xa0
    mem[0x1b3] = int(fault == "skip")
    mem[0x1800] = 4  # host clock for status transfer
    data = bytes((i ^ (i >> 8) ^ 0x5b) & 255 for i in range(size))
    mem[0x300:0x300 + size] = data
    written = bytearray()
    pos = 0
    carry = None
    for _ in range(40000):
        pc = cpu.pc
        if pc == 0x8859:  # command accepted
            mem[0x2000] = 1
        elif pc == 0x8e66:
            mem[0x2000] = {"protected": 0x40, "no disk": 0x80}.get(fault, 3)
        elif pc == 0x8e74:
            written.append(cpu.a)
        elif pc == 0x8ee1:  # verify read, busy + DRQ
            mem[0x2000] = 0 if fault == "short" and pos == 17 else 3
            mem[0x2003] = written[pos]
            if fault == "mismatch" and pos == size - 1:
                mem[0x2003] ^= 1
            pos += 1
        elif pc in (0x8866, 0x883d):
            mem[0x2000] = 8 if fault == "CRC" else 0
        elif pc == 0x8e91:
            carry = cpu.p & 1
        elif pc == 0xab12:  # STA $400C, actual status byte sent to host
            cpu.step()
            assert written == (b"" if fault in ("protected", "no disk") else data)
            return carry, mem[0x400c]
        cpu.step()
    raise AssertionError(f"timeout at ${cpu.pc:04x}")


rom = Path(sys.argv[1] if len(sys.argv) > 1 else "1571-rom.310654-05-patched.bin").read_bytes()
for size in (512, 1024):
    for fault, expected in {
        "match": (0, 0xa1), "mismatch": (1, 0xa7), "short": (1, 0xa7),
        "CRC": (0, 0xa9), "skip": (0, 0xa1),
        "protected": (None, 0xa7), "no disk": (None, 0xa7),
    }.items():
        carry, status = write(rom, size, fault)
        print(f"{size} {fault}: C={carry}, status=${status:02X}")
        assert (carry, status) == expected
