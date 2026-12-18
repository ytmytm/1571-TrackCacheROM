# 1571 MFM Burst write verification

## DOS 310654-05

A successful compare used to return Burst error 7. The final CPY at
`$8EF4` sets carry on equality. INY and DEX leave carry unchanged.
The last DEX leaves X zero and BEQ reaches `$8F10`. The original LDX #0
and STX $01B0 also preserve carry. At `$8861`, JSR $8788 saves and
restores the flags with PHP/PLP. LDA, BIT and the busy loop preserve
carry through RTS at `$886B`. Back at `$8E91`, BCC falls through to
`$8E96` and overwrites the successful result with X=7.

The only JSR to `$AA7C` is at `$8E8E`. With verification disabled,
`$AA84` returns with carry clear. Otherwise `$AA81` jumps to `$8EC6`.
A byte mismatch or short transfer goes through `$8F05` and sets X=7
at `$8F0D`. Formerly BIT skipped LDX #0 on this path and the carry
could depend on the ordering of the mismatched bytes.

The fix changes three bytes at `$8F0F–$8F11` from `2C A2 00` to
`EA E0 01`. The error path falls through NOP. Both paths execute
CPX #1, giving C=0 for X=0 and C=1 for X=7. The caller still reads
the WD status via `$883C` after a match. The shared wait routine, the
verify bypass, the sector loop and the host's retry policy are unchanged.

The 1571CR 318047-01 uses different hardware and code. Its write routine
calls `$ACC7` at `$8F3D`. The compare at `$ACE5` and CRC test at `$AD1A`
use a retry counter at `$AD23`. Success loads X=0 at `$AD28` and the
caller uses X directly at `$8F43`. The three-byte patch is restricted
to ROM1571. JiffyDOS was outside the MFM test.

## Firmware identification

SHA-256 of the standalone 32 KiB ROMs used for comparison:

| Image | SHA-256 |
|---|---|
| Commodore DOS 310654-05 | `1fd73459b54a72a737609a879c283645acc37835de2c121633153db9fac81d45` |
| TrackCache at `3fe28d9` | `493baae4978502aef04ecfd44af41423266ec5cd948749ea146bb7e6b411a2fc` |
| TrackCache with the MFM fix | `ee74c46c9d8e309d7ddd8e1c0f6f998fa9f8778a20756153bb902476d9fdfa96` |

## Regression test

Build from the project root and run with Python 3 and py65 installed.

```sh
java -jar tools/KickAss.jar rampatch.asm -define ROM1571
python3 tests/mfm-verify.py
```

The test executes the ROM from `$8E45` through the status write to
`$400C` at `$AB12`. It supplies scripted controller inputs for 512 and
1024 bytes. Passing the original `rom/1571-rom.310654-05.bin` as an
argument reproduces C=1 and $A7 on the first successful comparison.
This test does not model WD timing.

## VICE observations (2026-12-18)

The C128 CP/M checkout at `b28720d` provides the private VICE 3.10
fixtures described in `docs/vice-1571-mfm.md` and `docs/zpm3-mfm-guard.md`.
Use true drive 8 (1571CR) for the GCR boot disk and 9 (1571) for the
disposable MFM container. Keep the BIOS guard enabled. It can recover
from a false 7, so inspect the first `$AB12` after each `$8EA0` on
drive 9. Also trace `$8F10`, `$8E91` and `$8E96`.

The private WD model finishes the pending low CRC byte when verify command
`$88` arrives during WRITE SECTOR at step 11, count 2. An older model
left `$3E2E` on disk instead of `$3EE3` in the KayPro test, producing a
real CRC error. The carry bug persists with a valid CRC and also
reproduces in py65.

From the prepared CP/M checkout, select the geometry-specific x128.
Set `RAMEXP` to the parent of the drive checkout and `TEST_ROM` to the
original C128 U35 ROM. The example uses KayPro IV. Repeat with
`MFM_FORMAT=ibm` and `build/mfm/x128`, or `MFM_FORMAT=maxi` and
`build/mfm/maxi/x128`. Use `DRIVE_ROM=stock` for the factory ROM.
Each run needs a fresh output directory.

```sh
export X128="$PWD/tests/drive_rom.py" DRIVE_MODEL=1571
export VICE_DATA="$RAMEXP/1581-RAMBOard-FirstBank/vice/vice/data"
export DRIVE_ROM=track MFM_FORMAT=kaypro VICE_X128="$PWD/build/mfm/kaypro/x128"
out=$(mktemp -d)
for op in control swap flush; do
    python3 -B tests/zpm3_mfm.py expanded-mfm 8 "$op" "$out/$op"
done
python3 -B tests/zpm3_mfm.py expanded-mfm 8 verify "$out/control/verify"
```

Both stock and the previous TrackCache binary sent $A7 on KayPro IV
for both directory and data writes. Both writes reached $8F10 with X=0.
Insert drive 9 execution traces before the final timed phase. For the
KayPro data sector the old and new paths diverge at the return to
`$8E91`.

| Address | Previous TrackCache | Fixed TrackCache |
|---|---|---|
| `$8F10` | X=0, C=1, LDX #0 | X=0, C=1, CPX #1 |
| `$8E91` | C=1, fall through | C=0, branch to `$8E9A` |
| `$8EA0` | X=7 from `$8E96` | X=1 from `$883C` |
| Serial status | `$A7` | `$A1` |

The new build produced the following results with the original U35.

| Format | Sector | Write head | Directory / data status | Cold 8 KiB read |
|---|---:|---:|---|---|
| IBM-8 DS | 512 B | 0 | A1 / A1 | matched |
| KayPro IV | 512 B | 1 | A1 / A1 | matched |
| Maxi 1571 | 1024 B | 0 | B1 / B1 | matched |

The control changed the first payload byte by XOR $5A. The complete
image matched the expected one-byte change. Across all three formats,
exchange with identical directories returned fresh data. The guarded
dirty FLUSH refused the replacement disk with zero WD write commands.
These exchange checks include the CP/M guard and depend on it.

The following fault injection and GCR checks used a development build
with the same MFM change and an experimental GCR decoder. The decoder
is outside this fix.

On KayPro IV, altering the drive buffer from $5B to $FF at the second
`$8E8E` gave $A7. A read-only attachment gave $A7. Flipping one bit in
the low CRC byte in a separate test build of the WD model gave $A9.
The mismatch and CRC runs checked raw status only and reached the
guest cycle limit afterwards. Removing media at `$8E45` reached the
115-million-cycle limit without a status byte on both stock and patched
ROMs. Only the scripted 6502 test confirmed the no-disk error exit.
The VICE fixture approximates WD timing. No physical hardware was tested.

GCR checks passed on 1571 and 1571CR with the CP/M stream build
(12 KiB, cold, warm, exchange and reset) and in C64 mode (4 KiB
LOAD, repeat and exchange after allowing time for the door change).
An immediate LOAD during the simulated door transition failed on
both stock and patched standalone 1571.

The CP/M GCR stream test was also repeated on the release builds of
1571 and 1571CR. Both returned all 96 records on each of four reads.
