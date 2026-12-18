# GCR interleave in 1541 mode

18 December 2026, VICE 3.10, PAL. The experimental LFT decoder is on
[feature-fast1541gcr](https://github.com/ytmytm/1571-TrackCacheROM/tree/feature-fast1541gcr).
The measurements used a local rebase onto `rel_20261218`. The published
branch predates the header fix in #2.

**Decision for [#3](https://github.com/ytmytm/1571-TrackCacheROM/issues/3).**
Keep the original decoder in `main`. Separate 4 and 24 KiB KERNAL LOAD
tests showed only a 1–1.5% saving in 1541 mode. Native 1571 mode already
decodes on the fly. The small gain does not justify maintaining the LFT
routine and tables or changing the default interleave.

**Keep the existing layout for TrackCache.** If choosing a step for a new
disk used only with FastGCR, 1 and 2 were effectively tied. For a disk also
used on an uncached JiffyDOS 1571CR, try **4**. That was the fastest step
on that drive and cost just 0.05% on the cached Commodore DOS + LFT build
across both starting sectors. Other speed zones and loaders may differ.

## What changed when the file moved?

Each row compares steps 1 through 20. The score is the sum of the first
LOAD and two immediate repeats. Spread is (slowest / fastest - 1) x 100.
The [raw CPU cycle counts](interleave.csv) include all three timings.

| CSV variant | Drive and firmware | First sector | Best step | Best sum, cycles | Spread |
|---|---|---:|---:|---:|---:|
| stock | 1571 Commodore DOS | 0 | 20 | 42,200,324 | 5.81% |
| direct | 1571 LFT only | 0 | 19 | 41,607,840 | 6.32% |
| main | 1571 TrackCache | 0 | 18 | 42,357,013 | 1.06% |
| fast | 1571 TrackCache + LFT | 0 | 1 | 41,879,994 | 1.37% |
| fast | 1571 TrackCache + LFT | 5 | 2 | 41,544,799 | 0.87% |
| jdstock | 1571CR JiffyDOS | 0 | 4 | 6,219,495 | 161.58% |
| jddirect | 1571CR JiffyDOS + LFT only | 0 | 4 | 6,219,607 | 161.57% |
| jdmain | 1571CR JiffyDOS TrackCache | 0 | 14 | 7,800,014 | 0.005% |
| jdfast | 1571CR JiffyDOS TrackCache + LFT | 0 | 14 | 7,547,637 | 0.004% |
| jdfast | 1571CR JiffyDOS TrackCache + LFT | 5 | 12 | 7,800,014 | 0.005% |

On the 1571 with TrackCache + LFT, step 2 took 83,441,465 cycles across
six LOADs. Step 1 took 6,015 cycles more, about 1 ms per LOAD. Even on
the same disk starting at 17/0, the first LOAD favoured 17 and the two
repeats together favoured 7. There is little reason to tune for one run.

The monitor showed one 1541-mode track fill for track 17 per LOAD at
every step with TrackCache. The drive can then satisfy the remaining
requests from RAM. With JiffyDOS, moving the first sector from 0 to 5
changed the three-LOAD time by about 3.3% on the LFT build, much more
than changing the step at either fixed starting sector.

Without TrackCache the result was quite different. On JiffyDOS, step 4
even beat both cached builds for this file. The uncached JiffyDOS trace
showed 21 returns through the native path at $970A per LOAD. The LFT
hook at $F7E6 accelerates the 1541 decoder. With TrackCache + LFT the
same JiffyDOS test showed one native return per LOAD and used the 1541
decoder for the cached track. A separate trace at step 4 confirmed
execution of the LFT routine on both drives.

## How to repeat the measurement

* Use x128 in C64 mode (`-default -model c128 -go64 -console -warp -pal`)
  with true drive 8, RAM at $6000, model 1571 or 1573 (1571CR).
  Use the C64 JiffyDOS KERNAL for the JiffyDOS rows only. Compare builds
  within each drive and host pair. These are emulator results.
* Build TrackCache from `rel_20261218` and the experimental branch rebased
  onto that release. For the two uncached LFT controls, start with the
  original drive ROM and copy only the jump at $F7E6–$F7E8, its target
  through $BCFF including both tables, and the two checksum bypass NOPs
  at $EAE5–$EAE6 from the matching experimental build. These were temporary
  test images.
* Create a D71 with `c1541 -format bench,71 d71 base.d71 -write prg payload`.
  The PRG contains the load address $4000 followed by 5,586 bytes from
  Python's `random.Random(71).randbytes(5586)`. It fills all 21 sectors of
  track 17 and ends with a full block at 16/1.
* Set the directory entry to 17/0 or 17/5. For each next block on track 17,
  add the step modulo 21, advancing by one modulo 21 while occupied.
  Rewrite the links and redistribute the 254-byte chunks in file order.
  Keep 16/1 and the BAM unchanged. Step 20 therefore walks backwards by one.
* Start a fresh emulator for each layout and ROM. At $E5CD install a
  LOAD stub at $C000, with a successful return breakpoint at $C003.
  Call SETLFS (8,8,0), SETNAM ("PAYLOAD") and LOAD (0,$4000).
  Before each call fill $4000–$55D1 with $AA and reset the monitor stopwatch.
  Record host cycles on return and compare every byte with the payload.
  Repeat twice without a reset. All 600 comparisons passed.
* Trace drive 8 at $F4ED and $970A for the two return paths. At ReadTrack
  ($B796 on Commodore DOS or $B79E on JiffyDOS), A holds the track number.
  Count A=$11 for track 17. Recheck addresses against assembler symbols
  when changing the build.
