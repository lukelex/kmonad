# Composing keyboard features in KMonad

Status: proposal. Keep existing `.kbd` files and `Button` combinators working.
Introduce two decisions in the existing loop: **which presses belong together?**
and **what should this resolved action send?** Give the loop sole ownership of
the state shared by these decisions. Start with the second decision; it delivers
useful features before changing input timing.

## Where the changes fit

`App.Main.initAppEnv` connects `Dispatch → Hooks → Sluice → loop`.
`pressMapped` runs a `BEnv` and installs a release hook capturing that binding.
`App.Types` implements `MonadKIO`: `hold False` sends buffered keys back through
`Dispatch`, `inject` uses the same queue, and `emit` writes to `outVar`.
Although `outHooks` is constructed, the emitter takes directly from `outVar`.
Putting stateful features there would split decisions between two threads.

Target flow (vertical order is significant):

```
device → stamp once → recognize physical input
                          ↓ accepted keys or combo activations
                     Dispatch replay → input hooks → Sluice
                          ↓                             │
                     keymap / Button           unblock → Dispatch
                          ↓ logical actions
                     resolve output → ordered effects → device writer
```

Only fresh input enters recognition. Existing input hooks still see replay,
including the current rule that every hook in the snapshot runs after a catch.
Explicit `inject` starts at Dispatch. A resolved action, repeat, or recorded
macro never re-enters physical recognition. Keep the writer responsible for
device IO, ordering and `keyOutDelay`. Audit `OutputHook` callers and test
current behavior before retiring the unused pull path; don't activate dormant
callbacks as a side effect of this change.

## State and interfaces

* **`Args.Joiner`** compiles validated declarations alongside the current
  layer map into an immutable plan. Resolve names, reject duplicate rules of
  equal priority, cycles in derived layers, invalid timing and unsupported
  device operations. Build combo indexes by source key, a leader trie,
  modifier masks by target key and a bounded dictionary index. Allocate only
  enabled features. Keep parsing and rule searches out of ordinary key lookup.
* **`Model.Recognition`** takes a timestamped transition or deadline and
  returns ordered accepted transitions and the next deadline. Represent
  accepted activations as physical keys or named virtual buttons. Carry a
  press ID, monotonic capture time and origin alongside `KeyEvent`; keep the
  platform wire type unchanged. Preserve IDs and timestamps across buffering.
* **`Model.Keymap`** owns base, explicit and derived layers. Recompute derived
  layers in dependency order only on layer changes. Preserve explicit stack
  order; place active derived layers above their prerequisites with a declared
  tie order. A lock adds an independent reason to keep a layer active.
  Publish the resulting stack once. Keep the existing lazy binding cache.
* **`Model.Output`** resolves logical presses and their paired releases.
  It owns active output claims, modifier state, one-shots, word state, repeat
  history and optional recording. It returns ordered effects. Keep the
  transition pure so tests can run it with no device or sleeps.
* **`App.Main` / `App.Types`** interpret effects and drive deadlines.
  Keep `MonadK` as the button interface. Add a small logical action vocabulary
  (stroke, modifier claim, feature command, pointer intent) and an interpreter
  entry point. Keep `emit` for exact low-level sequences, including explicit
  press-only/release-only operations. Route those through output accounting
  without guessing semantic strokes from adjacent events.

Illustrative internal interfaces, with state private to each module:

```haskell
recognize :: Plan -> Input -> Recognition -> (Recognition, Batch Accepted, Maybe Deadline)
resolve   :: Plan -> Intent -> Output -> (Output, Batch Effect)
```

Use strict state and an empty/single/many batch representation if allocation
profiles justify it. The loop executes effects in order before taking the next
decision. No feature reads another feature's mutable references. Expose focused
read-only facts (active layers, recent physical presses, effective modifiers)
at the point a decision needs them. Keep IO out of rule evaluation.

## Interaction rules to settle before implementation

### Input, chords and time

1. Match combos on `defsrc` positions, optionally scoped to the committed
   layer at the first press. Start with unordered, overlapping held keys
   within a fixed window. Wait for a possible longer match; choose the longest
   complete match, then declared priority. On an unrelated press, member
   release or expiry, settle before processing the interrupt. Flush a failed
   prefix in capture order. Never let a later key overtake a pending prefix.
2. A winning combo owns its members until each is up. Press its virtual button
   once and release it on the first member up. Suppress remaining member
   releases. Give virtual buttons distinct binding identities; generalize
   `myBinding`/release matching and `BEnv` indexing before allowing arbitrary
   combo actions. Never borrow a real or reserved keycode. Interrupt-sensitive
   buttons see one activation, even if it came from three keys.
3. Leader mode captures subsequent fresh presses before combo matching.
   Consume only releases belonging to captured presses. On failure or timeout,
   replay the unmatched prefix once as ordinary accepted keys. Releases of
   previously active bindings must still reach their owners. A leader action
   becomes effective when its button executes; buffered input already accepted
   upstream stays accepted.
4. Move tap decisions into a shared policy used by `Model.Button`. Snapshot
   tapping term and hand assignment at press. Flow Tap uses recent typing
   before this press; Quick Tap uses the last tap of this binding; Chordal Hold
   considers the interrupting position; Retro Tapping considers an
   uninterrupted release. Specify precedence per configured policy and
   preserve existing defaults. Auto Shift, Space Cadet and Grave Escape can
   lower to timed buttons or overrides. Runtime term edits affect future presses.
5. Use one monotonic timeline for interacting recognizers and tap policies.
   A pending prefix can conceal an interrupt from a tap-hold. **Do not fire
   that tap deadline past the oldest undecided input.** On settlement, merge
   accepted events with deferred deadlines by original time, deadlines first
   on ties, then drain through now. Timestamp a winning combo at completion.
   A failed prefix never starts a fresh full tapping term. Keep independent
   writer and pointer pacing outside this rule. Integrate with `EventSrc`
   wakeups; replace competing hook timers for migrated policies, with a
   cancellable earliest wakeup and generation checks. Keep zero-delay work
   deferred until the current action finishes. Legacy `pause` blocks the
   loop; migrate timed macros to scheduled continuations before promising
   responsive input during playback.

### Output, history and playback

1. Resolve a press using the current binding. Combine explicit and one-shot
   modifiers, apply at most one override, then apply Caps Word to eligible
   results. Consume one-shots only on a committed eligible action. Store the
   resolved release with the press ID, even across layer or config changes.
   Nested actions need their own claim IDs under that press.
2. Track modifier owners separately from what the device currently sees.
   For Shift+Backspace → Delete, temporarily mask Shift for Delete, then
   restore only still-owned modifiers. Reconcile masks when another key is
   pressed. A physical Shift release during Delete must never resurrect Shift.
   Preserve explicit raw event behavior and test overlapping same-key holds
   before changing any legacy emission semantics.
3. Remember the last eligible resolved stroke and effective modifiers.
   Repeat reuses that snapshot; alternate repeat maps it once. Neither replaces
   the source history nor consumes another one-shot. A repeated `A` from Caps
   Word stays uppercase after word mode ends. Exclude commands, modifier-only
   actions and internal corrective output.
4. Record bounded, balanced resolved keyboard actions with relative times.
   Playback acquires fresh claims and skips recognition, transforms, recording
   and command execution. Stop, overflow or cancellation releases owned keys.
   Keep recordings in memory by default. Autocorrect tracks a bounded suffix
   of eligible typed characters under an explicit layout, resetting on
   navigation, shortcuts, unknown raw sequences or playback. Generated edits
   bypass correction and repeat history. Host cursor and text state are
   generally unknowable; make correction opt-in.

### Runtime and device support

Compile edits off the input path. Initially swap validated plans only when
idle (no held keys, pending decisions, playback or active hooks), invalidate
the binding cache and reset transient history. Reject invalid edits while
keeping the previous plan. Persist only opted-in settings such as the base
layer, by stable name and atomic replacement. Keep `allow-cmd` enforcement.
For extensibility, expose typed decision functions and post-commit observations
in Haskell first. Arbitrary user scripts on the input thread would make
latency and ordering unpredictable.

Mouse keys need relative movement, wheel and button effects plus per-platform
sink capabilities. Schedule acceleration only while held; coalesce overdue
motion, never key transitions. Encoders can use source adapters where exposed.
RGB, displays, audio, haptics and battery integration require device-specific
adapters; matrix scanning, debounce and split transport belong in firmware.
The host architecture cannot supply hardware access on its own.

## Delivery and acceptance

Land each step independently, with new behavior opt-in.

1. **Characterize.** Extend `PipelineSpec`, `ButtonSpec`, `LayerSpec` and
   `TimeSpec` with timestamped traces covering hook renewal, replay, nested
   holds, fallthrough, raw output and layer changes while held. Capture current
   `bench/Typing.hs` and `bench/Events.hs` results. Add a device-free trace
   runner with a controllable clock; compare emitted events against the
   current interpreter for old configurations.
2. **Output first.** Add logical strokes for simple and modified buttons,
   accounting for legacy emissions. Ship Repeat as the first vertical slice
   from parser through writer. Then add overrides, one-shots and Caps Word.
   Test both modifier release orders and repeat after a layer switch.
3. **Layers.** Add derived layers and locks. Test that removing one activating
   reason leaves the others intact. Add runtime term and base-layer settings.
4. **Timing and identity.** Carry metadata through `Dispatch`, `Hooks` and
   `Sluice`. Introduce virtual bindings, deterministic deadlines and shared
   tap policies. Verify old traces before enabling combos and leader mode.
   Critical trace: tap-hold at 0 ms, possible combo member at 90, hold
   deadline at 100, combo fails at 120. The policy must see the interrupt
   at 90. Also test success, exact ties, nested replay and swallowed releases.
5. **Scheduled effects.** Add cancellable macros and pointer movement, then
   recording, correction, live plan swaps and optional persistence. Test
   cancellation with physical modifiers held and a slow writer.

For every step, generate balanced press/release traces and assert deterministic
output, no duplicate recognition, no stranded claims after drain, and no
effects from cancelled timers. Bound pending prefixes, history, playback and
queued effects. On recognition overflow flush as ordinary input; apply
backpressure to the writer. On shutdown release owned outputs where possible.

Measure cold and warm lookup separately. Compare disabled features, enabled
but unrelated keys, dense overlapping combos, repeated timeout cancellation
and playback under load. Report allocations/event, throughput and p50/p99
capture-to-writer latency, separating intentional decision time and configured
output delay. Proposed initial gate: no extra timer, thread or STM handoff
per ordinary key; investigate regressions above 5% in warm throughput or
allocation, and any repeatable p99 increase beyond baseline noise. For the
typing benchmark use the paired comparison below to distinguish a repeatable
change from an unusually slow run.

### Running the long-use baseline (Linux)

```
cabal bench typing --benchmark-options='long 1000000 +RTS -N2 -T -s'
```

Use a positive multiple of 100 rounds (10,000 for a smoke run). Each half
keeps one `runApp` alive for the session. Both replay the same ten keystrokes
per round through virtual Linux input and verify every expected output. The
simple map exercises remapping, overlapping presses and fallthrough. The
complex map adds layer changes, modifiers, macros and injected input, plus
buffered taps and actual hold deadlines every 100 rounds. Its 500 additional
layers measure configuration size; only base and nav are exercised.

Compare the five windows within each half. B → Y samples ordinary press
latency once per round; timed holds affect throughput, not that latency
distribution. Window rates exclude checkpoint reporting and forced GC.
Allocation and GC counters include the harness and are approximate between
collections. Compare post-GC live bytes for retention; RSS and peak RSS also
reflect runtime reuse across halves. For isolated processes run `simple
1000000 0 quiet` and `soak 1000000 500 quiet` separately with the same RTS
flags. This is accelerated sustained load, not a wall-clock endurance test.

### Combo regression benchmark

```
cabal bench typing --benchmark-options='combos 100000 +RTS -N2 -T'
```

The first two runs use identical input and mappings, first without combos
and then with unrelated rules enabled. Compare B → Y latency and throughput.
The third run repeatedly resolves a three-key match among overlapping rules,
a shorter match on release, a failed prefix and a separate two-key match.
It measures from the final L press to the resulting Tab press. The 500 ms
window avoids accidental expiry under scheduler load; every decision in this
trace settles through input. Idle expiry is covered separately in `ComboSpec`.
Use `overlap 100000 0 quiet` to run the third case alone.

### Repeat regression benchmark

```
cabal bench typing --benchmark-options='repeat 100000 0 quiet +RTS -N1 -T'
```

Each round sends Ctrl+Z, its alternate Ctrl+Y, and Repeat to check that the
source shortcut remains Ctrl+Z. It then checks a custom Left/Up pair and
repeats Left. The latency probe measures the alternate binding press through
the resulting Y press, including the generated Ctrl press. The sink verifies
all 18 key transitions per round plus the final two marker events.

### Caps Word regression benchmark

```
cabal bench typing --benchmark-options='caps-word 100000 0 quiet +RTS -N1 -T'
```

Each round toggles Caps Word, rolls between two letters, holds minus while
pressing a digit, and ends with a space and an unshifted letter. The sink
checks all 16 transitions, including when Shift is released. Latency runs
from the B press to its shifted Y output.

### Key override regression benchmark

```
cabal bench typing --benchmark-options='override 100000 0 quiet +RTS -N1 -T'
```

Each round replaces Shift+X with Ctrl+Y and releases Shift first. It then
holds Shift+Backspace for Delete and presses Q while Delete is still down.
The sink verifies suppression, restoration and both release orders across
16 transitions per round. Latency runs from the B press mapped to X through
the replacement Y press.

### Chordal Hold regression benchmark

```
cabal bench typing --benchmark-options='chordal 100000 0 quiet +RTS -N1 -T'
```

Each round rolls two keys on the left hand and two on the right, then
uses each dual-role key as a modifier for the other hand. The probe times
the B press through the Y output, including the preceding A key's tap
decision. The sink checks all 16 transitions, including release order.

### Flow Tap regression benchmark

```
cabal bench typing --benchmark-options='flow 100000 0 quiet +RTS -N1 -T'
```

The probe times B through its immediate Y press after typing X. Escape
breaks the run, so the next dual-role key must hold Ctrl for J. Each
round verifies 12 transitions, including Y's release before J goes down.

### Auto Shift regression benchmark

```
cabal bench typing --benchmark-options='auto-shift 100000 0 quiet +RTS -N1 -T'
```

Each round checks a quick tap, a roll and a Ctrl shortcut. Every 100
rounds the source holds I until the sink observes the shifted 1 press.
The 1 ms timeout exercises idle expiry without a fixed sleep. The probe
times B through Y, including the wait for B's release.

### Quick Tap regression benchmark

```
cabal bench typing --benchmark-options='quick-tap 100000 0 quiet +RTS -N1 -T'
```

Each round taps Backspace, holds the repeated Backspace across B (mapped
to Y), then uses the same binding as Ctrl for J. The sink checks all ten
transitions. The probe times B through Y while the repeat is active.

### Retro Tapping regression benchmark

```
cabal bench typing --benchmark-options='retro-tap 100000 0 quiet +RTS -N1 -T'
```

Each round taps X and chords Ctrl+Y. The probe times the interrupting
B press through Y. Every 100 rounds the source waits for right Ctrl to
go down before releasing I. The sink checks that Ctrl goes up before
the late D tap and that ordinary chords never add a late tap.

### Leader Key regression benchmark

```
cabal bench typing --benchmark-options='leader 100000 0 quiet +RTS -N1 -T'
```

Each round completes J, B while J is still down, then mismatches J, K.
Replay must produce the mapped X and K without triggering the J+K combo.
The same chord outside Leader must produce Tab. The sink checks all eight
transitions and the probe times the completing B press through Y.

### Tri-layer regression benchmark

```
cabal bench typing --benchmark-options='tri-layer 100000 0 quiet +RTS -N1 -T'
```

Hold two overlays and measure B through Y on the derived layer. Release
the first overlay while Home is down, then verify its release, the second
overlay's mapping and the base mapping. Each round checks eight outputs.

### Layer Lock regression benchmark

```
cabal bench typing --benchmark-options='layer-lock 100000 0 quiet +RTS -N1 -T'
```

Each round locks a held overlay, releases the hold, and measures B through
Y. It then clears the lock by name and checks the opposite release order:
unlocking during a hold must leave the overlay active until release. The
sink checks all eight outputs, including both returns to the base layer.

### One-shot regression benchmark

```
cabal bench typing --benchmark-options='one-shot 100000 0 quiet +RTS -N1 -T'
```

Each round stacks Shift and a navigation layer, locks Shift with a double
tap, cancels it and holds the navigation layer across two keys. The sink
checks all 16 transitions, including the plain strokes after consumption
and release. The probe times B through shifted Y on the navigation layer.

### Dynamic macro regression benchmark

```
cabal bench typing --benchmark-options='dynamic-macro 100000 0 quiet +RTS -N1 -T'
```

Each round replaces slot 1 with Shift+J followed by K, plays it immediately
and probes B → Y after playback. The sink checks all 14 transitions per round.

### Mouse keys regression benchmark

```
cabal bench typing --benchmark-options='mouse 100000 0 quiet +RTS -N1 -T'
```

Each round drags right one step, releases, scrolls down and measures B → Y.
The virtual sink checks four pointer events and two keyboard events. The
workload exercises rapid timer setup and release; held movement and wheel
cadence are checked separately in `PointerSpec`.

### Autocorrect regression benchmark

```
cabal bench typing --benchmark-options='autocorrect 100000 0 quiet +RTS -N1 -T'
```

Compile 10,000 entries before timing. Each round corrects `teh` at Space
and checks a miss on the following word. The sink verifies 20 transitions,
including the minimal edit, and measures B → Y after the correction.

### Comparing revisions on Linux

Build both revisions with the same `bench/Profile.hs`. GHC updates
`allocated_bytes` at collection, so sample allocation after the forced
collection at each window boundary. Timing and GC percentage stop before
that collection. Older pre-collection samples can omit up to a nursery of
allocations and are unsuitable for comparison with current results.

Build `bench:typing` at both revisions with the same GHC, dependencies and
optimization flags. Save each executable separately (`cabal list-bin
bench:typing` prints its path). Both need the five-window benchmark format.
Stop builds and other heavy work before measuring. Pick two available CPUs
on different physical cores (`lscpu -e=CPU,CORE`).

```sh
taskset -c 4,5 python3 bench/compare.py /path/to/base /path/to/candidate --samples runs.jsonl
```

First compare the baseline to itself to check the host. The script runs
each workload in nine pairs of fresh processes, alternating which executable
goes first. Each process uses `+RTS -N1 -T`, discards its first window and
reports the median of the other four. The script compares these per-process
values within each pair. This avoids treating windows in one session as
independent trials. Each process must also verify the full output stream.
Keep the JSON lines for inspecting individual pairs.

| Metric | Change considered harmful |
| --- | --- |
| Rounds per second | decrease over 5% |
| Allocated bytes per round | increase over 2% |
| p99 latency | increase over 15%, with a 2 µs minimum based on median baseline latency |

Exit 1 means all nine pairs exceeded a limit for the same metric and workload.
Exit 2 means a median exceeded its limit with inconsistent pairs, or the
median absolute deviation (MAD) of the paired changes exceeded that limit.
Repeat on a quieter host with `--rounds 50000`. Exit 0 means all medians
and spreads passed. A failed benchmark or missing measurements invalidate
the comparison.
The thresholds are engineering tolerances. Requiring nine consistent pairs
reduces false alarms: under independent, equally likely directions, the
chance of nine slowdowns for one metric is 1/512. Sustained host contention
or thermal drift can violate that assumption. Treat post-GC live heap and
RSS as diagnostics; compare their trends separately in long runs.

#### Calibration

On this Linux host (GHC 9.6.7, CPUs 4 and 5), comparing the same executable
against itself at 10,000 rounds per process gave these paired deviations.
Each column is the median absolute deviation in percentage points.

| Workload | Throughput, N2 | Throughput, N1 | p99, N2 | p99, N1 |
| --- | ---: | ---: | ---: | ---: |
| Simple | 3.0 | 1.7 | 3.7 | 9.4 |
| Unrelated combos | 4.2 | 2.5 | 9.7 | 5.7 |
| Overlapping combos | 4.2 | 2.1 | 6.1 | 9.5 |
| Complex soak | 35.7 | 1.4 | 39.8 | 12.3 |

Allocation MAD stayed at or below 1 percentage point. The two-capability
soak even showed an apparent 16% throughput improvement with identical code.
Use one capability for the default comparison; all four workloads passed
the same-binary check there. Also run `--capabilities 2` to exercise parallel
execution and report it separately. These runs happened at different times;
they do not isolate scheduler effects from changing host load. Recalibrate on
the target runner before making this a required CI check.
