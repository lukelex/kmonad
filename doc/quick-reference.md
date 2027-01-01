<!-- markdown-toc start - Don't edit this section. Run M-x markdown-toc-refresh-toc -->
**Table of Contents**

- [Introduction](#introduction)
- [Defcfg](#defcfg)
    - [Input and Output](#input-and-output)
    - [Other Configuration Options](#other-configuration-options)
    - [Full Example](#full-example)
- [Combos](#combos)
- [Chordal Hold](#chordal-hold)
- [Flow Tap](#flow-tap)
- [Auto Shift](#auto-shift)
- [Quick Tap](#quick-tap)
- [Retro Tapping](#retro-tapping)
- [Leader Key](#leader-key)
- [One-shots](#one-shots)
- [Dynamic macros](#dynamic-macros)
- [Mouse keys](#mouse-keys)
- [Autocorrect](#autocorrect)
- [Key Overrides](#key-overrides)
- [Buttons](#buttons)
    - [Modded Buttons](#modded-buttons)
    - [General Purpose Buttons](#general-purpose-buttons)
    - [Tap buttons](#tap-buttons)
- [Layers](#layers)
    - [Tri-layer](#tri-layer)
    - [Layer Lock](#layer-lock)
    - [Operating on Layers](#operating-on-layers)

<!-- markdown-toc end -->

# Introduction
New to KMonad? [Start with one key](https://github.com/lukelex/kmonad/wiki/Setup).
Use this page to check syntax for this checkout or browse the
[annotated layout](../keymap/tutorial.kbd). For the release, use the
[0.9.0 reference](https://github.com/lukelex/kmonad/blob/0.9.0/doc/quick-reference.md).

# Defcfg

The `defcfg` block is where you can define all of your configuration
rules like setting up in- and output devices or certain global
configuration options.

A block can take the following arguments:

## Input and Output

+ `input`: define the input keyboard which the program will capture.

+ `output`: define the output keyboard which KMonad will create, with
  additional options to execute upon starting KMonad.

Here is how you would define the basic input and output settings on all
supported systems:

  - GNU/Linux:

    ```clojure
    input  (device-file "/dev/input/by-id/usb-04d9_daskeyboard-event-kbd" :ignore-missing true)
    output (uinput-sink "My KMonad output")
    ```

  - Windows:

    ```clojure
    input  (low-level-hook)
    output (send-event-sink)
    ```

  - MacOS:

    ```clojure
    input  (iokit-registry-id 123456)
    output (kext)
    ```

    `iokit-registry-id` seizes exactly one currently connected keyboard. Use
    `list-keyboards` to obtain its ID. Registry IDs are intentionally not a
    durable configuration identifier: a device reconnect can receive a new ID,
    so a supervising manager must rediscover it before restarting KMonad.
    `iokit-name` remains available for legacy configurations, but it can match
    more than one keyboard and is unsuitable for independent per-keyboard
    mappings.

    (Unreleased) For a keyboard with a verified unique serial, `input (iokit-serial 123
    456 "001A")` matches decimal vendor and product IDs (0–65535) and a
    nonempty case-sensitive UTF-8 serial. Preserve leading zeros. Escape
    quotes as `\"` and backslashes as `\\`. Run `make -C c_src/mac` and
    `c_src/mac/list-keyboards` to obtain the fields. `-1` means an unknown
    numeric property and `null` means an unavailable string. One row is one
    HID keyboard service, not necessarily one physical enclosure.

    Exact selectors require one matching service before exclusive open.
    Missing, ambiguous, busy and permission failures are startup errors.
    A disconnect or a second matching service stops the process. Restart a
    serial mapping only if the serial is known to be unique and stable across
    reconnect, port change and reboot. A duplicate serial with only one unit
    present cannot be detected. For those devices, explicitly re-identify
    the current service before using its nonzero decimal registry ID. Never
    restore a saved registry ID after reboot or substitute a product name.

    `make -C c_src/mac test` runs the matcher, missing-device acquisition
    and inventory checks on macOS without opening an actual keyboard.

    **Hardware check (not yet verified):** enumerate two identical keyboards,
    unplug each in turn to identify its rows, then enumerate again. Make
    `left.kbd` and `right.kbd` with separate selectors, `output (kext)`,
    `(defsrc a lsft)` and respectively `(deflayer base b lsft)` and
    `(deflayer base c lsft)`. Run `kmonad --dry-run left.kbd` and repeat for
    the right file without hardware. With the extension and required permissions,
    run `kmonad left.kbd` and `kmonad right.kbd` in separate terminals. Check
    simultaneous presses, a second open of the same target, then unplug one
    with Shift down. Expect no stuck Shift, no reassignment and uninterrupted
    output from the other. Repeat after reconnect, port change and reboot;
    record service IDs, serial stability, macOS and extension versions.

## Other Configuration Options

The following are all global config options that one can set in the
`defcfg` block.

+ `fallthrough` (boolean, defaults to `false`): re-emit keys that are
  not defined in the corresponding `defsrc` block.

  This allows one to only specify certain parts of a layout, with all
  other keys having their "default" meaning.

+ `allow-cmd` (boolean, defaults to `false`): allow arbitrary shell
  commands to be run as keys.

  Review shared files first. `--allow-cmd` can enable `cmd-button` from the
  command line. On Linux, a second string in `uinput-sink` runs as a startup
  command even with `allow-cmd false`.

+ `cmp-seq` (key, defaults to `RightAlt`): compose key for Unicode input
  (X11 specific).

+ `cmp-seq-delay` (natural number, defaults to `0`): delay between each pressed key in a
  compose-key sequence.

+ `key-seq-delay` (natural number, defaults to `1`): delay after each outputted key event.
  Since it's more general than `cmp-seq-delay`, it implies a minimum `cmp-seq-delay`.
  Be careful with this option: larger values are easily noticeable in `tap-macro`s.

+ `implicit-around` (around variant, defaults to `around`):
  Specifies the variant of `around` to use in implicit around constructs
  like `A` or `S-a`.
  You can also specify `disabled`, which causes implicit arounds to
  result in errors.

## Full Example

Below is an example of a full `defcfg` block for a GNU/Linux system.

```clojure
(defcfg
  input  (device-file "/dev/input/by-id/usb-04d9_daskeyboard-event-kbd")
  output (uinput-sink "My KMonad output")
  cmp-seq ralt
  cmp-seq-delay 5
  fallthrough true
  allow-cmd false
)
```

# Combos

Each combo action accepts optional settings in this order (since 0.7.0):

```clojure
(defcombo 40
  (j k) esc :ordered true :term 55 :must-tap 180
  (d f) tab :must-hold 150)
```

`:ordered` requires declaration order. `:term` replaces the block's press
window for this rule. Choose at most one release condition: release a member
before `:must-tap` milliseconds or keep the chord down for `:must-hold`
milliseconds after the last press. An interrupted or failed condition replays
the original keys. Shared prefixes may wait for the longest candidate window.

Use `defcombo` to give two or more physical keys a shared action. For example,
add these blocks to a configuration with `j k l f d` in `defsrc` and a `nav`
layer:

```lisp
(defcombo 40
  (j k)   esc
  (j k l) (tap-macro h i)
  (f d)   (layer-toggle nav))

(defcombo 40 :layer nav
  (j l) home)
```

Press J and K in either order within 40 ms of the first press. Because J+K+L
is also defined, KMonad waits for L until the window ends, a key is released,
or another press rules out a longer match. The longest completed prefix wins.
The action stays down until the first member is released. Other member
releases are consumed. Holding F+D therefore activates `nav` until either
key goes up.

If no combo completes, buffered presses enter normal processing in order.
Tap-hold decisions count from the original press, including time spent
waiting for a combo. For example, with a 40 ms combo window and a 25 ms
tap-hold term, releasing a lone member after 30 ms selects hold. KMonad
waits until it can rule out the combo before sending the hold action.
For a combo mapped to a tap-hold, timing starts when the last member goes
down, even if a longer combo is still possible.
Use a short term for frequently typed keys. Unrelated keys pass immediately
when there is no pending match.

- Use literal key names from `defsrc` for members. Each must occur only once
  in a chord. Outputs can be buttons or aliases, including timed actions.
- All blocks share one term (1–60000 ms). The deadline itself is outside
  the window. Omit `:layer` for a global rule. Scoped rules apply when the
  named layer is on top at the first press, including the active base layer.
- Two rules with identical members cannot apply in the same layer. Different
  layers may use the same chord. Only physical input starts a combo.

# Autocorrect

`defautocorrect` enables exact whole-word correction on US QWERTY.
Type `teh` followed by Space, comma or period in this example:

```lisp
(defautocorrect :boundaries (spc , .)
  "teh" "the"
  "adn" "and")
(defsrc t e h a d n spc , . f8 f9)
(deflayer base t e h a d n spc , . (autocorrect-undo) (autocorrect-toggle))
```

`autocorrect-undo` restores the previous spelling and delimiter immediately
after a correction. `autocorrect-toggle` switches correction off or on and
clears the current word. Both buttons require a dictionary.

Use a single block. The default boundary is Space. You can select Space,
comma, period and semicolon. To read a UTF-8 file relative to your `.kbd`,
put `:file "words.txt"` before `:boundaries` or any inline pairs. For example,
`(defautocorrect :file "words.txt" "teh" "the")` adds one inline entry to:

```text
# words.txt
adn and
recieve receive
```

Use two lowercase ASCII words per line, each 1–32 letters. The combined
dictionary can contain up to 10,000 distinct source words. Corrections
preserve lowercase, title case and uppercase. Mixed case and words longer
than the longest entry are skipped. Release held keys before the delimiter.
Keyboard shortcuts, raw output, Repeat, macro playback and mouse buttons
interrupt matching. The replacement cannot trigger another correction.

KMonad sends Backspace and replacement keystrokes. It cannot see application
text, password fields, external cursor changes, Caps Lock or the OS layout.
Disable correction in sensitive fields, terminals and applications where
Backspace has a different meaning.

# Mouse keys

```lisp
(defsrc h j k l u i spc ret)
(deflayer base
  (mouse-move left :speed 2) (mouse-move down) (mouse-move up) (mouse-move right)
  (mouse-scroll up) (mouse-scroll down) (mouse-button left) (mouse-button right))
```

- `mouse-move` takes `left`, `right`, `up` or `down`. A tap sends one
  relative step. Set `:speed` to 1–64 units per step (default 3). A hold
  repeats about every 16 ms, increasing by the base speed every 12 ticks
  up to four times that speed. The OS may apply additional acceleration.
  Set `:accel` after `:speed` to change the ticks per speed increase (1–1000).
  Zero disables acceleration: `(mouse-move left :speed 1 :accel 0)` moves
  one unit per tick. Hold two directions to move diagonally.
- `mouse-scroll` takes the same directions. A tap sends one wheel step;
  holding repeats every six ticks by default. Set `:interval` to 1–1000 ticks,
  e.g. `(mouse-scroll up :interval 3)`. Horizontal scrolling depends on the app.
- `mouse-button` accepts `left`, `right` or `middle`. Hold to drag.
  Two bindings for the same button share a hold until both are released.

Linux uses a separate uinput mouse when mouse bindings are configured.
Windows uses SendInput; macOS uses Quartz and may require Accessibility
permission. Mouse events bypass keyboard Repeat, one-shots and macro recording.

# Dynamic macros

```lisp
(defsrc a s d f g j k)
(deflayer base (macro-record 1) (macro-stop) (macro-play 1)
               (macro-record 2) (macro-play 2 :timed true) j k)
```

Tap A for `macro-record`, type J and K, then tap S for `macro-stop`.
Tap D for `macro-play`. F and G use a second slot with timed playback.
Both slots are memory-only. Avoid recording passwords.

- Recording captures resolved key presses and releases, including modifiers.
  Playback skips bindings, commands, overrides and Repeat history. Keys held
  before recording are excluded. Stop closes any remaining holds in the clip.
- Stop saves the take, even if empty. Starting another recording discards
  the unfinished take. Exceeding 512 presses discards it too, preserving the
  previous slot. Playback requests during recording are ignored.
- Default playback queues the clip at normal output speed. `:timed true`
  preserves gaps up to 60 seconds each, starting at the first press. Live
  input can interleave. Stop or start another recording to cancel pending
  events and release playback holds. Already queued events cannot be recalled.

# One-shots

Tap `one-shot-mod` to apply a modifier to the next ordinary keystroke,
or `one-shot-layer` to select a layer for that keystroke. Use a specific
modifier such as `lsft` or `rctl` and an existing layer name.

```lisp
(defsrc a s d f j k)
(deflayer base
  (one-shot-mod lsft :timeout 1500)
  (one-shot-mod lctl)
  (one-shot-layer nav :timeout 0)
  (one-shot-cancel) j k)
(deflayer nav _ _ _ _ left right)
```

- Tap A, S and D, then J to send Ctrl+Shift+Left. The next J is plain.
  The most recently armed layer has priority; transparent positions
  fall through. Leave the one-shot bindings reachable for unlocking.
- Hold a binding to apply it to multiple strokes. Releasing it after use
  leaves nothing pending. Modifier presses are sent with the target key,
  so tapping a one-shot alone emits nothing.
- Tap the same target twice without using it to lock it. Tap it again
  to unlock. `one-shot-cancel` clears all one-shots, including locks
  and holds. Ordinary layer locks and physical modifiers are independent.
- Each unused tap expires 5000 ms after release by default. Set `:timeout`
  to 1–60000 ms or 0 for no expiry. Locked targets do not expire.
- A normal key press consumes all pending targets together. Blocked keys,
  modifier-only actions, raw presses, commands and Repeat do not consume
  them. A macro spends them on its first ordinary stroke. Overrides see
  the combined modifiers and layer; Repeat remembers the resolved result.

# Leader Key

`leader` takes a timeout in milliseconds (1–60000), followed by pairs
of physical key sequences and buttons. Tap the binding to start. You can
release it before typing the sequence.

```lisp
(defsrc caps j k w q)
(defalias lead (leader 500
  (j)   home
  (j k) end
  (w q) (tap-macro : w q ret)))
(deflayer base @lead j k w q)
```

- Caps, J, K sends End immediately. Caps, J followed by 500 ms of
  inactivity sends Home because J is also the start of a longer sequence.
- Each matching press restarts the timeout. Releases do not. A complete
  sequence with no longer alternative taps its button immediately. Use a
  button with a tap action, such as a macro, shortcut or layer switch.
- On a wrong key, the entire attempted sequence, including the wrong
  key, runs through the keymap once. An unfinished sequence also replays
  on timeout. The Leader binding itself is consumed.
- Keys match by physical name before layer remapping and combos. You can
  use positions outside `defsrc`. Replayed keys bypass combo recognition.
  Previously held keys still release normally. A repeated position such
  as `(j j)` requires releasing J between presses.

# Retro Tapping

`retro-tap` takes a timeout in milliseconds, a tap button and a hold button.

```lisp
(defsrc a j)
(deflayer base (retro-tap 200 a lctl) j)
```

- Release A before 200 ms to type `a`.
- Press J while holding A to send Ctrl+J, whether or not 200 ms have passed.
- Hold A alone for 200 ms to press Ctrl. When you release A, KMonad
  releases Ctrl first and then taps A.

Any other press reaching the input hooks cancels the late tap, even a
blocked key. Releasing an older key does not. Use a reversible hold action
such as a modifier or `layer-toggle`. The OS sees the modifier press and
release even when you type the late tap, so a standalone Alt or Meta
binding may also open a menu.

# Quick Tap

`quick-tap` takes a repeat window, a hold timeout (both in milliseconds),
a tap button and a hold button.

```lisp
(defsrc a j)
(deflayer base (quick-tap 150 200 bspc lctl :timeout-button lalt) j)
```

On a fresh press this works like `tap-hold-next-press`: tap A for
Backspace, press J while A is down for Ctrl+J, or wait 200 ms for Alt.
Without `:timeout-button`, the timeout would also give Ctrl.

After a tap, press the same binding again **less than 150 ms from the
previous press** to hold Backspace immediately. Your OS controls repeat
speed. Each consecutive repeat renews the window. Zero disables it.
A hold or any intervening press reaching the keymap ends the sequence.
Positions, layers and combos have separate binding identities, even if
they use the same alias.

# Auto Shift

`auto-shift` takes a positive timeout in milliseconds and a single
non-modifier key. For example:

```lisp
(defsrc a 1 /)
(defalias aslash (auto-shift 175 /))
(deflayer base (flow-tap 150 (auto-shift 175 a)) (auto-shift 175 1) @aslash)
```

- Release before the timeout or roll into another key to send a plain tap.
- Hold through the timeout to press left Shift and the target key. The
  target stays down until release, allowing normal OS repeat. Pressing
  another key first lifts the generated Shift before that key is processed.
- With a modifier already down, the target goes down immediately and
  follows your release. This keeps shortcuts responsive.
- Flow Tap can force the plain tap during fast typing. Caps Word and
  Key Overrides still apply, and Repeat remembers the resolved stroke.

The OS layout determines shifted symbols. On US QWERTY, holding `1`
produces `!` and holding `/` produces `?`.

# Flow Tap

`flow-tap` takes a window in milliseconds and a button. It runs the button's
tap action if the previous typing press was less than `milliseconds` ago.
Otherwise the button behaves normally. Zero disables the shortcut.

```lisp
(defsrc a s j)
(defhands (left a s) (right j))
(defalias act (flow-tap 150 (chordal-hold 200 a lctl)))
(deflayer base @act s j)
```

Tap S, then press A within 150 ms. A taps immediately, even if you keep
holding it and press J. After a pause, A followed by J sends Ctrl+J.
The 200 ms hold timeout applies only when Chordal Hold runs.

The window starts at the input press, including when replay delays the
decision. Releases never extend it. Letters, Space, comma, period,
semicolon, apostrophe and slash count after mapping and overrides. Shift
is allowed. Ctrl, Alt, Meta, other ordinary keys, raw presses and Repeat
break the run. Each immediate letter tap starts a new window.

# Chordal Hold

`chordal-hold` decides between tap and hold using the hand that presses
the next key. Add one top-level `defhands` block and use the button on
the dual-role keys you want to change.

```lisp
(defsrc a s j k spc)
(defhands (left a s) (right j k))
(defalias
  act (chordal-hold 200 a lctl)
  jsh (chordal-hold 200 j rsft :timeout-button ralt))
(deflayer base @act s @jsh k spc)
```

While A is down, before 200 ms:

- Release A alone to type `a`.
- Press S to type `a` immediately, then process S normally.
- Press K to hold Ctrl for K. Releasing A releases Ctrl.
- Press Space to hold Ctrl. A key omitted from either hand assignment
  uses the ordinary `tap-hold-next-press` behavior.

If no press decides the action before the deadline, the hold action starts.
`:timeout-button` replaces that action only on timeout. In the example J
holds right Shift for an opposite-hand chord, or right Alt after 200 ms
alone. Releases of older keys do not restart the timer.

List physical key names once each, left group first. Positions stay the same
across layers and aliases. You can include fallthrough keys outside `defsrc`.
A combo uses its first **declared** member as its position, regardless of
press order. `defhands` leaves existing tap-hold buttons unchanged.

# Key Overrides

Use a top-level `defoverride` block to replace a key when specific modifiers
are down. For example, Shift+Backspace sends Delete, and Ctrl+Shift+H
sends Ctrl+Left:

```lisp
(defoverride
  (shift bspc) del
  (ctrl shift h) (lctl left))

(defoverride :layer nav
  (rsft bspc) home)
```

The last block requires a layer named `nav`. A matching rule on the top
layer wins over a global rule. Within a scope, more required modifiers win,
then the earliest declaration. Duplicate triggers in one scope are errors.

- Put modifiers before the trigger key. `shift`, `ctrl`, `alt` and `meta`
  accept either side. Use `lsft`, `rctl`, etc. to require a particular side.
  Each group masks both sides while the replacement is active.
- Use a single non-modifier key or a chord with concrete modifiers as the
  replacement. Required modifiers are temporarily removed; unrelated ones
  remain active. To keep Ctrl in the second example, include `lctl` in
  the replacement. Use literal key names for triggers and replacements.
- Matching happens once on the resolved key press, after layer mapping,
  combos and tap-hold decisions. Changing layers or releasing a modifier
  cannot change which key is released. The newest held ordinary key controls
  which modifiers are visible during overlapping presses.
- Caps Word processes the replacement. Repeat remembers the resulting
  stroke and bypasses matching. Shift generated by Caps Word does not
  trigger overrides. Explicit press-only and release-only target keys
  bypass matching.

# Buttons

**Gesture and timing buttons (since 0.7.0)**

Hold `swap-hands` to exchange paired positions on the current layer.
Example: `(swap-hands (s l) (d k) (f j))`. Unpaired keys and combos
keep their usual meaning. The most recently held map takes precedence.

`layer-tap-toggle` temporarily activates a layer on hold or interruption.
Tap the specified number of times to toggle its lock. Keep the position transparent
on the overlay. Example: `(layer-tap-toggle numbers 3 :timeout 200)`.

`key-lock` arms one lock. Tap `(key-lock)`, then tap the target to keep it down.
Tap the same target again to release it. Other keys work as usual.

`tapping-term-inc`, `tapping-term-dec` and `tapping-term-reset` adjust future tap-hold decisions.
The shared offset is limited to ±60000 ms and resets on restart. Existing timers keep their deadlines.

`tap-dance` gives each press and the gap between presses its own timeout.
An interrupting press selects hold while down and tap while up.
Example: `(tap-dance 200 :tap esc :hold lctl :double-tap tab :double-hold lsft)`.

Defining fancy buttons is why we're here, right? There are a variety of
these things here, as well as some helpers to make entering them into
layers (more below) much easier.

## Press- or release-only buttons

- `(press-only x)` : Send the *press* of x when this button is tapped
- `(release-only x)` : Send the *release* of x when this button is tapped

It is possible to define buttons that only press or release a virtual output
button. They are useful in tap-macros, especially ones that are going to be
executed in a 'known context'. Assume you want to use your physical alt button
to *both* open a layer, but also to function as a basic `alt` key. This can be
achieved by `(around met (layer-toggle my-layer))`. However, if you have a macro
inside `my-layer` that taps alt, then this would release alt until the layer is
reactivated (by physically releasing and repressing the `alt` key). The macro,
however, can instead be affixed by `(press-only met)`, making the last step of
the macro the reactivation of the `alt` key, solving the problem.

## Modded Buttons

To make key-entry easier, KMonad already provides some syntax for
Emacs-like specification of key chords. They are defined like this:

  - `C-` : `(around-implicit lctl X)`
  - `A-` : `(around-implicit lalt X)`
  - `M-` : `(around-implicit lmet X)`
  - `S-` : `(around-implicit lsft X)`

Then `RC-`, `RA-`, `RM-`, and `RS-` behave exactly the same, except
using the right-modifier.

The definition of a key chord then looks like this:

```clojure
(defalias Ca C-a) ;; this is equivalent to (defalias Ca (around-implicit lctl a))
```

## General Purpose Buttons

### Magic Keys

- `(magic-swap lctl lalt)` exchanges two distinct modifier keycodes until
  tapped again or KMonad restarts. Swaps apply across layers before override
  matching. One-shot additions and replayed output keep their saved keycodes.
  Release both modifiers before toggling. A toggle is ignored if either is
  held or belongs to another active pair.

### Capitalizing one word with `caps-word`

Tap `(caps-word)` to start or stop capitalizing. On a US layout, typing
`foo-bar2` followed by Space and `baz` produces `FOO_BAR2 baz`.

```lisp
(defalias
  cap (caps-word)
  cwt (caps-word :timeout 2000))
```

Caps Word applies Shift to A–Z and the minus key after remapping. Digits
(including keypad digits), Backspace, Delete and Shift keep the word active.
Other ordinary keys end it before they are sent, so Ctrl, Alt and Meta
shortcuts keep their usual meanings. Layer changes do not end the word.
The result depends on the host layout and Caps Lock state.

The default idle timeout is 5000 ms. Use `:timeout 0` to disable expiry.
Timeouts are checked on the next ordinary press or toggle and never cut
short a held key. Repeat replays the saved capitalization even after you
toggle Caps Word off.

After `:timeout`, optional arguments in order are `:mode` (`toggle`, `on`,
or `off`), `:continue` (keep typing without adding Shift), and `:shift`
(keep typing with Shift). For example, `(caps-word :mode on :continue (spc -)
:shift (1))` starts or refreshes the word, leaves spaces and hyphens plain,
and shifts `1`. Other keys retain the defaults. The lists must be disjoint
and contain only non-modifier keycodes. Use `(caps-word :mode off)` to stop.

### Literal text

- `(text "Hello!\n" :delay 10)` taps each character on press, with an optional
  delay of 0–60000 ms between characters. Use `\n` for Enter and `\t` for Tab.
  Printable ASCII assumes a US layout. Other supported characters use compose.
  Override individual characters with `:layout` after the optional delay:
  `(text "yY" :layout (("y" z) ("Y" S-z)))` targets a host with Y and Z swapped.
  Each entry maps one character to a keycode or Shift plus a keycode.
  Held modifiers still affect the output.

### Named compose characters

- `(unicode NAME)` uses the same `cmp-seq` and `cmp-seq-delay` as the literal
  character. For example, `(unicode EuroSign)` types `€` on a host with
  compatible compose support. Use the case-sensitive names in the third column
  of [ComposeSeq.hs](../src/KMonad/Keyboard/ComposeSeq.hs). Quote names with spaces.
  Add a second name for a shifted pair: `(unicode eacute Eacute)` taps é
  normally or É with either output Shift held. KMonad releases Shift around
  the sequence and restores it afterwards. Pairs bypass override matching
  for the compose strokes and leave Repeat history unchanged.

### Repeating keys with `repeat-key` and `alternate-repeat`

Optional top-level `(defrepeat :ignore (spc lsft rsft))` keeps Space from
replacing the previous key and drops both Shift keys from its saved modifiers.
The original keystrokes still reach the host. Both repeat buttons share this
history. List output keycodes, including each modifier side separately.

- `(repeat-key)` holds the last ordinary output key with its original modifiers
  until you release Repeat. For example, type Ctrl+C, release both keys,
  then press Repeat to send Ctrl+C again. Other held modifiers still apply.
- `(alternate-repeat)` uses the opposite key with the same modifiers.
  Built-in pairs are Left/Right, Up/Down, Home/End, Page Up/Page Down,
  Backspace/Delete, browser Back/Forward, previous/next track and Ctrl+Z/Ctrl+Y.
  Add symmetric overrides with `(alternate-repeat (j k) (h l))`. Each
  non-modifier key may appear only once per button. Explicit pairs take
  precedence. An unknown opposite produces no output.

Both buttons use the most recent ordinary key press after remapping, including
fallthrough, combo outputs and the last key of a macro. Modifiers alone,
layer actions, shell commands, press-only/release-only operations and repeats
leave history unchanged. Before the first stroke, or while the target key is
already held, both buttons do nothing.
The bare key name `repeat` still sends the media-repeat key.

### Other general purpose buttons

+ `defalias`: define a name for a button. This can then be referenced in
  a layer using the `@name` syntax (see [layers](#layers) below).

  ```clojure
  (defalias
    num (layer-toggle numbers) ;; Bind num to a button that switches to a layer
    kil C-A-del                ;; Bind kil to a button that Ctrl+Alt+deletes
  )
  ```

+ `around`: combine two keys into one.

  ```clojure
  (defalias ad (around alt del)) ;; this is like pressing Alt+Del
  ```

+ `around-only`: `around` but release the outer button as soon as others are pressed.

    ```clojure
    (defalias
      A (around lsft a)
      A' (around-only lsft a)
    )
    ```

    `@A'` is simply an uppercase letter but with the following difference to the `@A`:

    P@A Pb R@A Rb -> AB
    P@A' Pb R@A' Rb -> Ab

+ `around-when-alone`: similar to `around-only` but when all other buttons have been released
    the outer button is repressed.

    ```clojure
    (defalias
        A'' (around-when-alone lsft a)
    )
    ```

    P@A'' Tb Tc R@A'' -> Plsft Pa Rlsft Tb Tlsft Tc Plsft Ra Rlsft

+ `around-implicit`: the around variant used implicit

    ```closure
    (defalias
        =A (around-implicit lsft a)
    )
    ```

    `@=A` is the desugared form of `A`

+ `around-next`: perform the next button-press inside some context (like
  `layer-next` but more generalized)

  ```clojure
  (defalias ns  (around-next sft))  ;; Shift the next press
  ```

+ `around-next-single`: perform only the next event (keypress or release)
  inside some context.

+ `before-after-next`: tap a button prior to key press and tap another
  after key release.
  ```clojure
  (before-after-next tab S-tab)
  ```

+ `around-next-timeout`: like `around-next` except that if other button press is not detected within
  some timeout, some other button is tapped.

  ```clojure
  (around-next-timeout 500 sft XX)
  ```

+ `sticky-key`: act like the key is held temporarily after just one
  press for the given amount of time (in ms).

  ```clojure
  (defalias slc (sticky-key 500 lctl))
  ```

+ `stepped`: perform the next button in the circular sequence
  whenever it is pressed.
  ```clojure
  (stepped (press-only lctl) (release-only lctl))
  ```

  This button:
  - presses control the first time it is tapped
  - releases control the second time it is tapped


+ `pause`: pause for the given number of ms.

  ```clojure
  (defalias
    ta3 (tap-macro K P5 M P4 o P3 n P6 a (pause 5) d) ;; P5 = (pause 5)
  )
  ```

+ `cmd-button`: take two arguments, the second one of which is
  optional. These represent the commands to be executed on pressing and
  releasing the button respectively

  ```clojure
  (defalias
    dat (cmd-button "date >> /tmp/kmonad_example.txt")   ;; Append date to tmpfile
    pth (cmd-button "echo $PATH > /tmp/kmonad_path.txt") ;; Write out PATH
    ;; `dat' on press and `pth' on release
    bth (cmd-button "date >> /tmp/kmonad_example.txt"
                    "echo $PATH > /tmp/kmonad_path.txt")
  )
  ```

## Tap buttons

Tap buttons are an integral part of KMonad. Everyone has different
preferences—that's why there are so many! Particularly when using
home-row modifiers, you will find some of the more crazy seeming buttons
to be the most comfortable.

+ `tap-macro`: take a sequence of keys and tap them, but don’t release
  the last key until the button is released.

  ```clojure
  (defalias ta1 (tap-macro K M o n a d))
  ```

  A `tap-macro` can take an optional `:delay` keyword (in ms)—this will
  wait for that amount of time after each keypress:

  ```clojure
  (defalias
    ta1 (tap-macro K M o n a d :delay 5)
    ;; equivalent to: (tap-macro K P5 M P5 o P5 n P5 a P5 d)
  )
  ```

+ `tap-macro-release`: like `tap-macro` but don’t press the last key
  until the button is released.

  ```clojure
  (defalias ta2 (tap-macro-release K M o n a d))
  ```

+ `multi-tap`: combine a sequence of keys into one key with a timeout
  between each key, as well as a last (default) button without a delay.

  ```clojure
  (defalias mt  (multi-tap 300 a 300 b 300 c 300 d e))
  ```

+ `tap-next`: combine 2 buttons, one for when the button is tapped and
  one for when it is held. The decision of what to execute is based upon
  whether the next event (keypress or release) is the buttons own release or not.

  ```clojure
  (defalias tan (tap-next a sft))
  ```

+ `tap-hold`: like `tap-next` but with a timeout for tapping. If the key
  is released before the timeout it taps, if not then it holds.

  ```clojure
  (defalias tah (tap-hold 200 a sft))
  ```

+ `tap-hold-next`: a combination of `tap-next` and `tap-hold`: like
  `tap-next`, but _also_ switch to hold after a period of time.

  ```clojure
  (defalias thn (tap-hold-next 1000 a sft))
  ```

+ `tap-next-release`: like `tap-next` but decide whether to tap or hold
  based on the next release of a key (that was not already pressed when
  this button was pressed).

  ```clojure
  (defalias tnr (tap-next-release a sft))
  ```

+ `tap-next-press`: like `tap-next` but decide whether to tap or hold
  based on whether another key is pressed before this one is released.

  ```clojure
  (defalias tnp (tap-next-press a sft))
  ```

+ `tap-hold-next-press`: like `tap-next-press` but with an
  additional timeout. This is just like `tap-hold-next`, but with
  `tap-next` swapped out for `tap-next-press`.

  ```clojure
  (defalias thp (tap-hold-next-press 1000 a sft))
  ```

+ `tap-hold-next-release`: like `tap-next-release` but with an
  additional timeout. This is just like `tap-hold-next`, but with
  `tap-next` swapped out for `tap-next-release`.

  ```clojure
  (defalias thr (tap-hold-next-release 1000 a sft))
  ```

+ `tap-hold-next`, `tap-hold-next-press`, `tap-hold-next-release`,
  `quick-tap` and `chordal-hold` can take an optional
  `:timeout-button` keyword to specify a button other than the
  hold button which should be held when the timeout expires.

  ```clojure
  (defalias
    thn (tap-hold-next 200 a lsft :timeout-button x)
    thr (tap-hold-next-release 200 a lsft :timeout-button x)
  )
  ```

# Layers

KMonad allows you to define and operate on several _layers_; these are
just collections of keys.

+ `defsrc`: define the input keys of your physical keyboard. This should
  reflect the keys on your keyboard as closely as possible. Although a
  `defsrc` is very similar to a layer visually, it is not a one and will
  thus not be used as one! It only serves to define where the different
  keys are and what kind of layout kmonad is initially dealing with.
  It also supports giving a name via `:name <my-source-name>` as the
  first argument.

  For example, an ANSI 60% keyboard may be represented as:

  ```
  (defsrc
    grv  1    2    3    4    5    6    7    8    9    0    -    =    bspc
    tab  q    w    e    r    t    y    u    i    o    p    [    ]    \
    caps a    s    d    f    g    h    j    k    l    ;    '    ret
    lsft z    x    c    v    b    n    m    ,    .    /    rsft
    lctl lmet lalt           spc            ralt rmet cmp  rctl
  )
  ```

  See the [keyboard templates](../keymap/template) for further
  inspiration.

+ `deflayer`: defines a layer to be used later.

   For example, defining a qwerty layer, as well as one for special
   symbols and numbers:

   To use a named source block add `:source <my-source-name>` after
   the layer name.

   you can also overwrite the `implicit-around` setting by adding
   `:implicit-around <setting>`.

  ```
  (deflayer qwerty
    grv  1    2    3    4    5    6    7    8    9    0    -    =    bspc
    tab  q    w    e    r    t    y    u    i    o    p    [    ]    \
    caps a    s    d    f    g    h    j    k    l    ;    '    ret
    lsft z    x    c    v    b    n    m    ,    .    /    rsft
    lctl @num lalt           spc            ralt rmet @sym @kil
  )

  (deflayer numbers
    _    _    _    _    _    _    _    _    _    _    _    _    _    _
    _    _    _    _    _    XX   /    7    8    9    -    _    _    _
    _    _    _    _    _    XX   *    4    5    6    +    _    _
    _    _    \(   \)   .    XX   0    1    2    3    _    _
    _    _    _              _              _    _    _    _
  )
  ```

## Tri-layer

`(deftri lower raise adjust)` activates the `adjust` layer whenever
`lower` and `raise` are both active, in either order.

```lisp
(defsrc a s j)
(deftri lower raise adjust)
(deflayer base (layer-toggle lower) (layer-toggle raise) j)
(deflayer lower  _ _ left)
(deflayer raise  _ _ right)
(deflayer adjust _ _ home)
```

Hold A and S together and press J for Home. Release S and J becomes
Left. Release A instead and J becomes Right. A key already down keeps
its original release action.

The current base counts as active. A derived layer sits immediately above
its higher prerequisite. Newer unrelated overlays keep their priority.
Explicitly activating the target keeps it active after the rule stops
matching. Rules may depend on other rules, in any declaration order.
At the same dependency depth and insertion point, earlier rules win.
Use distinct prerequisites and one rule per target. Cycles are invalid.

## Layer Lock

`layer-lock` toggles a lock on the top overlay. With only the base
active, `(layer-lock)` does nothing. Name a layer to toggle it directly,
even when it is inactive.

```lisp
(defsrc a s d j)
(deflayer base (layer-toggle nav) (layer-lock) (layer-lock nav) j)
(deflayer nav  _ _ _ left)
```

Hold A and tap S. After you release A, J still sends Left. Tap S again
to unlock. D toggles the same lock by name. Leave the unlock position
transparent on `nav` or bind an unlock key there.

A lock survives the end of a hold, `layer-rem`, or a tri-layer rule
becoming inactive. Unlocking leaves any other activation in effect.
Several layers can be locked independently. Locks last until toggled
off or KMonad exits.

## Operating on Layers

There are many buttons that can operate on layers.

+ `layer-toggle`: toggles to a specific layer as long as the key is held.

  ```clojure
  (defalias ket (layer-toggle toggled-layer))
  ```

+ `layer-delay`: change to the layer temporarily for the given amount of
  time (in ms).

  ```clojure
  (defalias ked (layer-delay 500 delayed-layer))
  ```

+ `layer-next`: the next key press is handled by another layer
  (leader-key style).

  ```clojure
  (defalias ken (layer-next next-layer))
  ```

+ `layer-switch`: change the base layer; i.e., deregister the
  bottom-most layer and swap it out with another one.

  ```clojure
  (defalias kes (layer-switch switch-layer))
  ```

+ `layer-add` and `layer-rem`: overlay a layer on top of the current
  layer resp. remove the overlayed layer from the current layer.

  NOTE: The above two commands can be particularly dangerous if used
  alone and should really only be used together. Be careful that you
  don't make a configuration in which you can't switch back to your base
  layer!

  ```clojure
  (defalias
    add (layer-add multi-overlay)
    rem (layer-rem multi-overlay)
  )
  ```
