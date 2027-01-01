# Changelog

A log of all notable changes to KMonad.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0)

## Unreleased

### Added

- Select a macOS keyboard by vendor ID, product ID and serial with
  `iokit-serial`. `list-keyboards` reports serials and numeric IDs.

### Fixed

- Exact macOS selectors reject missing or ambiguous devices and stop
  capture on disconnect.
- Windows reports hook startup and output failures, wakes an idle listener
  on shutdown and releases held outputs after stopping key repeat.

## 0.9.0 – 2027-01-01

### Added

- Activate a mouse overlay from relative movement and match window titles
  with the Sway/i3 helper. Expose opt-in press counters over `--control`.
- Download a static Linux executable or an Arch Linux package for x86_64.

- Stream active layers, layer locks, Key Lock and macro recording status
  to a desktop panel with `--status-json`.
- Reload compatible bindings without changing how held keys release.
- Inspect state, switch base layers, toggle layer locks and change the tapping
  term through `--control`.
- Select overlays by focused application with `--app-layer` and a focus
  reporter. A helper for Sway and i3 is included.
- Save the base layer and tapping-term offset across restarts with `--state-file`.

## 0.8.0 – 2026-12-31

### Added

- Refer to compose characters by name, e.g. `(unicode EuroSign)` for `€`,
  and define shifted pairs with `(unicode eacute Eacute)`.
- Toggle runtime modifier swaps with `magic-swap`.
- Start or stop Caps Word explicitly and customize plain and shifted continuation keys.
- Exclude keys and modifiers from Repeat history with `defrepeat :ignore`.
- Type literal strings with `(text "Hello!")`, optional inter-character
  delays and per-character host layout overrides.
- Tune pointer acceleration with `:accel` (zero for constant speed) and
  wheel repetition with `:interval`.

### Performance

- Speed up configuration loading by parsing quoted text in chunks and
  checking nested buttons for runtime features in one pass.

## 0.7.0 – 2026-12-30

### Added

- Require a specific press order, set a custom time window, or require a
  tap or hold for individual combos.
- Bind separate actions to a tap, hold, double tap and double hold with
  `tap-dance`.
- Adjust the tapping term for future tap-hold decisions without restarting
  KMonad using `tapping-term-inc`, `tapping-term-dec` and `tapping-term-reset`.
- Use `key-lock` to keep the next key pressed until you tap it again.
- Hold `layer-tap-toggle` for temporary layer access or tap it a configured
  number of times to lock or unlock the layer.
- Hold `swap-hands` to exchange selected key pairs on the active layer.

### Changed

- Reduce allocations when matching ordered combos and processing timers
  for gestures that have already completed.

## 0.6.0 – 2026-12-27

### Added

- Bind simultaneous keys with global or layer-specific combos, or enter
  ordered sequences with a Leader key.
- Tune tap and hold decisions with Chordal Hold, Flow Tap, Quick Tap,
  Retro Tapping and Auto Shift.
- Use one-shot modifiers and layers, lock overlays, and activate a third
  layer automatically when two other layers are active.
- Repeat the last key or a configured alternate, apply modifier-specific
  overrides, and type uppercase words with Caps Word.
- Record and replay dynamic macros, move the pointer, scroll and drag.
- Correct whole words using a custom dictionary, preserving case and
  supporting immediate undo.

### Fixed

- Run hooks for the same event in registration order and replay the key
  that interrupted a timed hold before subsequent buffered keys.

## 0.5.0 – 2026-12-22

### Added

- Add the macOS `iokit-registry-id` input selector, which seizes one current
  IOKit keyboard rather than every keyboard sharing a product string.
- Added macOS HID mapping for Do Not Disturb key on Apple Silicon Mac keyboards (MacBook Pro 14"/16" 2021+, MacBook Air M2+, Magic Keyboard with Touch ID)
- Added `dnd` alias for the do not disturb key

### Changed

- Reduce configuration work by reusing resolved aliases and parsing shared
  button and gesture prefixes once.
- Allocate switch state on first use and share unchanged parts of layer stacks.
- Reduce per-event work in hook dispatch, buffered input replay, and key lookup.
- Use the threaded Unix runtime's timer manager for positive hook timeouts.
- Decode Linux input records in place and streamline key translation on
  Windows and macOS.

## 0.4.5 – 2026-05-03

### Breaking

- Update Karabiner-DriverKit to 6.8.0 (#937, #1025)
  You will now need to [start the server yourself](doc/installation.md#starting-the-dext-daemon).
- With systemd v258 udevd ignores `GROUP=` setting with a non-system group.
  If you followed the [FAQ entry: How do I get Uinput permissions?](doc/faq.md#q-how-do-i-get-uinput-permissions)
  and created the `uinput` group delete the group (`sudo groupdel uinput`)
  and create a new group with the user added to it (see FAQ entry).

### Added

- `XX` may be used in `defsrc` as a placeholder button.
  Buttons binded to it will never trigger. (#992)
- Using `:ignore-missing` in `device-file` you can wait for the device to be
  connected before starting and allow reconnecting in case of disconnect. (#1017)
- Windows OEM Specific keycodes without name are now ignored. (#1043)
- Added Windows only key `VKOEM8`. (#1043)

### Changed
- Aliases can now refer to later aliases instead of just earlier ones. (#992)
- Aliases can now be used in `defsrc` if they are a keycode (#992)
- Failure to grab or release the keyboard are now accompanied with the os error on Linux (#1017)

### Fixed

- Fixed excessive backtracking in the parser leading to unreadable errors (#985)
- Fixed the `c_src/mac/list-keyboards.c` on Apple SDK < 12.0 (#987)
- Fixed random crash on startup on windows. (#1005)
- Fixed nested `implicit-around`s in `tap-macro`s are inconsistent. (#1012)
- Fixed `sticky-key` as tap in `tap-hold` style buttons. (#1014)
- Fixed nix system variable renamed deprecation warning. (#1046)
- Fixed race condition when key event arrives while timeout is processed (#1049)

## 0.4.4 – 2025-04-11

### Added

- Added names for the keys `rfkill` and `micmute` (#883).
  If you previously used the buttons `missing247` and `missing248`, please update to the new names.
- Added more MacOS keys (#936)
- Added keycodes above 255. If you are on linux you can use them now. (#935)
- Added `boot.initrd.services.kmonad.enable` NixOS option to use KMonad in the initrd (#941).
- Added `key-seq-delay`, a more general version of `cmp-seq-delay`, which enforces a minimum delay
  after each key event. (#908)
- Added `tap-hold-next-press` which is like `tap-next-press` but with an additional timeout. (#971)
- Set unknown keyboard names to "Unknown External Keyboard" on Macos. (#980)

### Changed

- `multi-tap` now holds when interrupted by another key while held. (#897)
- `key-seq-delay` defaults to 1ms (#975).
  If this slowdown in e.g. `tap-macro`s bothers you, you may want to set it to 0.
  If you used `cmp-seq-delay`, you probably no longer have to,
  as `key-seq-delay` effectivly already implies a `cmp-seq-delay`.

### Fixed

- Fixed `tapMacro` and `tapMacroRelease` behaviour which was slightly broken in #873 (#906)
- Fixed keycode translation problem on windows (#894)
- Fixed keyrepeat not working in tty on linux (#913)
- Fixed `multi-tap` not holding (#958, #976)
- Fixed `multi-tap` cancelling on release of other keys (#974)

## 0.4.3 – 2024-09-11

### Added

- Added `stepped`. It performs the next button from a circular sequence
  whenever it is pressed.
- Implemented named source blocks.
  To name a source block add `:name <name>` at the beginning of the
  `defsrc` block. To use it add `:source <name>` after the layer name to the
  `deflayer` block. (#831)
- Added `around-only`, which works like `around` but releases the outer button
  when others are pressed. (#859)
- Added `around-when-alone`, which also represses the outer button when only
  the inner button is pressed and all others have been released. (#859)
- Allow customization of implicit `around`s (#859)

### Changed

- Update Karabiner-DriverKit to 3.1.0 (#780)
- Added tests to check that every button has documentation (#857)
- `defsrc` with duplicate keycodes are now forbidden (#860)

### Fixed

- Fixed crash on non-US backslash under MacOS (#766)
- Fixed broken keyboard due to circular event handling under MacOS (#781)
- Fixed crash on unhandled buttons by ignoring them (#807)
- Fixed parse errors relating to whitespace (#796, #875)
- Fixed broken compose sequences (#823, #869)
- Fixed parse errors when using keys only available on Darwin OS (#828)
- Fixed `around-next` wasn't parsable (#857)
- Fixed most buttons which behave weird in nested tap situations (#873)

## 0.4.2 – 2023-10-07

### Added

- Added `around-next-single`, a variant of `around-next` that will release its
  context on any change, as opposed to only on the release of the 'arounded'
  button.
- Added default compose sequence for Ü
- Added systemd user unit
- Added runit startup script
- Added short delay in startup
- Added macOS 11.0 support
- Added a `sticky-key`
- Expanded documentation
- Added `--version` (`-V`) flag
- Added `+,` for  "add a cedilla"
- Added `:timeout-button` keyword to `tap-hold-next` and
  `tap-hold-next-release`, so that they can switch to a button other than the
  hold button when the timeout expires.
- Added openrc startup script

### Changed

- Reorganized codebase
- The `multi-tap` key now immediately taps the current key when another
  key is pressed during tapping.

### Fixed

- Fixed compilation error under Mac, having to do with typo in Keycodes
- Fixed issue with empty-names for uinput-sinks
- Ignore SIGCHLD to deal with non-termination bug

## 0.4.1 - 2020-09-12

- First release where we start tracking changes.
