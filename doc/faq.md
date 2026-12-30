<!-- markdown-toc start - Don't edit this section. Run M-x markdown-toc-refresh-toc -->
**Table of Contents**

- [Linux](#linux)
    - [Q: How do I get Uinput permissions?](#q-how-do-i-get-uinput-permissions)
    - [Q: How do I know which event-file corresponds to my keyboard?](#q-how-do-i-know-which-event-file-corresponds-to-my-keyboard)
        - [Q: `/dev/input` does not exist?](#q-devinput-does-not-exist)
    - [Q: How do I emit Hyper_L?](#q-how-do-i-emit-hyper_l)
    - [Q: How does Unicode entry work?](#q-how-does-unicode-entry-work)
    - [Q: How do I use the same layout definition for different keyboards?](#q-how-do-i-use-the-same-layout-definition-for-different-keyboards)
- [Windows](#windows)
    - [Q: How do I start KMonad?](#q-how-do-i-start-kmonad)
        - [Using the command-line](#using-the-command-line)
        - [Making a launcher](#making-a-launcher)
- [Mac](#mac)
    - [Q: How to use the special features printed on Apple function keys?](#q-how-to-use-the-special-features-printed-on-apple-function-keys)
- [General](#general)
    - [Q: Why can't I remap certain (non US) buttons?](#q-why-cant-i-remap-certain-non-us-buttons)
    - [Q: How can I remap the Copilot key / other hardware macro keys?](#q-how-can-i-remap-the-copilot-key--other-hardware-macro-keys)
    - [Q: Why don't shifted symbols work (sometimes)?](#q-why-dont-shifted-symbols-work-sometimes)
    - [Q: What does `Ta`, `Pa` and `Ra` stand for?](#q-what-does-ta-pa-and-ra-stand-for)
    - [Q: Why doesn't the 'Print' keycode work for my print screen button?](#q-why-doesnt-the-print-keycode-work-for-my-print-screen-button)
    - [Q: Why can't I remap the Fn key on my laptop?](#q-why-cant-i-remap-the-fn-key-on-my-laptop)
    - [Q: Why do some key combination not work?](#q-why-do-some-key-combination-not-work)
    - [Q: When I run KMonad I get error `Not available under this OS`](#q-when-i-run-kmonad-i-get-error-not-available-under-this-os)
    - [Q: Where can I find a list of keycodes which can be used in KMonad?](#q-where-can-i-find-a-list-of-keycodes-which-can-be-used-in-kmonad)
    - [Q: How do I provide the input and output from the command line?](#q-how-do-i-provide-the-input-and-output-from-the-command-line)

<!-- markdown-toc end -->

## Linux

### Q: How do I get Uinput permissions?

KMonad needs read access to your keyboard and write access to `/dev/uinput`.
See [Linux device access](installation.md#give-kmonad-access) for permission
checks, system groups and the udev rule.


### Q: How do I know which event-file corresponds to my keyboard?

A: By far the best solution is to use the keyboard devices listed
under `/dev/input/by-id`. In some case, you could also try
`/dev/input/by-path`. If you can't figure out which file just by
the filenames, the `evtest` program is very helpful.

#### Q: `/dev/input` does not exist?

A: This may be due to the kernel module `evdev` not being loaded.
Try to run `sudo modprobe evdev`.

### Q: How do I emit Hyper_L?

A: `Hyper_L` is not a core Linux keycode, but is X11 specific instead. KMonad
tries to stay as close to the kernel as possible, so you can run it on other
OSes or without X11. If you want `Hyper_L` to work, you have to make sure that
X11 lines up well with KMonad. See [this issue](https://github.com/kmonad/kmonad/issues/22) for more explanation.

### Q: How does Unicode entry work?

A: Unicode entry works via X11 compose-key sequences. For information on how to
configure KMonad to make use of this, please see [the tutorial](../keymap/tutorial.kbd).

### Q: How do I use the same layout definition for different keyboards?

Use `--input` to override the keyboard in an existing file. On Linux, run one
process per device. Change the output name if you want to tell the virtual
keyboards apart.

```bash
kmonad first.kbd --input 'device-file "/dev/input/by-id/usb-example-event-kbd"' --output 'uinput-sink "Second keyboard"'
```

See [startup and devices](https://github.com/lukelex/kmonad/wiki/Everyday-use#multiple-keyboards)
for reconnecting keyboards or managing several layouts.

## Windows

### Q: How do I start KMonad?

KMonad needs a configuration file. After [installing it](installation.md#windows),
save the [Windows example](https://github.com/lukelex/kmonad/wiki/Setup#windows)
as `first.kbd`.

#### Using the command-line

Open PowerShell in the folder where you saved the file:

```powershell
kmonad.exe .\first.kbd --dry-run
kmonad.exe .\first.kbd
```

Press Ctrl+C to stop. If the executable is in this folder but isn't on your
`Path`, use `.\kmonad.exe`. For diagnostics, `--log-level debug` prints key
events. Avoid typing sensitive information while it's on.

#### Making a launcher

Create a [Windows shortcut](https://github.com/lukelex/kmonad/wiki/Everyday-use#windows)
with the full paths to the executable and configuration in **Target**.

## Mac

### Q: How to use the special features printed on Apple function keys?

A: By default, function keys on Apple keyboards trigger special features
(changing brightness, volume, etc.) when pressed alone, and act as traditional
function keys (F1, F2, etc.) when pressed with <kbd>fn</kbd>. Technically, when
<kbd>F1</kbd> (e.g.) is pressed on an Apple keyboard, it sends the keycode
corresponding to F1; macOS then translates this keycode to a special feature
(depending on whether <kbd>fn</kbd> was pressed) in the [keyboard
driver](https://github.com/pqrs-org/Karabiner-VirtualHIDDevice/issues/1). But
`kmonad` intercepts key presses before this translation can occur, and it emits
keypresses through a driver of its own. Therefore macOS does not translate any
keypresses emitted by KMonad, and the checkbox labeled "Use F1, F2, etc. keys as
standard function keys" in `System Preferences` will have no effect on keyboards
modified by KMonad.

However, we can simulate the default behavior of Apple keyboards by emitting
keycodes that correspond to the special features printed on the function
keys. See [keymap/template/apple.kbd](../keymap/template/apple.kbd) for an
example.

## General

### Q: Why can't I remap certain (non US) buttons?

KMonad works prior to your OS keymapping taking affect.
It also uses the names taken from the standard US qwerty layout.

If you were for example looking to remap an `ü` on a german qwertz keyboard
you would specify the letter that would be there in qwerty (`[`).

This is of course also true for buttons which are in a different place.
On the german layout the `+` is reached without shift, while on US qwerty it's
on `S-=`. This means it's also not a valid keycode to specify in your `defsrc`.

### Q: How can I remap the Copilot key / other hardware macro keys?

By mapping the corresponding primary key (e.g. `f23`) and optionally
dropping modifiers with `(tap-hold-next 1 XX XX :timeout-button lmet)`.

For a detailed explanation, see [Hardware Macro Keys](hardware-macro-keys.md).

### Q: Why don't shifted symbols work (sometimes)?

A: In some environments, applications cannot process key events that are too fast.
If you notice this with `tap-macro` or shifted symbols (like `A`) you
may want to increase the value for `key-seq-delay` in `defcfg` to
something like `5`ms.
Here is the [original bug report](https://github.com/kmonad/kmonad/issues/820).

### Q: What does `Ta`, `Pa` and `Ra` stand for?

A: Those are part of a mini-language from the tutorial:

- `Px` signifies the press of the button (or keycode) `x`
- `Rx` signifies the release of `x`
- `Tx` signifies the sequential and near instantaneous press and release of `x`
- `100` signifies 100ms passing without any action

So for example when talking about buttons:

- `Tesc Pa` is a tap of `Esc` and a press of `a`
- `P@a Tb R@a` is the alias `@a` pressed around the button `b`

This language is useful since "tap" is normally a synonym for "press"
and this may lead to confusion in discussions and issues.

### Q: Why doesn't the 'Print' keycode work for my print screen button?

A: Because the keycode for "print screen" is actually 'SysReq' ("ssrq" or "sys")
for relatively interesting historical reasons. Have a look at [this
issue](https://github.com/kmonad/kmonad/issues/59) if you want more
information.

### Q: Why can't I remap the Fn key on my laptop?

A: You cannot. Many laptops have a Fn key that mimics some of the functionality
that KMonad tries to offer: it changes the mapping of certain keys, like
creating a numpad in the middle of the laptop keyboard. This remapping happens
in the hardware, before any event is ever registered with the operating system,
therefore KMonad has no way to 'get' at any of those events. This means that we
cannot remap them in any way.

### Q: Why do some key combination not work?

A: Some keyboards have a low
[rollover](https://en.wikipedia.org/wiki/Key_rollover).
It is the lowest maximum number of keys which can be pressed together and
handled correctly. Most keyboards then have to resort to blocking.
So If you have buttons which work fine individually but some special
combination does not, check whether you are affected by it.
To do this you can use an
[online rollover test](https://www.mechanical-keyboard.org/key-rollover-test/).
For correct results it is recommended to turn off KMonad
(Also note that some keys cannot be captured by a website).
Another option is to try a different keyboard.
The only other fix is circumvention.

### Q: When I run KMonad I get error `Not available under this OS`

A: This error occurs when there are OS-specific options in the used configuration
file. Usually this happens when you are on windows, try to run the tutorial
file and do not comment out or delete the Linux options in `defcfg` and
uncomment the Windows options. Nevertheless, this still can happen on other
operating systems, the error message changes slightly based on the operating
system (e.g. `Not available under this OS: LowLevelHookSource`, `Not available
under this OS: DeviceSource`), but they all start with `Not available under
this OS` and all have the same solution.

TL;DR: Make sure the options in `defcfg` are for your operating system.

### Q: Where can I find a list of keycodes which can be used in KMonad?

Start with the [keycode dictionary](https://github.com/lukelex/kmonad/wiki/Keycodes)
or check the [full list and aliases](../src/KMonad/Keyboard/Keycode.hs).

### Q: How do I provide the input and output from the command line?

A: The input / output can be assigned via the `--input` / `--output`
(or the short style `-i` / `-o`) options to override the value in the `.kbd`
config file. These options take exactly the same assignment as the `input` /
`output` statement in the `defcfg` block. For example, if we have this line
in our `.kbd` config file:

```clojure
  input  (device-file "/dev/input/by-id/my-kbd")
```
We may instead call KMonad using:

```bash
kmonad --input 'device-file "/dev/input/by-id/my-kbd"' my-kbd.kbd
```

Notice that single quotes are used to pack the `device-file` and the path into
one string, and also note that the path needs to be wrapped with double quotes.
If your shell does not support single quotes, you can also escape the double
quotes.

```bash
kmonad --input "device-file \"/dev/input/by-id/my-kbd\"" my-kbd.kbd
```
