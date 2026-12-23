<h1 align="center">
 <img alt="KMonad" title="KMonad" height="32" src="kmonad.svg"/>
</h1>

<h4 align="center">The Onion of Keyboard Management Tools, available on GNU/Linux, Windows, and MacOS!</h4>

<p align="center">
    <a href="#features">Features</a> •
    <a href="#installation">Installation</a> •
    <a href="#configuration">Configuration</a> •
    <a href="#troubleshooting">Troubleshooting</a> •
    <a href="#disclaimer">Disclaimer</a>
</p>

## Introduction

KMonad is an advanced tool that lets you infinitely customize and extend the functionalities of almost any keyboard. For a detailed list of features, see [here](#features).

If you want to get started with the latest, stable binary release, please check out the master branch, if you are interested in the latest additions and tweaks, switch on over to develop and compile your own binary.

Additionally, if you need any help or just want to say hi,
you can join our [Matrix space](https://matrix.to/#/#Kmonad:matrix.org) or
jump into our [IRC channel](https://web.libera.chat/#kmonad).
There is also a [KMonad Subreddit](https://www.reddit.com/r/Kmonad/).

## Features


KMonad offers advanced customization features such as **layers**, **multi-tap**, **tap-hold**, and much more. These features are usually available at the hardware level on the QMK-firmware enabled keyboards. However, KMonad allows you to enjoy such features in virtually any keyboard by low-level system manipulations.

For a good introduction to KMonad, have a look at [this YouTube video](https://www.youtube.com/watch?v=Dhj1eauljwU).



#### Key Customizations

KMonad lets you map any keyboard button to any keymap. Want to swap the useless **Caps Lock** key with the **Escape** key? Want to have your modifiers such as **Shift** and **Control** on your home row, without breaking your normal typing flow? Want a modifier that is combination of **Alt + Ctrl + Super + Shift**? You can do all of those and much more!

#### Layers

A layer is a set of keymaps assigned to your keyboard's buttons. You can have as many layers on top of your base layer as you want. For instance, you can have your regular QWERTY layout, a Colemak/Dvorak layout, a numbers and symbols layer, a function keys layer, a layer for mouse navigation and system controls --- all in a 60% keyboard. When a particular layer is active, any keypress is interpreted according to the layout defined in that layer. With proper configurations, you can jump to a specific layer or switch to one for the next keypress, or do various other complex manipulations.

#### Multi-Use and Multi-Tap Buttons

Multi-Use Buttons are one of the distinguishing features of KMonad. You can have a single button do different things based on whether it is pressed quickly in succession, or pressed once, or held. For example, you can configure the **Caps Lock** key to act as an **Escape** button when pressed once and released, a **Ctrl** modifier when held-down, and a button to jump to a layer when pressed twice quickly in succession. You can make the left and right **Shift** keys to act like left and right parentheses (like the Space Cadet Shift keys) when tapped once, and regular **Shift** keys when held down. The possibilities are infinite!

#### Combos

Press **J** and **K** together for **Escape**, or type them separately for their usual actions.
If `j` and `k` are in your `defsrc`, add this top-level block:

```lisp
(defcombo 40
  (j k) esc)
```

Either order works. Press the second key within 40 ms while holding the first.
See [Combos](doc/quick-reference.md#combos) for overlapping chords and layer-specific actions.

#### Autocorrect

On a US QWERTY layout, type `teh` then Space to get `the `. Tap F8
immediately to undo the correction. F9 toggles autocorrect.

```lisp
(defautocorrect "teh" "the" "recieve" "receive")
(defsrc t e h r c i v spc f8 f9)
(deflayer base t e h r c i v spc (autocorrect-undo) (autocorrect-toggle))
```

See [Autocorrect](doc/quick-reference.md#autocorrect) for dictionaries and limitations.

#### Mouse keys

Use H/J/K/L to move, U/I to scroll, and Space to click or drag.

```lisp
(defsrc h j k l u i spc)
(deflayer base
  (mouse-move left) (mouse-move down) (mouse-move up) (mouse-move right)
  (mouse-scroll up) (mouse-scroll down) (mouse-button left))
```

See [Mouse keys](doc/quick-reference.md#mouse-keys) for speed and platform details.

#### Dynamic macros

Tap A to record, type J and K, then tap S to stop. Tap D to replay J and K.

```lisp
(defsrc a s d j k)
(deflayer base (macro-record 1) (macro-stop) (macro-play 1) j k)
```

See [Dynamic macros](doc/quick-reference.md#dynamic-macros) for timing and limits.

#### One-shot modifiers and layers

Tap A then J for Shift+J, or tap S then J for Left. Tap A and S before
J to send Shift+Left. Hold either binding to use it for several keys.

```lisp
(defsrc a s d j)
(deflayer base (one-shot-mod lsft) (one-shot-layer nav) (one-shot-cancel) j)
(deflayer nav  _ _ _ left)
```

Double tap to lock, tap again to unlock, or press D to clear both.
See [One-shots](doc/quick-reference.md#one-shots) for timing and stacking.

#### Layer Lock

Hold A for navigation, tap S to lock it, then release A. J stays Left
until you tap S again. D toggles the same lock directly from the base.

```lisp
(defsrc a s d j)
(deflayer base (layer-toggle nav) (layer-lock) (layer-lock nav) j)
(deflayer nav  _ _ _ left)
```

See [Layer Lock](doc/quick-reference.md#layer-lock) for interactions with held layers.

#### Tri-layer

Hold A or S to turn J into Left or Right. Hold both to get Home.

```lisp
(defsrc a s j)
(deftri lower raise adjust)
(deflayer base (layer-toggle lower) (layer-toggle raise) j)
(deflayer lower  _ _ left)
(deflayer raise  _ _ right)
(deflayer adjust _ _ home)
```

See [Tri-layer](doc/quick-reference.md#tri-layer) for priorities and chaining.

#### Leader Key

Tap Space, then W and Q to type `:wq` followed by Enter, or tap Space
then H to send Home. This example dedicates Space to Leader.

```lisp
(defsrc spc w q h)
(defalias lead (leader 500 (w q) (tap-macro : w q ret) (h) home))
(deflayer base @lead w q h)
```

See [Leader Key](doc/quick-reference.md#leader-key) for prefix and timeout rules.

#### Retro Tapping

Hold A for Ctrl, then press J for Ctrl+J. Release A without pressing
another key to type `a`, even after the timeout.

```lisp
(defsrc a j)
(deflayer base (retro-tap 200 a lctl) j)
```

See [Retro Tapping](doc/quick-reference.md#retro-tapping) for release behavior.

#### Quick Tap

Tap A for Backspace, then press A again within 150 ms and hold it to
repeat Backspace. On a fresh press, holding A for 200 ms gives you Ctrl.

```lisp
(defsrc a j)
(deflayer base (quick-tap 150 200 bspc lctl) j)
```

See [Quick Tap](doc/quick-reference.md#quick-tap) for timing rules.

#### Auto Shift

Tap A for `a`, or hold it for 175 ms for `A`. The same rule works for
digits and punctuation using your operating system's keyboard layout.

```lisp
(defsrc a 1 /)
(deflayer base (auto-shift 175 a) (auto-shift 175 1) (auto-shift 175 /))
```

See [Auto Shift](doc/quick-reference.md#auto-shift) for rolls and shortcuts.

#### Flow Tap

Tap A immediately during fast typing. After a pause, A can act as Ctrl:

```lisp
(defsrc a s j)
(deflayer base (flow-tap 150 (tap-hold-next-press 200 a lctl)) s j)
```

See [Flow Tap](doc/quick-reference.md#flow-tap) for timing and shortcut rules.

#### Chordal Hold

Use a home-row key as a modifier without turning quick same-hand rolls
into shortcuts. With these bindings, rolling A into S types `as`, while
holding A and pressing J sends Ctrl+J:

```lisp
(defsrc a s j)
(defhands (left a s) (right j))
(deflayer base (chordal-hold 200 a lctl) s j)
```

See [Chordal Hold](doc/quick-reference.md#chordal-hold) for timeout and hand assignment rules.

#### Key Overrides

Use Shift+Backspace for Delete while keeping Backspace on its own:

```lisp
(defoverride (shift bspc) del)
```

Either Shift works. See [Key Overrides](doc/quick-reference.md#key-overrides)
for layer-specific rules and replacement shortcuts.

#### Caps Word

Map a button to `(caps-word)` and tap it before typing an identifier.
On a US keyboard, `foo-bar2` becomes `FOO_BAR2`. Space ends the word.
See [Caps Word](doc/quick-reference.md#capitalizing-one-word-with-caps-word)
for timeout settings.

#### Command Buttons

With Command Buttons you can trigger shell commands with a tap of any button.

#### And More!

There are many more exciting features of KMonad that you can find in the [configuration tutorial](keymap/tutorial.kbd).


## Installation
For more information on how to install KMonad, please refer to:
- [installation](doc/installation.md)

## Configuration

For information on how to configure KMonad, please refer you to:
- [the configuration tutorial](keymap/tutorial.kbd)
- [quick reference](doc/quick-reference.md)
- [user configurations](https://github.com/kmonad/kmonad-contrib)

Want to add your own keyboard configuration to [kmonad-contrib]? Just
fork the repository, create a new subdirectory using your GitHub
username and submit a pull request!

[kmonad-contrib]: https://github.com/kmonad/kmonad-contrib

### Editor Support for the Configuration Language
- [Emacs](https://github.com/kmonad/kbd-mode)
- [Vim](https://github.com/kmonad/kmonad-vim)
- [VSCode](https://github.com/canadaduane/vscode-kmonad)

### Startup
- There are startup scripts available for different init systems in [`startup/`](startup/).
- A [GNOME Shell extension](https://extensions.gnome.org/extension/6069/kmonad-toggle/)
  is available.

## Troubleshooting
For several commonly asked questions regarding various configuration issues, please see:
- [the FAQ](doc/faq.md)

## Disclaimer
The core maintainer is currently chronically ill with debilitating autoimmune
symptoms. They come and go, but when they are there they very much get in the
way of concentrated work. It is very much his intent to keep working on KMonad
until it is very, very good. But please be aware that he might be gone for weeks
on end, not out of a lack of interest, but out of a lack of capacity. You are
always free to reach out to him by email.
