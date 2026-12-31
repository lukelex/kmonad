# Runtime controls (unreleased)

Start the process that owns the keyboard with `--control`. A local program can
write one UTF-8 command per line to its standard input and read JSON replies
from standard output. For example, with a layout that defines `nav`:

```sh
printf 'status\ntoggle-lock nav\n' | kmonad --control layout.kbd
```

KMonad keeps running after the pipe closes. Use a long-lived pipe to send
further commands. For example, a Python supervisor can reload after it has
finished writing a new layout:

```python
import json
import subprocess

keyboard = subprocess.Popen(
    ["kmonad", "--control", "layout.kbd"],
    stdin=subprocess.PIPE, stdout=subprocess.PIPE, encoding="utf-8",
)

def request(line):
    keyboard.stdin.write(line + "\n")
    keyboard.stdin.flush()
    return json.loads(keyboard.stdout.readline())

print(request("reload"))
```

Only give trusted programs access to this pipe and the layout file. In
particular, a layout with `allow-cmd` can run commands. The protocol opens no
network port. Keep reading replies: a full output pipe delays subsequent
commands while typing continues. Logs go to standard error. Shell command
buttons and Linux `uinput-sink` startup commands have no access to the
control input and send their output to standard error.

## Commands

| Line | Effect |
| --- | --- |
| `status` | Read the current [keyboard status](panel-status.md). |
| `base qwerty` | Change the fallback layer. Keep overlays in place. |
| `toggle-lock nav` | Toggle an explicit layer lock, just like a layer-lock binding. |
| `term -15` | Set the tapping-term offset in milliseconds, from −60000 to 60000. `term 0` resets it. |
| `reload` | Re-read the original configuration file. |
| `focus code` | Use the overlay assigned to `code`. |
| `focus` | Clear the application overlay. |

Each command receives one reply in order. Success includes the current
snapshot under `status`, for example:

```json
{"ok":true,"status":{"base":"qwerty","layers":[],"lockedLayers":[],"keyLock":"off","recording":false,"termOffset":-15}}
```

On rejection the reply is `{"ok":false}` and the log explains why. With
`--status-json` enabled as well, unsolicited panel snapshots can appear
between replies. Only replies have an `ok` field.

## Reload while typing

Change a binding in `deflayer`, save the file and send `reload`. For example,
hold a key mapped to `x`, replace that binding with `y` and reload. Releasing
the key still releases `x`. The next press produces `y`. The current base,
locks, focus and pending release actions survive the change. An invalid
configuration leaves the previous bindings in use.

Reload supports changing existing layers and, in layouts without combos,
aliases. Keep the same layer names and first layer. Restart for changes to
other declarations, external dictionaries, or features that need additional
startup resources, such as the first mouse binding. With combos, restart for
alias changes because combo actions also use those aliases.

## Follow the focused application

On Sway or i3, run the included Python 3 helper in the desktop session:

```sh
python3 startup/focus.py |
  kmonad --control --app-layer code=editor --app-layer firefox=browser layout.kbd
```

The helper uses `swaymsg` or `i3-msg` to read the focused window's app ID
or X11 class. Use the exact, case-sensitive values reported on your desktop.
Replace `editor` and `browser` with layers in your layout. Other desktop
integrations can send the same `focus APP` lines. Window identities are
application-provided hints; avoid using them as a security check.

One-shots and manually activated layers have priority over the application
overlay. Transparent keys fall through to the base. Unmatched applications
and a disconnected reporter clear the overlay. Focus changes preserve the
original release action of a held key.

## Remember preferences

```sh
kmonad --state-file "$HOME/.config/kmonad/keyboard.state" layout.kbd
```

Use a separate file per process in an existing private directory. KMonad
restores the base layer and tapping-term offset, including changes made by
keyboard bindings. It checks for changes every 250 ms and writes the file
atomically. A sudden shutdown can lose recent changes. Temporary layers,
locks, focus and recordings stay in memory.

If the saved base disappears, KMonad uses the layout's first layer. Invalid
state files prevent startup so that unrelated data is preserved. Remove the
file while KMonad is stopped to reset preferences. `--dry-run` validates the
layout and application rules without opening devices or the state file.
