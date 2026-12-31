# Desktop panel status (unreleased)

Start KMonad with `--status-json` to send one UTF-8 JSON object per line to
standard output. Use this flag on the process that owns the keyboard. Starting
a second instance can fail because the first one already has the device.

For example, this prints the highest-priority layer and a recording indicator
for a panel that reads plain text:

```sh
kmonad --status-json layout.kbd |
  jq --unbuffered -r '(.layers[0] // .base) + (if .recording then " REC" else "" end)'
```

With `nav` locked over `base`, a snapshot looks like this:

```json
{"base":"base","layers":["nav"],"lockedLayers":["nav"],"keyLock":"off","recording":false,"termOffset":0}
```

- `base` is the fallback layer. `layers` lists overlays in lookup order,
  including derived and one-shot layers.
- `lockedLayers` lists locked overlays, including double-tapped one-shots.
- `keyLock` is `off`, `armed` (waiting for a key), or `locked`.
- `recording` is true while a dynamic macro is being recorded.
- `termOffset` is the current tapping-term adjustment in milliseconds.

The stream includes layer names. It omits key identities and macro contents.
Treat names as plain text if your panel supports markup.

KMonad sends the first sample and then changes only. It samples every 100 ms
on a separate thread. Brief transitions may be missed, and changes during a
sample can appear across successive lines. A slow reader can delay updates.
Closing the pipe stops reporting; KMonad continues processing keys.

With this flag, logs and the standard output of shell command buttons go to
standard error. `--dry-run` does not start the stream.

When using [local control](runtime.md) at the same time, filter out command
replies with `jq --unbuffered 'select(has("ok") | not)'`.
