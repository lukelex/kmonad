# Windows: device-specific suppression feasibility

**Decision:** no exact selector for the existing Windows backend. A user-mode
broker combining the hook and Raw Input would still lack the information
needed to decide which physical packet to suppress.

`Args/Parser.hs` and the Windows `pickInput` / `pickOutput` in `Args/Joiner.hs`
pair `(low-level-hook)` with `(send-event-sink)`. In `c_src/keyio_win.c`,
`keyHandler` passes injected input onward, writes the virtual key and action
to a pipe, then returns 1 to suppress the event. `sendKey` uses `SendInput`.
The loss of physical origin happens **before** the pipe:

- [`KBDLLHOOKSTRUCT`](https://learn.microsoft.com/en-us/windows/win32/api/winuser/ns-winuser-kbdllhookstruct)
  supplies virtual key, scan code, flags, time and extra info, no device handle.
  The [hook](https://learn.microsoft.com/en-us/windows/win32/winmsg/lowlevelkeyboardproc)
  must decide whether to forward the event before returning.
- [`RAWINPUTHEADER.hDevice`](https://learn.microsoft.com/en-us/windows/win32/api/winuser/ns-winuser-rawinputheader)
  identifies a device, but [`RIDEV_NOLEGACY`](https://learn.microsoft.com/en-us/windows/win32/api/winuser/ns-winuser-rawinputdevice)
  affects the registering application. It cannot suppress a selected device
  in other applications. Two A presses from identical keyboards can produce
  identical hook records. Timestamp matching, FIFO pairing, and swallowing
  everything then reinjecting the remainder all fail the untouched-input test.

## Smallest next experiment

Use a disposable Windows test machine with an independent recovery console and
a test-signed, device-specific KMDF keyboard filter on **one** USB keyboard.
The [keyboard filter callback](https://learn.microsoft.com/en-us/windows-hardware/drivers/ddi/kbdmou/nc-kbdmou-pservice_callback_routine)
can filter packets before they enter the class queue. The WDK Kbfiltr sample
targets PS/2; its installation package is not a USB solution. Verify the actual
stack and device instance on the test machine. No global hook during this test.

1. Compare pass-through against a baseline in a normal foreground application
   and a Raw Input observer. Hold A on both identical units, alternate release
   order, and repeat with Shift. Record make/break/repeat **counts** by test
   device, not general keystrokes.
2. With one short exclusive test lease, consume only A on that instance.
   Prove zero selected A events in both observers, exactly the baseline from
   the other unit, and one selected stream at the test client. Repeat after
   swapping the devices. Verify packet consumption under partial reads.
3. Kill and stall the client, unplug a held key, change ports, lock/unlock,
   switch users, suspend/resume and remove the filter. Verify pass-through
   returns without a reboot after lease loss, no orphaned key state, no
   reassignment and no effect on the other keyboard. Repeat with two leases
   and distinct outputs, including concurrent modifiers.

No Windows hardware or driver tests have run. Record OS build, driver version,
device stacks, signing mode, Secure Boot and Memory Integrity settings and
counts before implementing a public selector.

## Ownership and deployment choices

| Approach | Ownership and failure | Deployment and compatibility |
| --- | --- | --- |
| Hook or Raw Input broker | Session-wide; cannot prove selective suppression even with one owner | No kernel install; insufficient |
| Existing third-party filter | Must prove exclusive claims, stable instance binding, queue overflow and process-death recovery; reject transient device indices | Audit license, signature, support for current Windows builds, HVCI, Secure Boot, upgrade and removal before adoption |
| Device filter plus restricted service | One lease per PnP instance and connection generation; driver defaults to pass-through on close, timeout, overflow, power transition or removal | Administrator installs signed INF/catalog and service; validate each supported USB/Bluetooth stack, filter ordering and rollback. Reboot may be required |

Prefer the third option if no existing driver passes the experiment. Restrict
driver access to the service. Authenticate the active interactive session;
revoke on lock or session change. Keep mappings and commands unprivileged.
Allocate a bounded queue per device, never wait for user space in the callback,
and forward unclaimed packets unchanged. Track make/break ownership through
lease transitions. Reject ambiguous, stale and busy targets. Never silently
switch to global mode. A broker must track held outputs per lease, releasing
only the last owner's modifier on disconnect. Verify that injected output
cannot return through the filter; exclude virtual outputs from enumeration.
Test UIPI and secure-desktop boundaries explicitly. For removal, drain leases,
restore pass-through, remove only this filter's registration and service,
restart affected devices as needed, then verify input after reboot. Keep a
tested offline rollback procedure before any deployment beyond the lab.
