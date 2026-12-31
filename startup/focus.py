#!/usr/bin/env python3
"""Send focus commands to KMonad from Sway or i3."""

import argparse
import fnmatch
import json
import os
import selectors
import struct
import subprocess
import sys
import time
from contextlib import ExitStack


def focused(node, rules=()):
    if node.get("focused"):
        app = node.get("app_id") or (node.get("window_properties") or {}).get("class") or ""
        for source, pattern, target in rules:
            if source == app and fnmatch.fnmatchcase(node.get("name") or "", pattern):
                return target
        return app
    for child in node.get("nodes", []) + node.get("floating_nodes", []):
        result = focused(child, rules)
        if result is not None:
            return result
    return None


def command(app):
    # Window metadata is untrusted. Never let an application inject commands.
    if not app or not app.isprintable():
        return "focus"
    return "focus " + app


EVENT = struct.Struct("@llHHi")


def moved(data):
    return any(kind == 2 and axis in (0, 1) and value
               for _, _, kind, axis, value in EVENT.iter_unpack(data))


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--title", nargs=3, action="append", default=[],
                        metavar=("APP", "GLOB", "ALIAS"))
    parser.add_argument("--mouse", nargs=2, metavar=("EVENT_DEVICE", "LAYER"))
    parser.add_argument("--timeout", type=int, default=800, help="mouse idle milliseconds")
    parser.add_argument("--no-focus", action="store_true")
    options = parser.parse_args()
    if options.timeout < 1 or (options.no_focus and not options.mouse):
        parser.error("provide a positive timeout and at least one input")
    if options.mouse and not options.mouse[1].isprintable():
        parser.error("invalid layer")
    tool = "swaymsg" if os.environ.get("SWAYSOCK") else "i3-msg"
    args = [tool, "-r", "-m", "-t", "subscribe", '["window","workspace"]']
    with ExitStack() as stack:
        poll = stack.enter_context(selectors.DefaultSelector())
        if options.mouse:
            device, layer = options.mouse
            mouse = stack.enter_context(open(device, "rb", buffering=0))
            poll.register(mouse, selectors.EVENT_READ, "mouse")
        if not options.no_focus:
            events = stack.enter_context(subprocess.Popen(args, stdout=subprocess.PIPE))
            stack.callback(events.terminate)
            poll.register(events.stdout, selectors.EVENT_READ, "focus")
        deadline = previous = None
        last_motion = float("-inf")
        refresh = not options.no_focus
        try:
            while True:
                if refresh:
                    tree = subprocess.check_output([tool, "-r", "-t", "get_tree"])
                    line = command(focused(json.loads(tree), options.title))
                    if line != previous:
                        print(line, flush=True)
                        previous = line
                    refresh = False
                if deadline is not None and time.monotonic() >= deadline:
                    print("mouse", flush=True)
                    deadline = None
                wait = None if deadline is None else max(0, deadline - time.monotonic())
                for key, _ in poll.select(wait):
                    data = os.read(key.fd, EVENT.size * 128)
                    if not data:
                        return
                    if key.data == "focus":
                        refresh = True
                    elif moved(data):
                        now = time.monotonic()
                        if deadline is None or now - last_motion >= .05:
                            print("mouse " + layer, flush=True)
                            last_motion = now
                        deadline = now + options.timeout / 1000
        finally:
            if options.mouse:
                print("mouse", flush=True)
            print("focus", flush=True)


if __name__ == "__main__":
    try:
        main()
    except BrokenPipeError:
        sys.exit(0)
