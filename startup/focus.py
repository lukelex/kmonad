#!/usr/bin/env python3
"""Send focus commands to KMonad from Sway or i3."""

import json
import os
import subprocess
import sys


def focused(node):
    if node.get("focused"):
        return node.get("app_id") or (node.get("window_properties") or {}).get("class") or ""
    for child in node.get("nodes", []) + node.get("floating_nodes", []):
        result = focused(child)
        if result is not None:
            return result
    return None


def command(app):
    # Window metadata is untrusted. Never let an application inject commands.
    if not app or not app.isprintable():
        return "focus"
    return "focus " + app


def main():
    tool = "swaymsg" if os.environ.get("SWAYSOCK") else "i3-msg"
    args = [tool, "-r", "-m", "-t", "subscribe", '["window","workspace"]']
    with subprocess.Popen(args, stdout=subprocess.PIPE) as events:
        try:
            previous = None
            while True:
                tree = subprocess.check_output([tool, "-r", "-t", "get_tree"])
                line = command(focused(json.loads(tree)))
                if line != previous:
                    print(line, flush=True)
                    previous = line
                if not events.stdout.readline():
                    break
        finally:
            if events.poll() is None:
                events.terminate()
            print("focus", flush=True)


if __name__ == "__main__":
    try:
        main()
    except BrokenPipeError:
        sys.exit(0)
