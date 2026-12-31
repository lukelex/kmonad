import os
from pathlib import Path
import selectors
import subprocess
import sys
import unittest

import focus


class ReporterTest(unittest.TestCase):
    def test_title_priority_and_fallback(self):
        window = {"focused": True, "name": "Docs — tab", "app_id": "browser"}
        tree = {"floating_nodes": [window]}
        rules = [("browser", "Docs*", "reading"), ("browser", "*", "other")]
        self.assertEqual(focus.focused(tree, rules), "reading")
        self.assertEqual(focus.focused(tree), "browser")
        self.assertEqual(focus.command("browser\nreload"), "focus")

    def test_mouse_timeout(self):
        wheel = focus.EVENT.pack(0, 0, 2, 8, 1)
        self.assertFalse(focus.moved(wheel))
        args = [sys.executable, str(Path(focus.__file__)), "--no-focus",
                "--mouse", "/dev/stdin", "pointer", "--timeout", "50"]
        with subprocess.Popen(args, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                              bufsize=0) as proc, selectors.DefaultSelector() as poll:
            poll.register(proc.stdout, selectors.EVENT_READ)
            proc.stdin.write(wheel + focus.EVENT.pack(0, 0, 2, 0, -5))
            for expected in (b"mouse pointer\n", b"mouse\n"):
                self.assertTrue(poll.select(2))
                self.assertEqual(proc.stdout.readline(), expected)
            proc.stdin.close()
            self.assertEqual(proc.wait(timeout=2), 0)
