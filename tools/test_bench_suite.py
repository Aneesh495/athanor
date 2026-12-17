"""Check completeness of the benchmark report, not just the child exit code."""
from pathlib import Path
import os
import subprocess
import sys
from tempfile import TemporaryDirectory
import unittest

BENCH = Path(__file__).with_name("bench_suite.py").resolve()


class BenchRunnerTests(unittest.TestCase):
    def test_missing_lisp_measurement_cannot_succeed(self):
        with TemporaryDirectory() as folder:
            stub = Path(folder) / "sbcl-empty"
            stub.write_text("#!/bin/sh\nprintf 'worker initialized\\n'\n", encoding="utf-8")
            stub.chmod(0o700)
            result = subprocess.run(
                [sys.executable, str(BENCH)], cwd=folder,
                env={**os.environ, "SBCL": str(stub)}, text=True, capture_output=True, timeout=15,
            )
            self.assertNotEqual(result.returncode, 0, result.stdout)
            self.assertIn("did not report a measurement", result.stderr)
            self.assertIn("Pythagorean Trigonometric Identity", result.stderr)
            self.assertNotIn("Benchmarking Native", result.stdout)


if __name__ == "__main__":
    unittest.main()
