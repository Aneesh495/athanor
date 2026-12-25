"""Check completeness of the benchmark report, not just the child exit code."""
from pathlib import Path
import os
import subprocess
import sys
from tempfile import TemporaryDirectory
import unittest

BENCH = Path(__file__).with_name("bench_suite.py").resolve()


class BenchRunnerTests(unittest.TestCase):
    def test_native_benchmark_needs_a_nonempty_result(self):
        from subprocess import CompletedProcess
        from unittest.mock import patch
        from bench_suite import benchmark_c_simd

        for transcript in ("worker initialized\n", "[Athanor SIMD C Benchmark]   \n"):
            with self.subTest(transcript=transcript), patch(
                "bench_suite.subprocess.run",
                side_effect=[CompletedProcess([], 0), CompletedProcess([], 0, transcript, "")],
            ):
                with self.assertRaisesRegex(SystemExit, "native worker did not report a measurement"):
                    benchmark_c_simd()

    def test_malformed_lisp_measurements_fail(self):
        from unittest.mock import patch
        from bench_suite import benchmark_saturation

        for result in ("abc|2|4->1|1.0", "1|2|4->1|NaN",
                       "1|2|4->1|-0.5", "1|2|x->1|0.2"):
            with self.subTest(result=result), patch("bench_suite.run_lisp_eval", return_value=result):
                with self.assertRaisesRegex(SystemExit, "invalid measurement"):
                    benchmark_saturation()

    def test_valid_zero_duration_measurement(self):
        from unittest.mock import patch
        from bench_suite import benchmark_saturation

        with patch("bench_suite.run_lisp_eval", return_value="12|4|6->2|0.00"):
            benchmark_saturation()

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


class NativeMeasurementTests(unittest.TestCase):
    def test_native_requires_both_finite_consistent_measurements(self):
        from subprocess import CompletedProcess
        from unittest.mock import patch
        from bench_suite import benchmark_c_simd
        dot = "[Athanor SIMD C Benchmark] Dot product (N=10): 0.000 ms (2.00 GFLOPS, checksum=1.0)"
        add = "[Athanor SIMD C Benchmark] Vector add (N=10): 1.000 ms (1.00 GB/s throughput)"
        for transcript in (dot, add, dot+"\n"+dot, dot+"\n"+add.replace("N=10","N=11"),
                           dot+"\n"+add.replace("1.00 GB/s","nan GB/s"),
                           dot.replace("checksum=1.0","checksum=inf")+"\n"+add,
                           dot+"\n"+add.replace("1.00 GB/s","-1.00 GB/s")):
            with self.subTest(transcript=transcript), patch(
                "bench_suite.subprocess.run",
                side_effect=[CompletedProcess([],0),CompletedProcess([],0,transcript,"")],
            ), self.assertRaisesRegex(SystemExit,"invalid or incomplete native measurement"):
                benchmark_c_simd()
        with patch("bench_suite.subprocess.run",
                   side_effect=[CompletedProcess([],0),CompletedProcess([],0,dot+"\n"+add,"")]):
            benchmark_c_simd()


if __name__ == "__main__":
    unittest.main()
