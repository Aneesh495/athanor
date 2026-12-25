#!/usr/bin/env python3
"""
bench_suite.py - High-Performance Benchmarking Suite for Athanor

Measures:
  1. Equality saturation throughput across polynomial, trigonometric, and bitwise terms.
  2. AST simplification reduction ratio (initial AST size vs saturated AST size).
  3. Latency comparison and speedup telemetry.
  4. Native C SIMD execution speed and memory bandwidth.
"""

import os
import math
import re
import sys
import time
import subprocess
from pathlib import Path

ROOT_DIR = Path(__file__).resolve().parent.parent

def run_lisp_eval(form):
    cmd = [
        os.environ.get("SBCL", "sbcl"),
        "--noinform",
        "--non-interactive",
        "--eval", '(load "src/cli/loader.lisp")',
        "--eval", f"(let ((val {form})) (format t \"__BENCH_RESULT__: ~A~%\" val))"
    ]
    proc = subprocess.run(cmd, cwd=ROOT_DIR, capture_output=True, text=True, check=True)
    for line in proc.stdout.splitlines():
        if line.startswith("__BENCH_RESULT__:"):
            return line.replace("__BENCH_RESULT__:", "").strip()
    return None

def benchmark_saturation():
    print("=" * 76)
    print(" Benchmarking Equality Saturation & AST Extraction Telemetry")
    print("=" * 76)

    cases = [
        ("Pythagorean Trigonometric Identity",
         "(+ (expt (sin x) 2) (expt (cos x) 2))"),
        ("Multi-step Bitwise Strength Reduction",
         "(+ (* x 16) (* y 8))"),
        ("Rational Polynomial Zero Cancellation",
         "(* (+ a (- a)) (* b 1))"),
        ("Tensor Contraction GEMM Fusion",
         "(+ (matmul w x) b)"),
        ("Accurate Logarithmic Expansion",
         "(log (+ 1 (expm1 z)))"),
    ]

    print(f"{'Benchmark Target':<42} | {'Init':<5} | {'Opt':<5} | {'Reduction':<10} | {'Time (ms)':<9}")
    print("-" * 76)

    for name, expr_str in cases:
        lisp_bench = f"""
        (labels ((count-ast (x) (if (consp x) (1+ (reduce #'+ (mapcar #'count-ast (cdr x)))) 1)))
          (let* ((master (athanor:combined-standard-theory))
                 (expr '{expr_str})
                 (t0 (get-internal-real-time)))
            (multiple-value-bind (opt rep)
                (athanor:saturate-expr expr master :cost-model :latency)
              (let* ((t1 (get-internal-real-time))
                     (ms (* 1000.0 (/ (- t1 t0) (float internal-time-units-per-second 1.0))))
                     (init-sz (count-ast expr))
                     (opt-sz (count-ast opt)))
                (format nil "~D|~D|~D->~D|~,2F"
                        (athanor:saturation-report-nodes rep)
                        (athanor:saturation-report-classes rep)
                        init-sz opt-sz
                        ms)))))
        """
        raw_res = run_lisp_eval(lisp_bench)
        if not raw_res:
            raise SystemExit(f"{name}: Lisp worker did not report a measurement")
        clean = raw_res.strip('"')
        parts = clean.split("|")
        if len(parts) != 4 or not all(part.strip() for part in parts):
            raise SystemExit(f"{name}: Lisp worker returned an invalid measurement")
        nodes, classes, red, ms = parts
        try:
            valid = (re.fullmatch(r"[0-9]+", nodes) is not None
                     and re.fullmatch(r"[0-9]+", classes) is not None
                     and re.fullmatch(r"[0-9]+->[0-9]+", red) is not None
                     and math.isfinite(float(ms)) and float(ms) >= 0)
        except ValueError:
            valid = False
        if not valid:
            raise SystemExit(f"{name}: Lisp worker returned an invalid measurement")
        print(f"{name:<42} | {nodes:<5} | {classes:<5} | {red:<10} | {ms:<9}")

    print("-" * 76)
    print()

def benchmark_c_simd():
    print("=" * 76)
    print(" Benchmarking Native ARM NEON / AVX SIMD Acceleration Engine")
    print("=" * 76)

    c_dir = ROOT_DIR / "c"
    subprocess.run(["make", "all"], cwd=c_dir, capture_output=True, check=True)
    bench_bin = c_dir / "bench"

    proc = subprocess.run([str(bench_bin)], cwd=c_dir, capture_output=True, text=True, check=True)
    marker = "[Athanor SIMD C Benchmark]"
    measurements = [line[len(marker):].strip() for line in proc.stdout.splitlines()
                    if line.startswith(marker) and line[len(marker):].strip()]
    if not measurements:
        raise SystemExit("Athanor native worker did not report a measurement")
    # The native program reports two distinct workloads with the same N.
    # A partial or nonfinite transcript cannot substantiate throughput.
    patterns = {
        "dot": r"Dot product \(N=([0-9]+)\): (\S+) ms \((\S+) GFLOPS, checksum=(\S+)\)",
        "add": r"Vector add \(N=([0-9]+)\): (\S+) ms \((\S+) GB/s throughput\)",
    }
    parsed = {}
    for measurement in measurements:
        for name, pattern in patterns.items():
            match = re.fullmatch(pattern, measurement)
            if match:
                try:
                    n = int(match.group(1))
                    elapsed, rate, *checksum = map(float, match.groups()[1:])
                    if (name in parsed or n <= 0 or not math.isfinite(elapsed) or elapsed < 0
                            or not math.isfinite(rate) or rate <= 0
                            or any(not math.isfinite(value) for value in checksum)):
                        raise ValueError("invalid numeric measurement")
                    parsed[name] = n
                except ValueError:
                    raise SystemExit("invalid or incomplete native measurement") from None
                break
        else:
            raise SystemExit("invalid or incomplete native measurement")
    if set(parsed) != set(patterns) or parsed["dot"] != parsed["add"]:
        raise SystemExit("invalid or incomplete native measurement")
    for measurement in measurements:
        print(f"  * {measurement}")
    print("=" * 76)

def main():
    benchmark_saturation()
    benchmark_c_simd()

if __name__ == "__main__":
    main()
