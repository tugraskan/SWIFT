#!/usr/bin/env python3
"""Strict SWIFT regression check for small fixtures.

Layout of a fixture directory <case>:
  <case>/input/          model inputs only (copied to a fresh run directory)
  <case>/ref/            reference outputs written by the baseline executable
  <case>/testfiles.txt   output files compared line by line (one per line)
  <case>/expect.txt      optional independent checks (see below)

The check fails when the model exits non-zero, success.fin is missing, the set
of produced files differs from ref/manifest.txt, a compared file differs in
line count, text tokens or token count, a number is not finite, or a number
differs by more than abserr + relerr * |ref|.  Lines containing the run banner
("MODULAR") are skipped because they hold the build date and tag.

expect.txt lines:  <file> <line-key> <field-index> <value> <relerr>
Field indices count whitespace-separated tokens (0-based) on the first line
that has <line-key> as a whole token and enough fields.

Usage:
  regress.py check <exe> <case_dir> <run_dir> [--abserr A] [--relerr R]
  regress.py bless <exe> <case_dir> <run_dir>   # (re)write ref/ from a run
"""
import argparse
import math
import os
import shutil
import subprocess
import sys


def run_model(exe, case_dir, run_dir):
    if os.name == "nt" and not exe.lower().endswith(".exe"):
        exe += ".exe"
    if not os.path.isfile(exe):
        raise SystemExit(f"model not found: {exe}")
    if os.path.isdir(run_dir):
        shutil.rmtree(run_dir)
    shutil.copytree(os.path.join(case_dir, "input"), run_dir)
    inputs = set(os.listdir(run_dir))
    proc = subprocess.run([exe], cwd=run_dir, stdout=subprocess.PIPE,
                          stderr=subprocess.STDOUT, text=True)
    sys.stdout.write(proc.stdout)
    produced = sorted(set(os.listdir(run_dir)) - inputs)
    return proc.returncode, produced


def to_float(tok):
    try:
        return float(tok)
    except ValueError:
        return None


def compare_file(ref, new, aerr, rerr):
    errs = []
    with open(ref) as f:
        rl = f.read().splitlines()
    with open(new) as f:
        nl = f.read().splitlines()
    if len(rl) != len(nl):
        errs.append(f"line count {len(nl)} != ref {len(rl)}")
    for i, (a, b) in enumerate(zip(rl, nl), start=1):
        if "MODULAR" in a and "MODULAR" in b:
            continue
        ta, tb = a.split(), b.split()
        if len(ta) != len(tb):
            errs.append(f"line {i}: {len(tb)} tokens != ref {len(ta)}")
            continue
        for j, (x, y) in enumerate(zip(ta, tb)):
            fx, fy = to_float(x), to_float(y)
            if fx is None or fy is None:
                if x != y:
                    errs.append(f"line {i} field {j}: '{y}' != ref '{x}'")
                continue
            if not math.isfinite(fx) or not math.isfinite(fy):
                errs.append(f"line {i} field {j}: non-finite value (actual {y}, reference {x})")
                continue
            try:
                ref_integer, new_integer = int(x), int(y)
            except ValueError:
                differs = abs(fx - fy) > aerr + rerr * abs(fx)
            else:
                differs = ref_integer != new_integer
            if differs:
                errs.append(f"line {i} field {j}: {y} != ref {x}")
    return errs


def read_list(path):
    if not os.path.isfile(path):
        return []
    with open(path) as f:
        return [ln.strip() for ln in f
                if ln.strip() and not ln.strip().startswith("#")]


def check_expect(case_dir, run_dir):
    errs = []
    for ln in read_list(os.path.join(case_dir, "expect.txt")):
        fname, key, idx, val, tol = ln.split()
        idx, val, tol = int(idx), float(val), float(tol)
        found = False
        with open(os.path.join(run_dir, fname)) as f:
            for line in f:
                toks = line.split()
                if key in toks and len(toks) > idx:
                    found = True
                    got = to_float(toks[idx])
                    if got is None or not math.isfinite(got) or abs(got - val) > tol * abs(val):
                        errs.append(f"expect {fname} '{key}' [{idx}]: {got} != {val}")
                    break
        if not found:
            errs.append(f"expect {fname}: no line containing '{key}'")
    return errs


def main():
    p = argparse.ArgumentParser("regress")
    p.add_argument("mode", choices=["check", "bless"])
    p.add_argument("exe")
    p.add_argument("case_dir")
    p.add_argument("run_dir")
    p.add_argument("--abserr", type=float, default=1e-9)
    p.add_argument("--relerr", type=float, default=1e-6)
    p.add_argument("--ref", default=None,
                   help="reference directory (default: <case_dir>/ref)")
    a = p.parse_args()

    rc, produced = run_model(a.exe, a.case_dir, a.run_dir)
    errs = []
    if rc != 0:
        errs.append(f"model exit code {rc}")
    if not os.path.isfile(os.path.join(a.run_dir, "success.fin")):
        errs.append("success.fin missing")

    ref_dir = a.ref or os.path.join(a.case_dir, "ref")
    files = read_list(os.path.join(a.case_dir, "testfiles.txt"))

    if a.mode == "bless":
        if errs:
            raise SystemExit("cannot bless a failed run: " + "; ".join(errs))
        os.makedirs(ref_dir, exist_ok=True)
        for fn in files:
            shutil.copy2(os.path.join(a.run_dir, fn), os.path.join(ref_dir, fn))
        with open(os.path.join(ref_dir, "manifest.txt"), "w") as f:
            f.write("\n".join(produced) + "\n")
        print(f"blessed {len(files)} files into {ref_dir}")
        return 0

    manifest = read_list(os.path.join(ref_dir, "manifest.txt"))
    if manifest and sorted(manifest) != produced:
        errs.append(f"produced files differ: missing {sorted(set(manifest) - set(produced))}, "
                    f"extra {sorted(set(produced) - set(manifest))}")
    for fn in files:
        new = os.path.join(a.run_dir, fn)
        if not os.path.isfile(new):
            errs.append(f"{fn}: not produced")
            continue
        errs += [f"{fn}: {e}" for e in compare_file(os.path.join(ref_dir, fn), new,
                                                     a.abserr, a.relerr)]
    errs += check_expect(a.case_dir, a.run_dir)

    if errs:
        print(f"\nFAILED ({len(errs)} problems)")
        for e in errs[:200]:
            print("  " + e)
        return 1
    print(f"\nPASSED: {len(files)} files match reference, expect checks ok")
    return 0


if __name__ == "__main__":
    sys.exit(main())
