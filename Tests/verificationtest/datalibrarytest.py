#!/usr/bin/env python3
"""Full-testmode stage 2: data-library regression via the app's own
compareResults machinery.

Every module bundle ships its Data Library (DataLibrary.qml + example .jasp
files whose stored index.html is the golden output). The app has a built-in
testmode for exactly this: `JASP --unitTest <file.jasp>` loads the file,
refreshes all analyses, exports the fresh results HTML and compares it against
the stored HTML with resultXmlCompare::compareResults
(Desktop/resultstesting/compareresults.{h,cpp}), exiting 0 (same) / 1
(different) / 3 (test timeout).

This harness drives that same code path headless (`-platform offscreen`) for
every data-library file of every installed module bundle, in parallel, and
aggregates the verdicts into one report.

Exit codes: 0 = pass or skip, 1 = failures, 2 = configuration error.
Stdlib only.
"""
from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
import time
from concurrent.futures import ThreadPoolExecutor, as_completed

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))

# dev playground module, not shippable surface (same skip as Tests/gatetest)
SKIP_MODULES = {"jaspTestModule"}


def log(msg: str) -> None:
    print(msg, flush=True)


def data_library_files(bundle_dir: str) -> list[str]:
    """The .jasp files the module's Data Library actually references
    (from DataLibrary.qml), falling back to examples/*.jasp."""
    files: list[str] = []
    qml = os.path.join(bundle_dir, "DataLibrary.qml")
    if os.path.exists(qml):
        try:
            with open(qml, encoding="utf-8", errors="replace") as f:
                for m in re.finditer(r'path:\s*"([^"]+\.jasp)"', f.read()):
                    p = os.path.normpath(os.path.join(bundle_dir, m.group(1)))
                    if os.path.exists(p):
                        files.append(p)
        except OSError:
            pass
    if not files:
        ex = os.path.join(bundle_dir, "examples")
        if os.path.isdir(ex):
            files = sorted(os.path.join(ex, f) for f in os.listdir(ex)
                           if f.endswith(".jasp"))
    return files


def enumerate_files(modules_dir: str, only: list[str]) -> list[dict]:
    """-> [{file, module}] for every data-library entry of every *installed*
    module. The authoritative bundle per module is the one its manifest points
    to (manifests/<module>_manifest.json -> checksum[module] = binary_pkgs
    hash), exactly what the app loads; stale duplicate bundles are ignored."""
    out = []
    manifests = os.path.join(modules_dir, "manifests")
    if not os.path.isdir(manifests):
        return out
    for mf in sorted(os.listdir(manifests)):
        if not mf.endswith("_manifest.json"):
            continue
        try:
            with open(os.path.join(manifests, mf)) as f:
                man = json.load(f)
        except (OSError, json.JSONDecodeError):
            continue
        module = man.get("name")
        checksum = (man.get("checksum") or {}).get(module)
        if not module or module in SKIP_MODULES or not checksum:
            continue
        bundle = os.path.join(modules_dir, "binary_pkgs", checksum)
        if not os.path.isdir(bundle):
            continue
        for f in data_library_files(bundle):
            if only and not any(o.lower() in f.lower() or o.lower() in module.lower()
                                for o in only):
                continue
            out.append({"file": f, "module": module})
    return out


def interesting_log_lines(log_path: str, max_lines: int = 40) -> list[str]:
    """The comparison verdict + the first diff lines + crash markers from a
    --unitTest log, for the report."""
    keys = ("The results are", "different count of tables", "is only in",
            "Row is missing", "Row:", "Engine", "crash", "Time out",
            "Fatal", "ERROR")
    try:
        with open(log_path, encoding="utf-8", errors="replace") as f:
            lines = f.read().splitlines()
    except OSError:
        return []
    idx = [i for i, ln in enumerate(lines)
           if any(k in ln for k in ("The results are", "Time out for unit test"))]
    if idx:
        start = idx[0]
        tail = lines[start:start + max_lines]
    else:
        tail = lines[-max_lines:]
    return tail


def run_one(entry, cfg) -> dict:
    """Run `JASP --unitTest <file>` headless; returns the verdict entry."""
    jasp_path = entry["file"]
    stem = os.path.splitext(os.path.basename(jasp_path))[0]
    log_path = os.path.join(cfg.out, "logs",
                            f"{entry['module']}_{stem}.log")
    cmd = [cfg.jasp_bin, "-platform", "offscreen",
           "--unitTest", jasp_path, f"--timeOut={cfg.internal_timeout_min}"]
    t0 = time.time()
    killed = False
    with open(log_path, "wb") as lf:
        try:
            proc = subprocess.run(cmd, stdout=lf, stderr=subprocess.STDOUT,
                                  timeout=cfg.per_file_timeout_s,
                                  start_new_session=True)
            code = proc.returncode
        except subprocess.TimeoutExpired:
            killed = True
            code = None
    duration = time.time() - t0

    if killed:
        verdict, note = "fail", f"killed after {cfg.per_file_timeout_s}s (external timeout)"
    elif code == 0:
        verdict, note = "pass", ""
    elif code == 1:
        verdict, note = "fail", "results differ from the stored golden (compareResults)"
    elif code == 3:
        verdict, note = "fail", "test timed out inside JASP (or the file never finished loading)"
    elif code == 2:
        verdict, note = "fail", "no .jasp files found (misuse)"
    else:
        verdict, note = "fail", f"JASP exited with code {code} (crash?)"
    return {"file": jasp_path, "module": entry["module"], "exitCode": code,
            "verdict": verdict, "note": note, "durationS": round(duration, 1),
            "log": log_path}


def main():
    p = argparse.ArgumentParser(description=__doc__,
                                formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--jasp-bin", default=os.path.join(REPO, "build", "Desktop", "JASP"))
    p.add_argument("--modules-dir", default=os.path.join(REPO, "build", "Modules"))
    p.add_argument("--out", default=None,
                   help="run output dir (default: <repo>/build/datalibrarytest-runs)")
    p.add_argument("--parallel", type=int, default=3)
    p.add_argument("--per-file-timeout-s", type=int, default=300)
    p.add_argument("--internal-timeout-min", type=int, default=4,
                   help="--timeOut passed to JASP (minutes; internal unit-test timeout)")
    p.add_argument("--only", action="append", default=[],
                   help="only files/modules containing this substring")
    p.add_argument("--report", default=None)
    cfg = p.parse_args()

    cfg.out = cfg.out or os.path.join(REPO, "build", "datalibrarytest-runs")
    os.makedirs(os.path.join(cfg.out, "logs"), exist_ok=True)

    if not os.path.exists(cfg.jasp_bin):
        log(f"SKIP: JASP binary not found at {cfg.jasp_bin}")
        return 0
    entries = enumerate_files(cfg.modules_dir, cfg.only)
    if not entries:
        log(f"SKIP: no module bundles with data-library files under {cfg.modules_dir}")
        return 0

    modules = sorted({e["module"] for e in entries})
    log(f"Data-library comparison: {len(entries)} files from {len(modules)} modules "
        f"(parallel={cfg.parallel}, per-file timeout {cfg.per_file_timeout_s}s), out={cfg.out}")

    t0 = time.time()
    results = []
    with ThreadPoolExecutor(max_workers=max(1, cfg.parallel)) as pool:
        futures = {pool.submit(run_one, e, cfg): e for e in entries}
        for fut in as_completed(futures):
            r = fut.result()
            results.append(r)
            log(f"[{len(results)}/{len(entries)}] {r['module']}: "
                f"{os.path.basename(r['file'])}: {r['verdict']}"
                + (f" — {r['note']}" if r["verdict"] == "fail" else "")
                + f" ({r['durationS']}s)")

    results.sort(key=lambda r: (r["module"], r["file"]))
    n_pass = sum(1 for r in results if r["verdict"] == "pass")
    n_fail = sum(1 for r in results if r["verdict"] == "fail")
    per_module = {}
    for r in results:
        pm = per_module.setdefault(r["module"], {"pass": 0, "fail": 0})
        pm["pass" if r["verdict"] == "pass" else "fail"] += 1

    report = {"part": "data-library", "generated": time.strftime("%F %T"),
              "config": {"jaspBin": cfg.jasp_bin, "modulesDir": cfg.modules_dir,
                         "parallel": cfg.parallel,
                         "perFileTimeoutS": cfg.per_file_timeout_s},
              "durationS": round(time.time() - t0, 1),
              "tally": {"pass": n_pass, "fail": n_fail}, "perModule": per_module,
              "files": results}
    report_path = cfg.report or os.path.join(cfg.out, "report.json")
    with open(report_path, "w") as f:
        json.dump(report, f, indent=1)

    log("")
    log(f"=== Data-library comparison: {n_pass} pass, {n_fail} FAIL "
        f"({time.time() - t0:.0f}s) ===")
    for r in results:
        if r["verdict"] == "fail":
            log(f"  FAIL {r['module']}: {os.path.basename(r['file'])} — {r['note']}")
    if n_fail:
        log(f"  (diffs in the per-file logs under {os.path.join(cfg.out, 'logs')})")
    return 1 if n_fail else 0


if __name__ == "__main__":
    sys.exit(main())
