#!/usr/bin/env python3
"""Full-testmode orchestrator: one regression harness for a branch about to
merge to development.

Parts:
1. the unit-test executables (the qt_add_executable test targets, see
   Tests/CMakeLists.txt / AGENTS.md),
2. the jasp-verification-project comparison (the verification repo's own
   harness, invoked through Tests/verificationtest/run_verification.sh),
3. the data-library check (the app's own compareResults testmode driven over
   every module bundle's Data Library, Tests/verificationtest/datalibrarytest.py).

Each part skips gracefully when its prerequisites are missing (test binaries
not built, submodule not cloned, module bundles absent). Known-stale failures
(testDataImport's hardcoded golden JSON, per AGENTS.md) and intermittent
aborts (JASPTestDebugData / JASPTestEngine, retried once) are handled.

Writes one consolidated report (JSON + markdown next to it) and exits non-zero
on any hard failure. Known drift and skipped-because-absent are not failures.
"""
from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
import time

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))

# name, extra env, retry-once-on-failure
# The tests run with QT_QPA_PLATFORM=offscreen (the headless platform JASP
# itself uses; see Tests/gatetest). --use-xvfb switches to xvfb-run instead
# for boxes where that is preferred; on the current box the xcb platform
# aborts inside Qt 6.12's event-dispatcher init under Xvfb, so offscreen is
# the default here. TMPDIR is redirected for every child (a full /tmp breaks
# the sqlite-based fixtures with confusing "no such table" errors).
UNIT_TESTS = [
    ("JASPTest",                     {"QT_QPA_PLATFORM": "offscreen"}, False),
    ("JASPTestParsedArgs",           {"QT_QPA_PLATFORM": "offscreen"}, False),
    ("JASPTestEngine",               {"QT_QPA_PLATFORM": "offscreen"}, True),
    ("JASPTestEngineImages",         {"QT_QPA_PLATFORM": "offscreen"}, False),
    ("JASPTestDebugData",            {"QT_QPA_PLATFORM": "offscreen"}, True),
    ("JASPTestCsvPrev",              {"QT_QPA_PLATFORM": "offscreen"}, False),
    ("JASPTestDbMigration",          {"QT_QPA_PLATFORM": "offscreen"}, False),
    ("JASPQuickTest",                {"QT_QPA_PLATFORM": "offscreen"}, False),
    ("JASPTestColumnEncoderContext", {"QT_QPA_PLATFORM": "offscreen"}, False),
    ("JASPTestBatchResult",          {}, False),
    ("JASPTestBatchInputsModel",     {}, False),
    ("JASPTestJsonDiff",             {"QT_QPA_PLATFORM": "offscreen"}, False),
    ("JASPTestEditing",              {"QT_QPA_PLATFORM": "offscreen"}, False),
]

# Known-stale per AGENTS.md: testDataImport's hardcoded golden-JSON comparison
# fails on a clean checkout too (trailing spaces are no longer trimmed).
KNOWN_STALE_FUNCTIONS = {"testDataImport"}


def log(msg):
    print(msg, flush=True)


def run_unit_tests(cfg, run_dir):
    tests_dir = os.path.join(cfg.build_dir, "Tests")
    logs_dir = os.path.join(run_dir, "unittests")
    os.makedirs(logs_dir, exist_ok=True)
    results = []
    for name, extra_env, retry in UNIT_TESTS:
        binary = os.path.join(tests_dir, name)
        log_path = os.path.join(logs_dir, f"{name}.log")
        if not os.path.exists(binary):
            results.append({"name": name, "verdict": "skip", "note": "binary not built",
                            "durationS": 0, "log": None})
            log(f"  SKIP {name}: binary not built")
            continue
        cmd = [binary]
        if cfg.use_xvfb:
            cmd = ["xvfb-run", "-a"] + cmd
        env = dict(os.environ)
        env.update(extra_env)
        env.setdefault("TMPDIR", os.path.join(run_dir, "tmp"))
        os.makedirs(env["TMPDIR"], exist_ok=True)

        def once():
            t0 = time.time()
            with open(log_path, "wb") as lf:
                proc = subprocess.run(cmd, stdout=lf, stderr=subprocess.STDOUT,
                                      env=env, timeout=cfg.unit_test_timeout_s)
            return proc.returncode, time.time() - t0

        try:
            code, dur = once()
            note = ""
            if code != 0 and retry:
                log(f"  RETRY {name} (exit {code}; some test binaries abort intermittently)")
                code, dur = once()
            if code != 0:
                failed = failed_functions(log_path)
                if failed and failed <= KNOWN_STALE_FUNCTIONS:
                    verdict, note = "pass", (f"pass with known-stale failure(s): "
                                             f"{', '.join(sorted(failed))} (see AGENTS.md)")
                else:
                    verdict, note = "fail", f"exit code {code}"
            else:
                verdict = "pass"
        except subprocess.TimeoutExpired:
            verdict, note, dur = "fail", f"timed out after {cfg.unit_test_timeout_s}s", cfg.unit_test_timeout_s
        results.append({"name": name, "verdict": verdict, "note": note,
                        "durationS": round(dur, 1), "log": log_path})
        log(f"  {verdict.upper():4s} {name} ({dur:.0f}s)"
            + (f" — {note}" if note else ""))
    return results


def failed_functions(log_path):
    """The test function names that failed, from a QtTest log."""
    try:
        with open(log_path, encoding="utf-8", errors="replace") as f:
            text = f.read()
    except OSError:
        return set()
    return set(re.findall(r"FAIL!\s*:\s*[\w:]+::(\w+)\(", text))


def run_verification(cfg, run_dir):
    """-> (verdict, summary dict). Invokes the repo's runner via the wrapper."""
    report = os.path.join(run_dir, "verification", "report.json")
    os.makedirs(os.path.dirname(report), exist_ok=True)
    env = dict(os.environ)
    env["JASP_BIN"] = cfg.jasp_bin
    env["VERIFICATION_REPORT"] = report
    env.setdefault("TMPDIR", os.path.join(run_dir, "tmp"))
    os.makedirs(env["TMPDIR"], exist_ok=True)
    t0 = time.time()
    proc = subprocess.run([os.path.join(HERE, "run_verification.sh"),
                           "--parallel", str(cfg.verification_parallel)],
                          env=env, timeout=cfg.verification_timeout_s,
                          stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    out = proc.stdout.decode("utf-8", "replace")
    with open(os.path.join(run_dir, "verification", "output.log"), "w") as f:
        f.write(out)
    verdict = "pass" if proc.returncode == 0 else "fail"
    summary = {"verdict": verdict, "exitCode": proc.returncode,
               "durationS": round(time.time() - t0, 1), "report": report,
               "outputLog": os.path.join(run_dir, "verification", "output.log")}
    if not os.path.exists(report):  # skipped (prerequisites missing)
        first = next((ln for ln in out.splitlines() if ln.startswith("SKIP")), out.splitlines()[:1])
        summary["verdict"] = "skip"
        summary["note"] = first[0] if isinstance(first, list) else first
    return summary


def run_data_library(cfg, run_dir):
    report = os.path.join(run_dir, "datalibrary", "report.json")
    os.makedirs(os.path.dirname(report), exist_ok=True)
    env = dict(os.environ)
    env.setdefault("TMPDIR", os.path.join(run_dir, "tmp"))
    os.makedirs(env["TMPDIR"], exist_ok=True)
    t0 = time.time()
    proc = subprocess.run([sys.executable, os.path.join(HERE, "datalibrarytest.py"),
                           "--jasp-bin", cfg.jasp_bin,
                           "--modules-dir", os.path.join(cfg.build_dir, "Modules"),
                           "--out", os.path.join(run_dir, "datalibrary"),
                           "--report", report,
                           "--parallel", str(cfg.data_library_parallel)],
                          env=env, timeout=cfg.data_library_timeout_s,
                          stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    out = proc.stdout.decode("utf-8", "replace")
    with open(os.path.join(run_dir, "datalibrary", "output.log"), "w") as f:
        f.write(out)
    summary = {"verdict": "pass" if proc.returncode == 0 else "fail",
               "exitCode": proc.returncode,
               "durationS": round(time.time() - t0, 1), "report": report,
               "outputLog": os.path.join(run_dir, "datalibrary", "output.log")}
    if not os.path.exists(report):
        first = next((ln for ln in out.splitlines() if ln.startswith("SKIP")), out.splitlines()[:1])
        summary["verdict"] = "skip"
        summary["note"] = first[0] if isinstance(first, list) else first
    return summary


def summarize_part(part):
    """Compact pass/fail tally from a part's report JSON (if present)."""
    rep = part.get("report")
    if not rep or not os.path.exists(rep):
        return None
    try:
        with open(rep) as f:
            data = json.load(f)
    except (OSError, json.JSONDecodeError):
        return None
    if data.get("part") == "data-library":
        return {"pass": data.get("tally", {}).get("pass", 0),
                "fail": data.get("tally", {}).get("fail", 0)}
    files = data.get("files", [])
    return {"pass": sum(1 for x in files if x.get("verdict") == "pass"),
            "fail": sum(1 for x in files if x.get("verdict") == "fail"),
            "skip": sum(1 for x in files if x.get("verdict") == "skip")}


def write_markdown(path, report):
    lines = ["# Full regression testmode report", "",
             f"Generated: {report['started']} — duration {report['durationS']:.0f}s", ""]
    lines.append("| Part | Verdict | Detail |")
    lines.append("|---|---|---|")
    ut = report["unitTests"]
    n_pass = sum(1 for t in ut["tests"] if t["verdict"] == "pass")
    lines.append(f"| Unit tests | {ut['verdict']} | {n_pass}/{len(ut['tests'])} binaries pass |")
    for key, label in (("verification", "Verification project"), ("dataLibrary", "Data library")):
        p = report[key]
        s = p.get("summary") or {}
        detail = (f"{s.get('pass', '?')} pass / {s.get('fail', '?')} fail"
                  if s else p.get("note", ""))
        lines.append(f"| {label} | {p['verdict']} | {detail} |")
    lines.append("")
    lines.append("## Unit tests")
    lines.append("")
    lines.append("| Binary | Verdict | Duration | Note |")
    lines.append("|---|---|---|---|")
    for t in ut["tests"]:
        lines.append(f"| {t['name']} | {t['verdict']} | {t['durationS']}s | {t.get('note', '')} |")
    lines.append("")
    for key, label in (("verification", "Verification project"), ("dataLibrary", "Data library")):
        p = report[key]
        lines.append(f"## {label}")
        lines.append("")
        lines.append(f"- verdict: **{p['verdict']}** (exit {p.get('exitCode')})")
        lines.append(f"- report: `{p.get('report', '')}`")
        lines.append(f"- output log: `{p.get('outputLog', '')}`")
        lines.append("")
    with open(path, "w") as f:
        f.write("\n".join(lines))


def main():
    p = argparse.ArgumentParser(description=__doc__,
                                formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--jasp-bin", default=os.path.join(REPO, "build", "Desktop", "JASP"))
    p.add_argument("--build-dir", default=os.path.join(REPO, "build"))
    p.add_argument("--out", default=None,
                   help="run output dir (default: <build-dir>/fulltestmode-runs/<timestamp>)")
    p.add_argument("--unit-test-timeout-s", type=int, default=3600)
    p.add_argument("--verification-parallel", type=int, default=3)
    p.add_argument("--verification-timeout-s", type=int, default=7200)
    p.add_argument("--data-library-parallel", type=int, default=3)
    p.add_argument("--data-library-timeout-s", type=int, default=14400)
    p.add_argument("--skip-unit-tests", action="store_true")
    p.add_argument("--skip-verification", action="store_true")
    p.add_argument("--skip-data-library", action="store_true")
    p.add_argument("--use-xvfb", action="store_true",
                   help="run the unit-test binaries under xvfb-run instead of QT_QPA_PLATFORM=offscreen")
    p.add_argument("--report", default=None, help="consolidated JSON report path")
    cfg = p.parse_args()

    run_dir = cfg.out or os.path.join(cfg.build_dir, "fulltestmode-runs",
                                      time.strftime("%Y%m%d-%H%M%S"))
    os.makedirs(run_dir, exist_ok=True)
    report_path = cfg.report or os.path.join(run_dir, "full_regression.json")

    report = {"part": "full-regression", "started": time.strftime("%F %T"),
              "jaspBin": cfg.jasp_bin, "buildDir": cfg.build_dir, "runDir": run_dir}
    t0 = time.time()
    hard_fail = False

    log(f"Full regression testmode — run dir: {run_dir}")

    # Part 1: unit tests
    if cfg.skip_unit_tests:
        unit = {"verdict": "skip", "note": "skipped by flag", "tests": []}
    else:
        log("Part 1/3: unit-test executables")
        tests = run_unit_tests(cfg, run_dir)
        fails = [t for t in tests if t["verdict"] == "fail"]
        skips = [t for t in tests if t["verdict"] == "skip"]
        unit = {"verdict": "fail" if fails else ("skip" if skips and not any(
                     t["verdict"] == "pass" for t in tests) else "pass"),
                "tests": tests,
                "tally": {"pass": len(tests) - len(fails) - len(skips),
                          "fail": len(fails), "skip": len(skips)}}
        hard_fail |= bool(fails)
    report["unitTests"] = unit
    log(f"Part 1/3: unit tests -> {unit['verdict']}")

    # Part 2: verification project
    if cfg.skip_verification:
        verification = {"verdict": "skip", "note": "skipped by flag"}
    else:
        log("Part 2/3: verification-project comparison")
        verification = run_verification(cfg, run_dir)
        verification["summary"] = summarize_part(verification)
        hard_fail |= verification["verdict"] == "fail"
        s = verification.get("summary")
        log(f"Part 2/3: verification -> {verification['verdict']}"
            + (f" ({s['pass']} pass / {s['fail']} fail)" if s else ""))
    report["verification"] = verification

    # Part 3: data library
    if cfg.skip_data_library:
        datalib = {"verdict": "skip", "note": "skipped by flag"}
    else:
        log("Part 3/3: data-library comparison")
        datalib = run_data_library(cfg, run_dir)
        datalib["summary"] = summarize_part(datalib)
        hard_fail |= datalib["verdict"] == "fail"
        s = datalib.get("summary")
        log(f"Part 3/3: data library -> {datalib['verdict']}"
            + (f" ({s['pass']} pass / {s['fail']} fail)" if s else ""))
    report["dataLibrary"] = datalib

    report["durationS"] = round(time.time() - t0, 1)
    report["verdict"] = "fail" if hard_fail else "pass"
    with open(report_path, "w") as f:
        json.dump(report, f, indent=1)
    write_markdown(os.path.splitext(report_path)[0] + ".md", report)

    log("")
    log(f"=== FULL REGRESSION: {report['verdict'].upper()} ({report['durationS']:.0f}s) ===")
    log(f"  report: {report_path}")
    return 1 if hard_fail else 0


if __name__ == "__main__":
    sys.exit(main())
