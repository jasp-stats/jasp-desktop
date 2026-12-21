#!/usr/bin/env python3
"""
JASP option fuzzer.

Schema-guided fuzzing of analysis options through the agent API: for every
analysis (filtered like the gate test), generates mutations of the default
options based on the machine-readable optionMeta schema (kinds: checkbox,
combo, variables, number, integer, percent, string, array, table, factors,
levels), runs them via analysis_run and classifies the outcome.

Field coverage: the option names of each analysis are split into disjoint
chunks (one chunk per run), so across the runs of a sweep every option name
is mutated at least once. The report file carries a per-analysis
option_coverage section (mutated / never_mutated / blind), where "blind"
means the defaults contain the option but optionMeta has no kind for it:
such options can only ever be poked with type-mismatched junk.

What we hunt (gate failures, immediate abort with a repro file):
  - JASP process death (SIGSEGV/SIGABRT/...)
  - hangs (a run still not terminal after --timeout-per-run)
  - malformed / non-JSON responses

What we tolerate (counted, never fatal):
  - validationError / "error" with a message (graceful rejection)
  - R fatalError (R's own error path)
  - JSON-RPC validation errors (-32602 etc.)
  - -32603 internal errors are counted as "suspicious" and listed prominently
    but do not fail the run unless --strict is given

Every run's exact options JSON is recorded, and the seed is printed and stored,
so any run is reproducible with --seed (the RNG stream is deterministic for a
given seed + analysis order).  Use --repro <repro.json> to replay a recorded
failure in isolation.

Exit codes: 0 = nothing found, 1 = crash/hang/malformed (or suspicious with
--strict), 130 = interrupted.

Stdlib only for direct mode; MCP mode additionally needs the `mcp` package and
jasp-mcp importable (see run_gatetest.sh).
"""

from __future__ import annotations

import argparse
import datetime
import json
import os
import random
import subprocess
import sys
import tempfile
import threading
import time
from collections import deque

from gatecommon import (
    MCP_SAFE_WAIT_MS,
    DirectRpcClient,
    GateClient,
    GateFailure,
    RpcError,
    collect_analyses,
    common_parser,
    connect_mcp,
    find_free_port,
    launch_ready,
    load_data,
    log,
    parse_csv,
    shutdown_jasp,
    start_jasp,
    wait_for_server,
)

CRASH_CLASSES = ("crash", "hang", "malformed", "rss-watchdog")

UNICODE_CRUD = "¤_α_а_א_ሀ_あ_🚀_\x01\x7f"
LONG_STRING = "x" * 10000
R_INJECTION = "'; system('touch /tmp/jasp-fuzz-was-here'); x <- '"

NUMBERS = [0, -1, 1, -0.0, 1e-12, 1e300, -1e300, 12345.6789, 2**53, 2**63 - 1, -(2**63)]

INVALID_ARRAYS = [[], [1, 2, 3], [None], ["a", 1], {"nested": {"deep": [1]}}, "not-an-array", None, [LONG_STRING]]


def _generic_invalid(rng: random.Random) -> object:
    """Junk for options whose shape we cannot build (or deliberately wrong ones)."""
    return rng.choice(INVALID_ARRAYS)


def _clamp_in_range(value: float, lo, hi) -> float:
    """Clamp a numeric pick into the [min, max] the optionMeta prescribes (when present)."""
    for bound, is_max in ((lo, False), (hi, True)):
        if isinstance(bound, (int, float)) and not isinstance(bound, bool):
            if (not is_max and value < bound) or (is_max and value > bound):
                value = bound
    return value


def _fuzz_cell(rng: random.Random, default: object) -> object:
    """One table cell: stay scalar (string/number/None - null/bool/objects become
    empty cells in the table model), jitter the default's flavour."""
    if isinstance(default, bool):
        return rng.choice([True, False, 0, ""])
    if isinstance(default, (int, float)):
        return rng.choice([default, default + rng.choice([-1, 1, 0.5, 1e300]), 0, -1, "", None])
    return rng.choice([default, "", "fuzz", UNICODE_CRUD, 0, None])


# ---------------------------------------------------------------------------
# Option mutation
# ---------------------------------------------------------------------------

def _columns_by_type(client: GateClient) -> dict[str, list[str]]:
    _, info = client.call("data_info", {}, timeout_s=60)
    by_type: dict[str, list[str]] = {}
    for col in info.get("columns", []):
        by_type.setdefault(col.get("type", "unknown"), []).append(col.get("name", ""))
    return by_type


def _columns_matching(allowed_types: list[str], by_type: dict[str, list[str]]) -> list[str]:
    """Columns whose type is in allowedTypes (a column may match several types)."""
    out: list[str] = []
    for col_type in sorted(by_type):  # sorted: JASP's column/type ordering varies between starts
        if col_type in allowed_types:
            out.extend(sorted(by_type[col_type]))
    return out


def _pick_invalid_for_variables(rng: random.Random, by_type: dict[str, list[str]]) -> object:
    """One value that is deliberately wrong for a variables option."""
    all_names = sorted(n for names in by_type.values() for n in names)
    pool: list = [
        ["__fuzz_nonexistent_column__"],
        [""],
        [all_names[0], all_names[0]] if all_names else [],
        [],
        ["unicode"],  # the unicode column of debug.csv
        all_names[:40],
        {"value": all_names[:1], "types": ["scale"]},  # object-where-array
        "single_name_instead_of_array",
        [None],
        [123],
    ]
    uniq: list = []  # order-preserving dedup (with no columns the pools collapse to duplicates of [])
    for entry in pool:
        if entry not in uniq:
            uniq.append(entry)
    return rng.choice(uniq)


def _value_for_kind(rng: random.Random, meta: dict, by_type: dict[str, list[str]],
                    valid_probability: float) -> object:
    """Generate one value for an option based on its optionMeta entry."""
    kind = meta.get("kind")
    shape = meta.get("shape")

    if kind == "checkbox":
        if rng.random() < valid_probability:
            return not bool(meta.get("default", False)) if isinstance(meta.get("default"), bool) else rng.choice([True, False])
        return rng.choice(["yes", 1, None, []])

    if kind == "combo":
        # sorted(): the order of JASP's choices array varies between process starts,
        # which would make the RNG stream irreproducible for the same seed.
        # Choices entries may be {"label": ..., "value": ...} dicts - send the canonical
        # value string, not the dict repr (a dict repr is just another invalid string
        # and starves the valid-value path of coverage).
        choices = sorted(
            (str(c.get("value", c.get("label", ""))) if isinstance(c, dict) else str(c))
            for c in (meta.get("choices") or [])
        )
        if choices and rng.random() < valid_probability:
            return rng.choice(choices)
        return rng.choice(["__fuzz_nonexistent__", "", UNICODE_CRUD, None, 0, True])

    if kind in ("number", "integer", "percent"):
        #Kind-appropriate valid pools: -1 is not a valid percent and 0.95 not a valid
        #integer, so the "valid" branch must never emit them for those kinds (it used to,
        #which put deliberately-invalid values into the valid bucket and skewed outcomes).
        valid_pool = {"percent": [0, 0.5, 0.95, 1],
                      "integer": [0, 1, 7, 100],
                      "number":  [0, 1, 0.95, -1]}[kind]
        # optionMeta prescribes min/max (percent in wire format, i.e. already divided by
        # 100): the valid branch must stay inside it, or range-checked analyses would
        # reject their "valid" values and outcomes would skew towards validationError.
        if kind == "percent":
            lo, hi = meta.get("min", 0), meta.get("max", 1)
        else:
            lo, hi = meta.get("min"), meta.get("max")
        if rng.random() < valid_probability:
            default = meta.get("default")
            if kind == "percent":
                #Percent options live in [0,1]: pick from the pool instead of jittering
                #(jittering could push the default out of range, e.g. 1 + 1).
                pick = rng.choice(valid_pool)
            elif isinstance(default, (int, float)) and not isinstance(default, bool):
                if kind == "integer":
                    pick = int(default + rng.choice([0, 1, -1, 7]))
                else:
                    pick = default + rng.choice([0, 1, -1, 0.5, -0.5, 1e-6, 100])
            else:
                pick = rng.choice(valid_pool)
            return int(_clamp_in_range(pick, lo, hi)) if kind == "integer" else _clamp_in_range(pick, lo, hi)
        # invalid / extreme
        pick = rng.choice(NUMBERS + [None, "not-a-number", True, [1]])
        if kind == "integer" and isinstance(pick, float) and pick == int(pick):
            pick = int(pick)
        return pick

    if kind == "variables":
        shape_obj = shape if isinstance(shape, dict) else {}
        value_shape = shape_obj.get("value", shape_obj) if isinstance(shape_obj, dict) else None
        is_single = meta.get("single", True)
        if rng.random() < valid_probability:
            allowed = meta.get("allowedTypes") or []
            types_map = meta.get("types") if isinstance(meta.get("types"), dict) else None
            all_names = sorted(n for ns in by_type.values() for n in ns)
            if not all_names:
                # data_info gave us nothing to work with: emit a sentinel instead of
                # crashing on rng.choice([]) (a malformed/empty data_info reply would
                # otherwise abort coverage at the first variables option).
                return "__fuzz_no_columns__"
            if types_map:
                # types+value shape: pick plausible columns for each entry of types
                cols = []
                for t in types_map.get("types", []) if isinstance(types_map.get("types"), list) else []:
                    candidates = _columns_matching([t], by_type) or all_names
                    cols.append(rng.choice(candidates))
                value = cols[0] if (is_single and cols) else cols
            else:
                candidates = _columns_matching(allowed, by_type) or all_names
                value = rng.choice(candidates) if is_single else rng.sample(candidates, k=min(len(candidates), rng.randint(1, 3)))
            if isinstance(value_shape, dict) and isinstance(value_shape.get("types"), list) and isinstance(value, list):
                return {"types": value_shape["types"][:len(value)], "value": value}
            return value
        return _pick_invalid_for_variables(rng, by_type)

    if kind == "string":
        if rng.random() < valid_probability:
            default = meta.get("default")
            if isinstance(default, str) and default:
                return default
            return rng.choice(["a", "fuzz", UNICODE_CRUD])
        return rng.choice(["", " ", LONG_STRING, UNICODE_CRUD, R_INJECTION, "'", '"', "\\\\", "\n\r\t", None, 42, []])

    if kind == "array":
        row_controls = meta.get("rowControls") if isinstance(meta.get("rowControls"), dict) else None
        if row_controls and rng.random() < valid_probability:
            # Rows built from the rowControls schema: every row gets a fresh row
            # identifier plus one value per row control (generated by its own kind,
            # recursively - nested ComponentsLists inside rows keep working).
            row_key = meta.get("rowKey") if isinstance(meta.get("rowKey"), str) and meta.get("rowKey") else "value"
            rows = []
            for i in range(rng.randint(1, 3)):
                row = {row_key: f"fuzz_row_{i}_{rng.randrange(1000)}"}
                for ctrl_name in sorted(row_controls):
                    ctrl_meta = row_controls[ctrl_name]
                    if isinstance(ctrl_meta, dict) and ctrl_meta.get("kind"):
                        row[ctrl_name] = _value_for_kind(rng, ctrl_meta, by_type, valid_probability=0.8)
                    else:
                        row[ctrl_name] = rng.choice([None, 0, "", True, []])
                rows.append(row)
            return rows
        if rng.random() < valid_probability and isinstance(shape, list) and shape:
            return shape
        if rng.random() < valid_probability and isinstance(shape, dict):
            return shape
        return _generic_invalid(rng)

    if kind == "table":
        if rng.random() < valid_probability and isinstance(shape, list) and shape:
            table = json.loads(json.dumps(shape))
            for row in table:
                if isinstance(row, dict) and isinstance(row.get("values"), list):
                    row["values"] = [_fuzz_cell(rng, v) for v in row["values"]]
            r = rng.random()
            if r < 0.15 and len(table) > 1:
                table.pop(rng.randrange(len(table)))       # drop a column
            elif r < 0.3:
                extra = json.loads(json.dumps(table[0]))
                extra["name"] = f"{extra.get('name', 'col')}_fuzz"
                table.append(extra)                        # add a column
            elif r < 0.45:
                for row in table:                          # add a level row everywhere
                    if isinstance(row.get("levels"), list):
                        row["levels"].append(f"fuzz_level_{rng.randrange(1000)}")
                    if isinstance(row.get("values"), list):
                        row["values"].append(rng.choice([0, "", "fuzz"]))
            return table
        return _generic_invalid(rng)

    if kind == "factors":
        if rng.random() < valid_probability:
            row_key = meta.get("rowKey") if isinstance(meta.get("rowKey"), str) and meta.get("rowKey") else "value"
            all_names = sorted(n for names in by_type.values() for n in names) or ["term"]
            factors = []
            for i in range(1, rng.randint(1, 4) + 1):
                terms = []
                for _ in range(rng.randint(0, 3)):
                    term = rng.choice(all_names)
                    terms.append([term, rng.choice(all_names)] if rng.random() < 0.2 else term)
                factors.append({"name": f"Factor {i}", "title": f"Factor {i}", row_key: terms})
            return factors
        return _generic_invalid(rng)

    if kind == "levels":
        if rng.random() < valid_probability:
            factor_name = meta.get("factorName") if isinstance(meta.get("factorName"), str) and meta.get("factorName") else "Factor"
            level_name = meta.get("levelName") if isinstance(meta.get("levelName"), str) and meta.get("levelName") else "Level"
            return [{"name": f"{factor_name} {i}",
                     "levels": [f"{level_name} {i}_{j}" for j in range(1, rng.randint(1, 4))]}
                    for i in range(1, rng.randint(1, 4) + 1)]
        return _generic_invalid(rng)

    # Unknown kind / anything else: poke it with type mismatches and null.
    return rng.choice([None, 0, "", [], {}, True, UNICODE_CRUD])


def coverage_schedule(rng: random.Random, names: list[str], n_runs: int) -> list[list[str]]:
    """Split the option names into n_runs disjoint chunks (as equal as possible) so
    that across the runs of one analysis every field is mutated at least once."""
    names = sorted(names)  # deterministic base order: JASP's dict order varies between starts
    rng.shuffle(names)
    n_runs = max(1, n_runs)
    base, extra = divmod(len(names), n_runs)
    chunks, idx = [], 0
    for i in range(n_runs):
        size = base + (1 if i < extra else 0)
        chunks.append(names[idx:idx + size])
        idx += size
    return chunks


def mutate_options(rng: random.Random, defaults: dict, option_meta: dict,
                   by_type: dict[str, list[str]], fields: list[str] | None = None,
                   max_fields: int = 3, invalid_probability: float = 0.4) -> tuple[dict, list[str]]:
    """Build one fuzzed options dict: start from the defaults, mutate fields.

    With `fields` (the coverage schedule) exactly those option names are mutated;
    without it, 1..max_fields random names. Returns (options, mutated_names).
    """
    options = json.loads(json.dumps(defaults))  # deep copy

    known = [name for name in options.keys()]
    meta_keys = [name for name in option_meta.keys() if name not in known]

    if fields is None:
        candidates = known + meta_keys
        fields = rng.sample(candidates, k=min(len(candidates), rng.randint(1, max_fields))) if candidates else []

    mutated: list[str] = []
    for name in fields:
        meta = option_meta.get(name)
        if isinstance(meta, dict) and meta.get("kind"):
            options[name] = _value_for_kind(rng, meta, by_type, valid_probability=1.0 - invalid_probability)
        else:
            options[name] = rng.choice([None, 0, "", [], {}, True, LONG_STRING, UNICODE_CRUD])
        mutated.append(name)
    return options, mutated


# ---------------------------------------------------------------------------
# Runner
# ---------------------------------------------------------------------------

def classify(status: str | None) -> str:
    if status == "complete":
        return "complete"
    if status == "validationError":
        return "validationError"
    if status == "fatalError":
        return "fatalError"
    if status == "error":
        return "rejected"
    return f"unexpected:{status!r}"


KNOWN_REJECT_CODES = (-32602, -32700, -32600, -32601)


def classify_failure(message: str) -> str:
    """Classify a combined MCP+direct failure message by its JSON-RPC error code.

    The dispatcher turns handler exceptions into -32603 (e.g. an option value so
    large that JsonCpp's asInt() throws), which JASP survives: internal-error,
    not crash. Only transport-level failures (process dying) are crash-class.
    """
    if "(code -32603)" in message:
        return "internal-error"
    if any(f"(code {c})" in message for c in KNOWN_REJECT_CODES):
        return "rejected"
    return "crash"


def run_one_mutation(client: GateClient, analysis_id: int, options: object,
                     timeout_per_run: float) -> tuple[str, str | None, dict]:
    """Run one fuzzed options dict. Returns (outcome_class, layer, response)."""
    deadline = time.time() + timeout_per_run
    first = True
    while True:
        remaining = deadline - time.time()
        if remaining <= 0:
            return "hang", "direct", {}
        wait_ms = int(min(MCP_SAFE_WAIT_MS, remaining * 1000))
        method, params = (
            ("analysis_run", {"analysisId": analysis_id, "options": options, "wait": True, "timeoutMs": wait_ms})
            if first
            else ("analysis_results", {"analysisId": analysis_id, "wait": True, "timeoutMs": wait_ms})
        )
        first = False
        try:
            layer, res = client.call(method, params, timeout_s=wait_ms / 1000 + 30)
        except RpcError as e:
            outcome = classify_failure(str(e))
            if outcome == "crash":
                return "crash", "direct", {"message": str(e)}
            return outcome, "direct", {"message": str(e)}
        except GateFailure as e:
            # Both layers failed (MCP error + direct error). Look at the codes in the
            # combined message: JASP-side errors (-32603 etc.) mean JASP is alive.
            outcome = classify_failure(str(e))
            if outcome == "crash":
                return "crash", "direct", {"message": str(e)}
            return outcome, "direct", {"message": str(e)}
        status = res.get("status")
        if status in ("running", "empty"):
            # 'empty' right after analysis_run means the analysis is not even scheduled
            # yet (engine queue saturation). Poll both; only the deadline decides.
            if time.time() >= deadline:
                return ("hang" if status == "running" else "stuck-empty"), layer, res
            continue
        outcome = classify(status)
        return outcome, layer, res


def unique_path(base: str) -> str:
    """Never overwrite an existing repro: a --restart-on-death sweep can hit the
    same analysis twice (the QV4 GC crash did) and every occurrence matters."""
    if not os.path.exists(base):
        return base
    stem = base[:-len(".json")] if base.endswith(".json") else base
    n = 2
    while os.path.exists(f"{stem}-{n}.json"):
        n += 1
    return f"{stem}-{n}.json"


def write_repro(path: str, seed: int, module: str, analysis: str, csv_path: str, options: object, detail: str) -> None:
    path = unique_path(path)
    repro = {
        "seed": seed,
        "module": module,
        "analysis": analysis,
        "csv": csv_path,
        "options": options,
        "detail": detail,
        "hint": "Replay with: fuzztest.py --repro " + path,
    }
    with open(path, "w") as f:
        json.dump(repro, f, indent=2)
    log(f"REPRO written to {path}")


def replay(cfg) -> int:
    """Replay a recorded failure: --repro repro.json"""
    with open(cfg.repro) as f:
        repro = json.load(f)
    log(f"Replaying failure from {cfg.repro}: {repro['module']}/{repro['analysis']} (seed {repro.get('seed')})")

    port = find_free_port()
    url = f"http://127.0.0.1:{port}/rpc"
    jasp_log = cfg.jasp_log or os.path.join(tempfile.gettempdir(), f"jasp-fuzz-repro-{os.getpid()}.log")
    jasp_proc = start_jasp(cfg.jasp_bin, port, jasp_log, cfg.jasp_extra_args)
    client = GateClient(DirectRpcClient(url), None)
    outcome = "unknown"
    try:
        wait_for_server(client, jasp_proc, cfg.startup_timeout)
        if not cfg.no_mcp:
            connect_mcp(client, url)
        load_data(client, repro["csv"], *parse_csv(repro["csv"]))
        _, created = client.call("analysis_create", {"module": repro["module"], "analysis": repro["analysis"]}, timeout_s=90)
        aid = created.get("analysisId")
        if aid is None:
            log("NOT reproduced: analysis_create returned no analysisId during replay")
            return 0
        outcome, _, _ = run_one_mutation(client, aid, repro["options"], cfg.timeout_per_run)
        # A death can also land just AFTER the run turned terminal (async engine
        # result processing, the next create/remove): give it a moment, then ask
        # the process itself instead of trusting only the terminal status.
        for _ in range(10):
            if jasp_proc.poll() is not None:
                outcome = f"process-exit code {jasp_proc.returncode}"
                break
            time.sleep(0.5)
        log(f"Replay outcome: {outcome}")
        reproduced = outcome in CRASH_CLASSES or outcome.startswith("process-exit")
        log("REPRODUCED" if reproduced else "NOT reproduced (fixed or flaky?)")
        return 1 if reproduced else 0
    except GateFailure as e:
        log(f"Replay failed to set up: {e}")
        return 1
    finally:
        if client.mcp is not None:
            client.mcp.close()
        shutdown_jasp(jasp_proc)


def main() -> int:
    cfg = parse_args()

    if cfg.repro:
        return replay(cfg)

    if not os.path.isfile(cfg.csv):
        log(f"FATAL: csv not found: {cfg.csv}")
        return 1
    if not os.path.isfile(cfg.jasp_bin):
        log(f"FATAL: JASP binary not found: {cfg.jasp_bin} (pass --jasp-bin)")
        return 1

    seed = cfg.seed if cfg.seed is not None else random.SystemRandom().randrange(2**31)
    rng = random.Random(seed)
    log("=" * 70)
    log(f"JASP OPTION FUZZER")
    log(f"SEED: {seed}          <- reproduce this exact run with: --seed {seed}")
    log("=" * 70)

    expected_rows, expected_cols = parse_csv(cfg.csv)

    # Machine-protection watchdog: sample the RSS of the whole JASP process tree
    # (desktop + QtWebEngine helpers + R engines) and kill it when it exceeds the
    # cap. Without this, a leak or wedge can consume all RAM and destabilize the
    # machine. The thread survives deaths and restarts (it always looks at the
    # *current* instance in `watched`) and records kills in watchdog_flag: the main
    # loop then reports an "rss-watchdog" death that is NOT attributed to a mutation
    # and gets no repro file (options cannot deterministically reproduce a cap kill).
    watchdog_flag = {"killed": False}
    watchdog_stop = threading.Event()
    # Set on launch (_arm_watchdog) and on every restart. The thread must not read
    # main's jasp_proc: that is only assigned once launch_ready returns, which can
    # take longer than the first tick, and the resulting NameError killed the thread.
    watched = {"proc": None}

    def _tree_pids(root_pid: int) -> list[int]:
        pids, frontier = [root_pid], [root_pid]
        while frontier:
            children = []
            for pid in frontier:
                try:
                    out = subprocess.run(["pgrep", "-P", str(pid)], capture_output=True, text=True, timeout=5)
                    children += [int(p) for p in out.stdout.split()]
                except Exception:
                    pass
            frontier = [c for c in children if c not in pids]
            pids += frontier
        return pids

    def _watchdog():
        scan_failures = 0
        while not watchdog_stop.is_set():
            time.sleep(10)
            proc = watched["proc"]
            if watchdog_stop.is_set() or proc is None or proc.poll() is not None:
                continue  # death/restart window: the main thread restarts, stay armed
            try:
                pid_list = ",".join(str(p) for p in _tree_pids(proc.pid))
                out = subprocess.run(["ps", "-o", "rss=,comm=", "-p", pid_list],
                                     capture_output=True, text=True, timeout=15)
                total_mb, breakdown = 0, []
                for line in out.stdout.splitlines():
                    parts = line.split(None, 1)
                    if not parts:
                        continue
                    rss_mb = int(parts[0]) // 1024  # ps rss is in KB on macOS and Linux
                    total_mb += rss_mb
                    if rss_mb > 100:
                        name = parts[1].strip().split("/")[-1] if len(parts) > 1 else "?"
                        breakdown.append(f"{name}={rss_mb}MB")
                scan_failures = 0
                if total_mb > cfg.max_tree_rss_mb:
                    log(f"WATCHDOG: JASP process tree at {total_mb}MB > cap {cfg.max_tree_rss_mb}MB "
                        f"({', '.join(breakdown)}) — killing it to protect the machine")
                    watchdog_flag["killed"] = True
                    shutdown_jasp(proc)
            except Exception as e:
                # Do not fail open silently: a systematic scan failure (missing
                # pgrep/ps, permissions, ...) would otherwise disable protection
                # for a whole unattended sweep. Log it prominently.
                scan_failures += 1
                if scan_failures in (1, 5) or scan_failures % 30 == 0:
                    log(f"WARNING: RSS watchdog scan failed {scan_failures}x in a row ({e}); "
                        f"memory protection may be inactive")

    def _arm_watchdog(proc) -> None:
        watched["proc"] = proc
        if cfg.max_tree_rss_mb > 0:
            threading.Thread(target=_watchdog, daemon=True).start()

    try:
        jasp_proc, client, port, url, jasp_log_path = launch_ready(
            cfg, "fuzztest", load_csv=True, on_started=_arm_watchdog)
    except (GateFailure, OSError) as e:
        log(f"FATAL: {e}")
        return 1

    records: list[dict] = []
    crashes: list[dict] = []
    totals: dict[str, int] = {}
    option_coverage: dict[str, dict] = {}
    #Per-run wall times grouped per analysis ("module/analysis" -> seconds), purely
    #observational: nothing here touches the RNG, so a given seed replays identically.
    analysis_timings: dict[str, list[float]] = {}
    creates_attempted = 0
    analysis_id: int | None = None

    def bump(cls: str) -> None:
        totals[cls] = totals.get(cls, 0) + 1

    def restart_after_death(where: str) -> bool:
        """With --restart-on-death: restart JASP after a death and continue the sweep.
        Returns True on success. Records the death in `crashes` either way."""
        nonlocal jasp_proc, port, url, analysis_id
        if not cfg.restart_on_death:
            return False
        log(f"RESTARTING JASP after death ({where}); sweep continues (occurrence recorded)")
        shutdown_jasp(jasp_proc)
        watchdog_flag["killed"] = False  # fresh instance: any later death is a new story
        analysis_id = None               # ids from the dead instance are meaningless now
        # Fresh port: the killed server's accepted sockets may sit in TIME_WAIT and a
        # same-port rebind can fail (EADDRINUSE), which would abort the sweep with a
        # bogus "restart failed". A fresh port cannot collide.
        port = cfg.port if cfg.port else find_free_port()
        url = f"http://127.0.0.1:{port}/rpc"
        client.direct.url = url
        jasp_proc = start_jasp(cfg.jasp_bin, port, jasp_log_path, cfg.jasp_extra_args)
        watched["proc"] = jasp_proc
        log(f"JASP pid {jasp_proc.pid} (restarted), log: {jasp_log_path}")
        try:
            wait_for_server(client, jasp_proc, cfg.startup_timeout)
            if client.mcp is not None:
                connect_mcp(client, url)  # closes the old stdio session, re-discovers for the new instance
            load_data(client, cfg.csv, expected_rows, expected_cols)
        except GateFailure as e:
            log(f"FATAL: restart failed: {e}")
            return False
        return True

    try:
        log("JASP RPC server is up.")

        by_type = _columns_by_type(client)
        pairs = collect_analyses(client, cfg.module, cfg.skip, cfg.skip_file)
        if not pairs:
            log("FATAL: modules_list returned no analyses")
            return 1

        # Expected-modules guard: a module that failed to load is silently invisible
        # to modules_list, which would shrink the sweep without anyone noticing.
        expected_modules = list(cfg.expected_modules)
        if cfg.expected_modules_file:
            with open(cfg.expected_modules_file) as f:
                for line in f:
                    line = line.split("#", 1)[0].strip()
                    if line:
                        expected_modules.append(line)
        missing_modules = sorted(set(expected_modules) - {m for m, _ in pairs})
        for m in missing_modules:
            log(f"RUN FAILURE: expected module missing from modules_list: {m} (module did not load?)")

        total_runs = len(pairs) * cfg.runs_per_analysis
        log(f"Fuzzing {len(pairs)} analyses x {cfg.runs_per_analysis} runs = {total_runs} runs...")

        done = 0
        analyses_done = 0
        consecutive_stuck = 0              # runs that never even got scheduled (engine queue wedged)
        t_start = time.time()
        # Options most recently *applied*, kept across analysis boundaries: a death is
        # usually discovered at the start of the NEXT analysis (the culprit's mutation
        # and its analysis_remove already completed), so blaming the analysis that is
        # about to run (and losing the repro to a None reset, as before) mis-attributed
        # the crash. prev_* names the mutation that was actually last in play.
        prev_mod: str | None = None
        prev_ana: str | None = None
        prev_mutation: dict | None = None
        sweep_stop = False  # a failed restart inside the runs loop aborts the whole sweep
        for module, analysis in pairs:
            if sweep_stop:
                break
            analyses_done += 1
            if jasp_proc.poll() is not None:
                if watchdog_flag["killed"]:
                    watchdog_flag["killed"] = False
                    detail = (f"RSS watchdog killed the JASP tree (> {cfg.max_tree_rss_mb}MB cap) around "
                              f"{module}/{analysis}; machine-protection kill, not attributable to a mutation")
                    crashes.append({"type": "rss-watchdog", "module": module, "analysis": analysis, "detail": detail})
                    log(f"FATAL: {detail}")
                else:
                    if prev_mod:
                        culprit_mod, culprit_ana = prev_mod, prev_ana
                        detail = (f"JASP process exited (code {jasp_proc.returncode}) at the boundary before "
                                  f"{module}/{analysis}; death most likely happened during "
                                  f"{culprit_mod}/{culprit_ana} (mutation or its removal)")
                    else:
                        culprit_mod, culprit_ana = module, analysis
                        detail = f"JASP process exited (code {jasp_proc.returncode}) before any mutation ran"
                    crashes.append({"type": "crash", "module": culprit_mod, "analysis": culprit_ana,
                                    "options": prev_mutation, "detail": detail})
                    log(f"FATAL: {detail}")
                    if prev_mutation is not None and cfg.report:
                        write_repro(cfg.report + ".repro.json", seed, culprit_mod, culprit_ana, cfg.csv, prev_mutation, detail)
                if not restart_after_death(f"boundary before {module}/{analysis}"):
                    break
                prev_mod = prev_ana = None
                prev_mutation = None
            try:
                creates_attempted += 1
                _, created = client.call("analysis_create", {"module": module, "analysis": analysis}, timeout_s=90)
                analysis_id = created.get("analysisId")
                defaults = created.get("options")
                option_meta = created.get("optionMeta")
                if analysis_id is None or not isinstance(defaults, dict):
                    records.append({"module": module, "analysis": analysis, "outcome": "create-failed"})
                    bump("create-failed")
                    continue
            except GateFailure as e:
                if jasp_proc.poll() is not None:
                    # Transport failure + dead process: the death is the finding, the failed
                    # create is just where it surfaced (same class as the boundary check
                    # above; the previous mutation batch or its removal is the likely trigger).
                    if prev_mod:
                        culprit_mod, culprit_ana = prev_mod, prev_ana
                        detail = (f"JASP process exited (code {jasp_proc.returncode}) during "
                                  f"{module}/{analysis} create; death most likely happened during "
                                  f"{culprit_mod}/{culprit_ana} (mutation or its removal)")
                    else:
                        culprit_mod, culprit_ana = module, analysis
                        detail = f"JASP process exited (code {jasp_proc.returncode}) during {module}/{analysis} create"
                    crashes.append({"type": "crash", "module": culprit_mod, "analysis": culprit_ana,
                                    "options": prev_mutation, "detail": detail})
                    log(f"FATAL: {detail}")
                    if prev_mutation is not None and cfg.report:
                        write_repro(cfg.report + ".repro.json", seed, culprit_mod, culprit_ana, cfg.csv, prev_mutation, detail)
                    if not restart_after_death(f"{module}/{analysis} create"):
                        break
                    continue
                records.append({"module": module, "analysis": analysis, "outcome": "create-failed", "detail": str(e)})
                bump("create-failed")
                analysis_id = None
                if cfg.fail_fast:
                    break
                continue

            label = f"[{analyses_done}/{len(pairs)}] {module}/{analysis}"
            # Coverage bookkeeping: every option name (defaults + meta-only) must be
            # mutated at least once across this analysis' runs; "blind" names have no
            # optionMeta kind and can only ever receive type-mismatched junk.
            names = list(dict.fromkeys(list(defaults.keys()) + list((option_meta or {}).keys())))
            # ".meta" is generated sidecar state on the wire, not a user-facing option:
            # it stays a fuzz target (junk .meta is still sent) but must not pollute the
            # blind-option metric, which exists to find *missed options*.
            blind = sorted(n for n in defaults.keys()
                           if n not in (".meta", ".filterIds")
                           and not (isinstance((option_meta or {}).get(n), dict) and (option_meta or {}).get(n, {}).get("kind")))
            coverage = option_coverage.setdefault(f"{module}/{analysis}",
                                                  {"names": sorted(names), "mutated": set(), "blind": blind})
            pending = deque(coverage_schedule(rng, names, cfg.runs_per_analysis))
            try:
                for i in range(cfg.runs_per_analysis):
                    done += 1
                    chunk = pending.popleft() if pending else None
                    if chunk is None and names:
                        chunk = [rng.choice(names)]  # safety net: more runs than scheduled chunks
                    options, mutated = mutate_options(rng, defaults, option_meta or {}, by_type, fields=chunk or [])
                    if rng.random() < 0.05:
                        # occasionally also attack the top-level contract itself: an unknown
                        # option key next to the real mutations (the payload stays fully
                        # fuzzed, so the coverage schedule is not starved by the attack).
                        options["__fuzz_unknown_option__"] = rng.choice([1, "x", None, {"deep": {"deeper": [LONG_STRING]}}])
                    coverage["mutated"].update(mutated)

                    # Fresh analysis per mutation: reusing one instance leaks server-side
                    # option state between runs, which makes outcomes (and hence the RNG
                    # stream via optionMetaDelta) irreproducible. create/remove per run is
                    # cheap and makes --seed truly replay a run.
                    try:
                        creates_attempted += 1
                        _, fresh = client.call("analysis_create", {"module": module, "analysis": analysis}, timeout_s=90)
                        fresh_id = fresh.get("analysisId")
                        if fresh_id is None:
                            raise GateFailure("analysis_create returned no analysisId")
                    except GateFailure as e:
                        if jasp_proc.poll() is not None:
                            # Transport failure + dead process: a crash, not a bland
                            # create failure - the current mutation batch is the likely
                            # trigger and gets the repro.
                            detail = (f"JASP process exited (code {jasp_proc.returncode}) during "
                                      f"{module}/{analysis} run {i + 1} create; the failed create is "
                                      f"where the death surfaced, this mutation batch is the likely trigger")
                            crashes.append({"type": "crash", "module": module, "analysis": analysis,
                                            "options": options, "detail": detail})
                            log(f"FATAL: {detail}")
                            if cfg.report:
                                write_repro(cfg.report + ".repro.json", seed, module, analysis, cfg.csv, options, detail)
                            if not restart_after_death(f"{module}/{analysis} run {i + 1} create"):
                                sweep_stop = True
                                break
                            continue
                        rec = {"module": module, "analysis": analysis, "run": i + 1,
                               "options": options, "outcome": "create-failed", "message": str(e)}
                        records.append(rec)
                        bump("create-failed")
                        continue

                    run_t0 = time.perf_counter()
                    try:
                        outcome, layer, res = run_one_mutation(client, fresh_id, options, cfg.timeout_per_run)
                    except GateFailure as e:
                        # Both layers failed; classify by the error codes in the message
                        # (JASP-side -32603 etc. mean JASP itself is still alive).
                        outcome = classify_failure(str(e))
                        res = {"message": str(e)}
                    finally:
                        #Wall time of the mutation run itself (create/remove excluded). Clock
                        #reading only: the RNG stream stays identical for a given seed.
                        run_duration_s = time.perf_counter() - run_t0
                        if jasp_proc.poll() is None:  # against a dead server this is pure spam
                            try:
                                client.call("analysis_remove", {"analysisId": fresh_id}, timeout_s=60)
                            except GateFailure as e:
                                log(f"WARNING: analysis_remove failed for {module}/{analysis}: {e}")

                    # A transport-level "crash" right after the RSS watchdog pulled the plug
                    # is machine protection, not a fuzz finding: relabel it so it is never
                    # blamed on (or repro'd from) the innocent current mutation.
                    if outcome == "crash" and watchdog_flag["killed"]:
                        watchdog_flag["killed"] = False
                        outcome = "rss-watchdog"
                        res = {"message": f"RSS watchdog killed the JASP tree (> {cfg.max_tree_rss_mb}MB cap) "
                                          f"while running {module}/{analysis}"}

                    rec = {"module": module, "analysis": analysis, "run": i + 1,
                           "options": options, "mutated": mutated, "outcome": outcome,
                           "duration_s": round(run_duration_s, 3),
                           "message": str(res.get("message") or (res.get("results") or {}).get("errorMessage", ""))[:300] if isinstance(res, dict) else ""}
                    records.append(rec)
                    bump(outcome)
                    analysis_timings.setdefault(f"{module}/{analysis}", []).append(run_duration_s)

                    prev_mod, prev_ana = module, analysis
                    prev_mutation = options if isinstance(options, dict) else None

                    if outcome in CRASH_CLASSES:
                        detail = rec.get("message") or outcome
                        crashes.append({"type": outcome, "module": module, "analysis": analysis,
                                        "options": options, "detail": detail})
                        log(f"{label} run {i + 1} ... {outcome.upper()}: {detail[:200]}")
                        if cfg.report and outcome != "rss-watchdog":
                            write_repro(cfg.report + ".repro.json", seed, module, analysis, cfg.csv, options, detail)
                        if restart_after_death(f"{module}/{analysis} run {i + 1}"):
                            consecutive_stuck = 0
                            continue
                        raise _StopFuzzing()

                    # Engine-queue wedge detector: a run that never even got scheduled
                    # ("stuck-empty") is how the audit-style wedges manifest. One can be
                    # transient saturation; several in a row mean the queue is wedged and
                    # every remaining run would just burn its timeout, so abort as a crash
                    # (the wedge is really-quite-broken and in one observed case was
                    # followed by a SIGABRT).
                    consecutive_stuck = consecutive_stuck + 1 if outcome == "stuck-empty" else 0
                    if consecutive_stuck >= cfg.max_consecutive_stuck:
                        detail = (f"engine queue wedged: {consecutive_stuck} consecutive runs never got "
                                  f"scheduled within {cfg.timeout_per_run:.0f}s each (last message: "
                                  f"{rec.get('message', '')[:150]})")
                        crashes.append({"type": "wedged", "module": module, "analysis": analysis,
                                        "options": options, "detail": detail})
                        log(f"{label} run {i + 1} ... WEDGED: {detail}")
                        if cfg.report:
                            write_repro(cfg.report + ".repro.json", seed, module, analysis, cfg.csv, options, detail)
                        if restart_after_death(f"{module}/{analysis} run {i + 1} (wedge)"):
                            consecutive_stuck = 0
                            continue
                        raise _StopFuzzing()

                    if outcome == "internal-error":
                        log(f"{label} run {i + 1} ... SUSPICIOUS internal error: {rec['message'][:150]}")
                    elif outcome.startswith("unexpected"):
                        log(f"{label} run {i + 1} ... SUSPICIOUS unexpected status: {outcome}")
                    elif outcome in ("validationError", "rejected", "fatalError") and cfg.verbose:
                        log(f"{label} run {i + 1} ... {outcome}: {rec['message'][:120]}")

                    if outcome.startswith("unexpected") and cfg.fail_fast:
                        break

                log(f"{label} ... done ({cfg.runs_per_analysis} runs)")
            except _StopFuzzing:
                break
            finally:
                # analysis_id may be None (create failed / a restart cleared it) and the
                # server may be dead — both cases would only produce warning spam.
                if analysis_id is not None and jasp_proc.poll() is None:
                    try:
                        client.call("analysis_remove", {"analysisId": analysis_id}, timeout_s=60)
                    except GateFailure as e:
                        log(f"WARNING: analysis_remove failed for {module}/{analysis}: {e}")
                analysis_id = None

        elapsed = time.time() - t_start

        # summary
        log("\n" + "=" * 70)
        log("OPTION FUZZ SUMMARY")
        log("=" * 70)
        log(f"SEED:               {seed}   (reproduce with --seed {seed})")
        log(f"Analyses fuzzed:    {analyses_done}  ({total_runs} runs planned, {elapsed:.0f}s)")
        for cls in sorted(totals):
            marker = "  <-- SUSPICIOUS" if cls == "internal-error" else ""
            log(f"  {cls:<20} {totals[cls]}{marker}")

        total_opts = sum(len(c["names"]) for c in option_coverage.values())
        mutated_opts = sum(len(c["mutated"]) for c in option_coverage.values())
        if total_opts:
            log(f"Option coverage:    {mutated_opts}/{total_opts} "
                f"({100.0 * mutated_opts / total_opts:.1f}%) of option names mutated at least once")
        blind_total = sum(len(c["blind"]) for c in option_coverage.values())
        if blind_total:
            blind_analyses = sum(1 for c in option_coverage.values() if c["blind"])
            log(f"Blind options:      {blind_total} option name(s) without an optionMeta kind in "
                f"{blind_analyses} analysis(es) - only ever poked blind (see option_coverage in the report)")

        if analysis_timings:
            slowest = sorted(analysis_timings.items(), key=lambda kv: sum(kv[1]) / len(kv[1]), reverse=True)[:5]
            log("Run timings (per analysis, wall time of the mutation runs):")
            for key, ts in slowest:
                log(f"  {key:<50} n={len(ts):<3} avg={sum(ts) / len(ts):6.2f}s max={max(ts):6.2f}s")

        if crashes:
            log(f"\nCRASH-CLASS FAILURES: {len(crashes)}")
            for c in crashes:
                log(f"  - [{c['type']}] {c['module']}/{c['analysis']}: {str(c.get('detail'))[:300]}")
        suspicious = [r for r in records
                      if r.get("outcome") == "internal-error" or str(r.get("outcome", "")).startswith("unexpected")]
        if suspicious:
            log(f"\nSuspicious outcomes: {len(suspicious)} (does not fail the run unless --strict)")
            for r in suspicious[:10]:
                log(f"  - {r['module']}/{r['analysis']} run {r.get('run')}: [{r['outcome']}] {r.get('message', '')[:200]}")

        # Run-level health: a sweep where nothing (or almost nothing) actually got
        # fuzzed must NOT pass, and neither may a connected-but-dead MCP layer.
        # (create-failed alone is tolerated per analysis; systemically it is a bug.)
        create_failed = totals.get("create-failed", 0)
        run_level_failures: list[str] = []
        if done == 0:
            run_level_failures.append("no mutations ran at all")
        if creates_attempted >= 10 and create_failed > max(5, 0.10 * creates_attempted):
            run_level_failures.append(
                f"analysis_create failed for {create_failed}/{creates_attempted} attempts "
                f"(> 10%): systemic create regression, not per-analysis flakiness")
        if client.mcp_layer_dead():
            run_level_failures.append(
                "jasp-mcp connected but never served a successful call "
                f"({client.mcp_failures} per-call failures forced the direct fallback): MCP layer broken")
        for m in missing_modules:
            run_level_failures.append(f"expected module missing from modules_list: {m} (module did not load?)")
        for msg in run_level_failures:
            log(f"RUN FAILURE: {msg}")
        log("=" * 70)

        if cfg.report:
            with open(cfg.report, "w") as f:
                json.dump({
                    "timestamp": datetime.datetime.now().isoformat(),
                    "seed": seed,
                    "runs_done": done,
                    "analyses_done": analyses_done,
                    "creates_attempted": creates_attempted,
                    "create_failed": create_failed,
                    "totals": totals,
                    "crashes": crashes,
                    "run_level_failures": run_level_failures,
                    "suspicious": [r for r in records if r.get("outcome") == "internal-error"],
                    "elapsed_s": round(elapsed, 1),
                    "analysis_timings": {
                        key: {"n": len(ts),
                              "avg_s": round(sum(ts) / len(ts), 3),
                              "max_s": round(max(ts), 3)}
                        for key, ts in analysis_timings.items()},
                    "option_coverage": {
                        key: {"total": len(c["names"]),
                              "mutated": sorted(c["mutated"]),
                              "never_mutated": sorted(set(c["names"]) - c["mutated"]),
                              "blind": c["blind"]}
                        for key, c in option_coverage.items()},
                    "records": records,
                }, f, indent=2)
            log(f"Report written to {cfg.report}")

        failed = bool(crashes) or (cfg.strict and bool(suspicious)) or bool(run_level_failures)
        return 1 if failed else 0

    except KeyboardInterrupt:
        log("\nInterrupted.")
        return 130
    except GateFailure as e:
        log(f"FATAL: {e}")
        return 1
    finally:
        watchdog_stop.set()
        if client.mcp is not None:
            client.mcp.close()
        shutdown_jasp(jasp_proc)


class _StopFuzzing(Exception):
    pass


def parse_args() -> argparse.Namespace:
    p = common_parser(__doc__)
    p.add_argument("--runs-per-analysis", type=int, default=8, help="mutations per analysis (default 8)")
    p.add_argument("--timeout-per-run", type=float, default=60, help="seconds per run incl. polling (default 60)")
    p.add_argument("--max-consecutive-stuck", type=int, default=3,
                   help="abort as wedged after this many consecutive runs that never got scheduled (default 3)")
    p.add_argument("--max-tree-rss-mb", type=int, default=6000,
                   help="kill the whole JASP process tree when its total RSS exceeds this many MB (0 disables; default 6000)")
    p.add_argument("--restart-on-death", action="store_true",
                   help="when the desktop dies or wedges, restart it and continue the sweep instead of aborting "
                        "(deaths are still recorded in the report; use for full-coverage sweeps of flaky crashes)")
    p.add_argument("--seed", type=int, default=None, help="RNG seed (default: fresh random, printed for reproduction)")
    p.add_argument("--strict", action="store_true", help="fail the run on -32603 internal errors too")
    p.add_argument("--verbose", action="store_true", help="log every tolerated outcome (validationError etc.)")
    p.add_argument("--repro", default=None, help="replay a failure recorded in a *.repro.json file")
    p.add_argument("--expected-modules", action="append", default=[],
                   help="module that must show up in modules_list; a missing one fails the run (repeatable)")
    p.add_argument("--expected-modules-file", default=None,
                   help="file with one expected module name per line (# comments allowed), like --expected-modules")
    args = p.parse_args()
    # 0 would wedge every run: after a clean `complete` the counter is 0 and
    # `0 >= 0` would trip the engine-queue detector on the very first analysis.
    args.max_consecutive_stuck = max(1, args.max_consecutive_stuck)
    return args


if __name__ == "__main__":
    sys.exit(main())
