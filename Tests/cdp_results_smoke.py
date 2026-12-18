#!/usr/bin/env python3
"""CDP smoke test for the accessibility hardening of the JASP results page.

Standalone script (NOT wired into ctest): it attaches to an already-running
JASP over the Chrome DevTools Protocol and asserts four properties of the
rendered results document:

  1. every <th aria-label="..."> also has non-empty textContent (header text
     lives inside the cell again; the allowlist via --allow-empty-label is for
     labels that are legitimately decorative),
  2. zero duplicate id values in the document (per-table header-/cell- ids are
     namespaced; error-path DOM clones are stripped),
  3. no [aria-label] contains raw HTML entities ("&minus;1.200") or "<" tags
     (labels are derived from rendered text, not formatted HTML),
  4. at least one table[role="table"] exists and ArrowDown moves the focus
     between the narratable blocks of the a11y engine.

Usage
-----
1. Launch JASP headless with the WebEngine debugging port and a fixture that
   has rendered analyses (a Descriptives run with several tables is a good
   stress test for the id/label checks):

       ./build/Desktop/JASP -platform offscreen \
           --webEngineArgs --remote-debugging-port=9223 \
           /path/to/fixture.jasp

   (note: --remote-debugging-port must be passed after --webEngineArgs, see
   parsedarguments.cpp; any .jasp with results works as fixture)

2. Run this script against it:

       python3 Tests/cdp_results_smoke.py [--host 127.0.0.1] [--port 9223]
                                          [--url-substring index-jasp]
                                          [--wait 60]
                                          [--allow-empty-label LABEL] ...

Dependencies: Python 3 stdlib plus one of `websocket-client` (preferred) or
`websockets` for the CDP websocket transport.

Exit codes: 0 = all checks passed, 1 = one or more checks failed,
2 = could not connect to the debugging endpoint (also what argparse exits
with on a bad command line), 3 = missing websocket dependency.
"""

import argparse
import json
import re
import sys
import time
import urllib.request
from collections import Counter

ENTITY_RE = re.compile(r"&[a-zA-Z]+;")


class CdpWebsocketClient:
    """CDP transport over `websocket-client` (sync)."""

    def __init__(self, url):
        import websocket  # websocket-client

        self._timeout_exception = websocket.WebSocketTimeoutException
        self._ws = websocket.create_connection(url, timeout=10)
        self._ws.settimeout(1.0)  # recv loop granularity
        self._next_id = 0

    def evaluate(self, expression, timeout=20):
        self._next_id += 1
        request_id = self._next_id
        message = json.dumps({
            "id": request_id,
            "method": "Runtime.evaluate",
            "params": {"expression": expression, "returnByValue": True},
        })
        self._ws.send(message)

        deadline = time.time() + timeout
        while time.time() < deadline:
            try:
                raw = self._ws.recv()
            except (self._timeout_exception, TimeoutError, OSError):
                continue  # keep polling; the page emits events between replies
            data = json.loads(raw)
            if data.get("id") != request_id:
                continue  # ignore Runtime.* events
            if "error" in data:
                raise RuntimeError("CDP error: %s" % data["error"])
            result = data.get("result", {}).get("result", {})
            if result.get("subtype") == "error":
                raise RuntimeError("Page exception: %s" % result.get("description"))
            return result.get("value")
        raise TimeoutError("no response to Runtime.evaluate #%d" % request_id)

    def close(self):
        try:
            self._ws.close()
        except Exception:
            pass


class CdpWebsocketsClient:
    """CDP transport over the asyncio `websockets` package."""

    def __init__(self, url):
        import asyncio
        import websockets

        self._asyncio = asyncio
        self._loop = asyncio.new_event_loop()
        self._conn = self._loop.run_until_complete(
            websockets.connect(url, open_timeout=10))
        self._next_id = 0

    def evaluate(self, expression, timeout=20):
        asyncio = self._asyncio
        conn = self._conn

        async def run():
            self._next_id += 1
            request_id = self._next_id
            message = json.dumps({
                "id": request_id,
                "method": "Runtime.evaluate",
                "params": {"expression": expression, "returnByValue": True},
            })
            await conn.send(message)

            deadline = self._loop.time() + timeout
            while True:
                remaining = deadline - self._loop.time()
                if remaining <= 0:
                    raise TimeoutError(
                        "no response to Runtime.evaluate #%d" % request_id)
                raw = await asyncio.wait_for(conn.recv(), timeout=remaining)
                data = json.loads(raw)
                if data.get("id") != request_id:
                    continue  # ignore Runtime.* events
                if "error" in data:
                    raise RuntimeError("CDP error: %s" % data["error"])
                result = data.get("result", {}).get("result", {})
                if result.get("subtype") == "error":
                    raise RuntimeError(
                        "Page exception: %s" % result.get("description"))
                return result.get("value")

        return self._loop.run_until_complete(run())

    def close(self):
        try:
            self._loop.run_until_complete(self._conn.close())
        except Exception:
            pass
        finally:
            self._loop.close()


def open_cdp(url):
    """Return a CDP client, or None when no websocket package is available."""
    try:
        import websocket  # noqa: F401  (websocket-client)
        return CdpWebsocketClient(url)
    except ImportError:
        pass
    try:
        import websockets  # noqa: F401
        return CdpWebsocketsClient(url)
    except ImportError:
        return None


def find_results_target(host, port, url_substring, wait_seconds):
    """Poll /json until a target whose url contains url_substring shows up."""
    listing_url = "http://%s:%d/json" % (host, port)
    deadline = time.time() + wait_seconds
    last_error = None
    while time.time() < deadline:
        try:
            with urllib.request.urlopen(listing_url, timeout=5) as response:
                targets = json.loads(response.read().decode("utf-8"))
            for target in targets:
                if url_substring in target.get("url", ""):
                    return target
            last_error = "no target with url containing '%s' (have %d targets)" % (
                url_substring, len(targets))
        except Exception as exc:  # endpoint not up yet
            last_error = str(exc)
        time.sleep(1.0)
    raise ConnectionError(last_error or "debugging endpoint never answered")


EXPR_HEADER_LABELS = """
(() => Array.from(document.querySelectorAll("th[aria-label]")).map(th => ({
    label: th.getAttribute("aria-label"),
    text: th.textContent.trim()
})))()
"""

EXPR_ALL_IDS = """
(() => Array.from(document.querySelectorAll("[id]")).map(el => el.id))()
"""

EXPR_ALL_ARIA_LABELS = """
(() => Array.from(document.querySelectorAll("[aria-label]")).map(el => ({
    tag: el.tagName,
    label: el.getAttribute("aria-label")
})))()
"""

EXPR_BLOCK_NAVIGATION = """
(() => {
    const describe = el => el && el !== document
        ? el.tagName + "|" + (el.className || "") + "|" + (el.getAttribute("aria-label") || "")
        : null;
    const before = describe(document.activeElement);
    document.dispatchEvent(new KeyboardEvent("keydown", {key: "ArrowDown", bubbles: true, cancelable: true}));
    const first = describe(document.activeElement);
    document.dispatchEvent(new KeyboardEvent("keydown", {key: "ArrowDown", bubbles: true, cancelable: true}));
    const second = describe(document.activeElement);
    return {
        tables: document.querySelectorAll('table[role="table"]').length,
        before: before, first: first, second: second
    };
})()
"""


def check_header_labels(page, allow_empty_labels, failures):
    headers = page.evaluate(EXPR_HEADER_LABELS) or []
    empty = [h["label"] for h in headers if not h["text"]]
    offenders = [label for label in empty if label not in allow_empty_labels]
    print("check 1: %d <th aria-label> elements, %d with empty textContent"
          % (len(headers), len(empty)))
    if offenders:
        failures.append("th elements with empty textContent: %s" % offenders)
    else:
        print("check 1: PASS")


def check_duplicate_ids(page, failures):
    ids = page.evaluate(EXPR_ALL_IDS) or []
    duplicates = sorted(identifier for identifier, count in Counter(ids).items() if count > 1)
    print("check 2: %d id-carrying elements, %d duplicated id values"
          % (len(ids), len(duplicates)))
    if duplicates:
        failures.append("duplicate ids: %s" % duplicates)
    else:
        print("check 2: PASS")


def check_label_hygiene(page, failures):
    labels = page.evaluate(EXPR_ALL_ARIA_LABELS) or []
    offenders = [
        {"tag": entry["tag"], "label": entry["label"]}
        for entry in labels
        if ENTITY_RE.search(entry["label"] or "") or "<" in (entry["label"] or "")
    ]
    print("check 3: %d [aria-label] elements, %d with entities or tags"
          % (len(labels), len(offenders)))
    if offenders:
        failures.append("aria-labels containing entities/tags: %s" % offenders[:20])
    else:
        print("check 3: PASS")


def check_block_navigation(page, failures):
    state = page.evaluate(EXPR_BLOCK_NAVIGATION) or {}
    tables = state.get("tables", 0)
    print("check 4: %d table[role=table] elements; focus %r -> %r -> %r"
          % (tables, state.get("before"), state.get("first"), state.get("second")))
    problems = []
    if tables < 1:
        problems.append("no table[role=table] found (is the fixture loaded?)")
    if not state.get("first"):
        problems.append("first ArrowDown did not move focus into a block")
    elif state.get("first") == state.get("before"):
        problems.append("first ArrowDown did not move focus at all")
    if state.get("second") in (None, state.get("first")):
        problems.append("second ArrowDown did not move to another block")
    if problems:
        failures.extend(problems)
    else:
        print("check 4: PASS")


def main():
    parser = argparse.ArgumentParser(
        description="CDP smoke test for the JASP results page accessibility (see module docstring).")
    parser.add_argument("--host", default="127.0.0.1", help="CDP host (default 127.0.0.1)")
    parser.add_argument("--port", type=int, default=9223, help="CDP port (default 9223)")
    parser.add_argument("--url-substring", default="index-jasp",
                        help="select the DevTools target whose url contains this (default 'index-jasp')")
    parser.add_argument("--wait", type=int, default=60,
                        help="seconds to wait for the target to appear (default 60)")
    parser.add_argument("--allow-empty-label", action="append", default=[],
                        help="th aria-label that may legitimately have empty textContent (repeatable)")
    args = parser.parse_args()

    try:
        target = find_results_target(args.host, args.port, args.url_substring, args.wait)
    except ConnectionError as exc:
        print("FAIL: could not find the results page target: %s" % exc, file=sys.stderr)
        return 2

    ws_url = target.get("webSocketDebuggerUrl")
    if not ws_url:
        print("FAIL: target has no webSocketDebuggerUrl: %s" % target, file=sys.stderr)
        return 2

    page = open_cdp(ws_url)
    if page is None:
        print("FAIL: need the 'websocket-client' or 'websockets' package for the CDP transport",
              file=sys.stderr)
        return 3

    failures = []
    try:
        # Give the page a moment to finish its async loading/rendering before
        # the first assertion round.
        deadline = time.time() + args.wait
        while time.time() < deadline:
            if page.evaluate("document.querySelectorAll('[aria-label]').length") > 0:
                break
            time.sleep(1.0)

        check_header_labels(page, set(args.allow_empty_label), failures)
        check_duplicate_ids(page, failures)
        check_label_hygiene(page, failures)
        check_block_navigation(page, failures)
    except Exception as exc:
        print("FAIL: evaluation error: %s" % exc, file=sys.stderr)
        return 2
    finally:
        page.close()

    if failures:
        print("\nSMOKE FAILED (%d problem(s)):" % len(failures))
        for failure in failures:
            print("  - %s" % failure)
        return 1

    print("\nSMOKE PASSED: all checks OK")
    return 0


if __name__ == "__main__":
    sys.exit(main())
