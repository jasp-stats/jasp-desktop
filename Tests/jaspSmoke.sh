#!/bin/zsh
#
# Launch smoke for the JASP desktop application: the app must start, load its
# QML without errors, and stay alive.
#
#     Tests/jaspSmoke.sh [path-to-JASP-binary]
#
# The binary defaults to <repo>/build/Desktop/JASP. The app runs with
# -platform offscreen (no display needed); the script waits for the main
# window's QML to load, then checks the log for load errors. Exit 0 = pass.
#
# Deliberately uses no `timeout` or other GNU tooling (macOS has none): the
# app is backgrounded and killed by pid. Run this after any QML or UI-adjacent
# change - the QML test suite never instantiates DataPanel.qml, so a broken
# tab bar passes every QML test while the application cannot even start.

REPO_DIR=$(dirname "$0")/..
JASP_BIN="${1:-$REPO_DIR/build/Desktop/JASP}"
LOG=$(mktemp /tmp/jasp-smoke.XXXXXXXX)

if [ ! -x "$JASP_BIN" ]; then
	echo "jaspSmoke: FAIL - '$JASP_BIN' is not executable (build the JASP target first)"
	exit 1
fi

# Syntax-check every qml file before launching: the app only parses a file when it
# instantiates it, so a broken lazily-loaded window (the engines window, the plot
# editor, ...) starts fine and only fails when the user opens it. Skipped when
# PySide6 is not available on this machine.
if python3 -c "import PySide6" > /dev/null 2>&1; then
	if ! python3 "$REPO_DIR/Tests/qmlSyntaxCheck.py"; then
		echo "jaspSmoke: FAIL - QML syntax errors (see above)"
		exit 1
	fi
else
	echo "jaspSmoke: NOTE - PySide6 not available, skipping the qml syntax check"
fi

"$JASP_BIN" -platform offscreen > "$LOG" 2>&1 &
APP_PID=$!

# Wait (at most ~30s) for the main window's QML, or an early death.
READY_MARKER="QML loaded, url: 'qrc:/components/JASP/Widgets/MainWindow.qml'"
READY=no
for i in {1..60}; do
	if ! kill -0 "$APP_PID" 2>/dev/null; then
		echo "jaspSmoke: FAIL - the application died before the main window loaded:"
		tail -15 "$LOG"
		rm -f "$LOG"
		exit 1
	fi
	if grep -q "$READY_MARKER" "$LOG" 2>/dev/null; then
		READY=yes
		break
	fi
	sleep 0.5
done

# Give the remaining windows a moment to load, then check for QML load errors.
sleep 2
ERROR_PATTERNS="Could not load QML|Type .* unavailable|Incomplete binding|uncaught exception|ReferenceError|TypeError"
ERRORS=$(grep -cE "$ERROR_PATTERNS" "$LOG")

if kill -0 "$APP_PID" 2>/dev/null; then
	kill "$APP_PID" 2>/dev/null
	sleep 1
fi
kill -9 "$APP_PID" 2>/dev/null

if [ "$READY" = "no" ]; then
	echo "jaspSmoke: FAIL - the main window never finished loading:"
	tail -15 "$LOG"
	rm -f "$LOG"
	exit 1
fi

if [ "$ERRORS" != "0" ]; then
	echo "jaspSmoke: FAIL - $ERRORS QML load error(s):"
	grep -E "$ERROR_PATTERNS" "$LOG"
	rm -f "$LOG"
	exit 1
fi

echo "jaspSmoke: PASS (app started, main window QML loaded, 0 load errors)"
rm -f "$LOG"
exit 0
