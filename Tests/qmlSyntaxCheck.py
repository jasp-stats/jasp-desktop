#!/usr/bin/env python3
"""
Syntax-check every .qml file under the given roots with a real QML parser
(QtQml via PySide6), independent of whether the app actually instantiates the
file: lazily-loaded windows (EnginesWindow, PlotEditor, ...) otherwise only
fail when the user opens them - or on another machine's build.

Only syntax-class errors fail the check ("Expected token `}'", duplicate
properties, ...). Everything else (unresolvable imports, missing context
properties, creation errors) is expected noise for a bare engine and ignored.

Usage:  python3 Tests/qmlSyntaxCheck.py [rootDir ...]      (default: repo QML dirs)
        python3 Tests/qmlSyntaxCheck.py --file path/to/file.qml
Exit 0 = all clean, 1 = syntax errors found.
"""
import os
import sys
import re

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtGui import QGuiApplication
from PySide6.QtQml import QQmlEngine, QQmlComponent
from PySide6.QtCore import QUrl

SYNTAX_RE = re.compile(
	r"Expected token|Unexpected token|Syntax error|Duplicate property|Property value set multiple times",
	re.IGNORECASE)


def check_file(engine, path):
	try:
		component = QQmlComponent(engine, QUrl.fromLocalFile(path))
	except Exception as e:  # engine-level failure is not a file problem
		return []
	problems = []
	for e in component.errors():
		if SYNTAX_RE.search(e.description() or ""):
			problems.append(f"{path}:{e.line()}: {e.description()}")
	return problems


def main():
	args = sys.argv[1:]
	files = []
	if "--file" in args:
		idx = args.index("--file")
		files = args[idx + 1:]
	else:
		roots = args
		if not roots:
			repo = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
			roots = [os.path.join(repo, "Desktop", "components"),
					 os.path.join(repo, "QMLComponents", "components"),
					 os.path.join(repo, "Tests", "qmlTests"),
					 os.path.join(repo, "Resources"),
					 os.path.join(repo, "SyntaxInterface")]
		for root in roots:
			for dirpath, _dirnames, filenames in os.walk(root):
				for name in filenames:
					if name.endswith(".qml"):
						files.append(os.path.join(dirpath, name))

	app = QGuiApplication([])  # noqa: F841 - QML engine needs an app object
	engine = QQmlEngine()

	failures = []
	checked = 0
	for path in sorted(set(files)):
		if not os.path.exists(path):
			continue
		checked += 1
		failures.extend(check_file(engine, os.path.abspath(path)))

	for line in failures:
		print("qmlSyntaxCheck: FAIL -", line)
	print(f"qmlSyntaxCheck: checked {checked} qml files, {len(failures)} syntax error(s)")
	return 1 if failures else 0


if __name__ == "__main__":
	sys.exit(main())
