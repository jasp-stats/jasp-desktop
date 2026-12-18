#!/usr/bin/env python3
"""Release-consistency gate: catches the version/bundle mismatches that block releases.

Checks (all four were live inconsistencies found during the 1.0 review):
  1. Every URL in Modules/remote-bundles.json carries the R version that
     Tools/CMake/R.cmake builds against - a mismatch makes JASP refuse every
     published module bundle (the R-4-5-2 vs R-4-6.2 blocker).
  2. Every platform key in remote-bundles.json has an entry for every module
     listed in Modules/modules-settings.json (common + extra, minus the dev-only
     test module).
  3. version.txt == CMake project VERSION == JASP_MIN_COMPAT_VERSION ==
     CITATION.cff version == flatpak appdata latest release == README citation.
Run in CI next to the build; exits non-zero on any drift.
"""
import json
import pathlib
import re
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent

errors = []

# ---- 1. R version: R.cmake vs remote-bundles.json ----------------------------
rcmake = (ROOT / "Tools/CMake/R.cmake").read_text()
r_version_match = re.search(r'set\s*\(\s*R_VERSION\s+"(\d+\.\d+\.\d+)"', rcmake)
if not r_version_match:
    errors.append("Tools/CMake/R.cmake: no set(R_VERSION ...) found")
else:
    r_version = r_version_match.group(1)
    r_tag = "R-" + r_version.replace(".", "-")
    bundles = json.loads((ROOT / "Modules/remote-bundles.json").read_text())
    for platform, entries in bundles.items():
        for entry in entries:
            url = entry.get("url", "")
            if r_tag not in url:
                errors.append(f"remote-bundles.json[{platform}]: URL not built for R {r_version}: {url.rsplit('/', 1)[-1]}")
            checksum = entry.get("checksum", "")
            if not re.fullmatch(r"[0-9a-f]{64}", checksum):
                errors.append(f"remote-bundles.json[{platform}]: missing/invalid sha256 for {url.rsplit('/', 1)[-1]}")

# ---- 2. module coverage per platform -----------------------------------------
settings = json.loads((ROOT / "Modules/modules-settings.json").read_text())
expected_modules = set(settings.get("common", [])) | set(settings.get("extra", []))
expected_modules.discard("jaspTestModule")  # dev-only module, excluded by design
if bundles:
    for platform, entries in bundles.items():
        covered = {re.match(r"jasp[A-Za-z]+", url.rsplit("/", 1)[-1]).group(0) for url in (e.get("url", "") for e in entries)}
        missing = expected_modules - covered
        if missing:
            errors.append(f"remote-bundles.json[{platform}]: no bundle for {sorted(missing)}")

# ---- 3. version identity ------------------------------------------------------
version_txt = (ROOT / "version.txt").read_text().strip()

cmake_root = (ROOT / "CMakeLists.txt").read_text()
project_version = re.search(r"project\s*\(\s*JASP\s+VERSION\s+(\d+\.\d+\.\d+)", cmake_root)
min_compat = re.search(r'set\s*\(\s*JASP_MIN_COMPAT_VERSION\s+"([^"]+)"', (ROOT / "Tools/CMake/JASP.cmake").read_text())
citation = re.search(r"^version:\s*(\S+)", (ROOT / "CITATION.cff").read_text(), re.MULTILINE)
appdata = (ROOT / "Tools/flatpak/org.jaspstats.JASP.appdata.xml").read_text()
appdata_version = re.search(r'<release version="([^"]+)"', appdata)
readme = re.search(r"JASP \(Version ([0-9.]+)\)", (ROOT / "README.md").read_text())

identities = {
    "version.txt": version_txt,
    "CMake project()": project_version.group(1) if project_version else None,
    "JASP_MIN_COMPAT_VERSION": min_compat.group(1) if min_compat else None,
    "CITATION.cff": citation.group(1) if citation else None,
    "flatpak appdata": appdata_version.group(1) if appdata_version else None,
    "README citation": readme.group(1) if readme else None,
}

if len(set(identities.values())) > 1:
    errors.append("version identities drift: " + ", ".join(f"{k}={v}" for k, v in identities.items()))

# ---- 4. no non-production OSF hosts in the sources -----------------------------
# The user's Basic auth header rides every OSFNAM request, so a hardcoded staging
# host in any call site silently ships credentials to a non-production machine.
# Found live in the 1.0 review: three users/me call sites pointed at
# staging2-api.osf.io while the login check and all table traffic used api.osf.io.
for source in sorted(ROOT.glob("Desktop/**/*.cpp")):
    if "staging" in source.read_text(errors="ignore"):
        errors.append(f"{source.relative_to(ROOT)}: references a staging OSF host")

if errors:
    print("RELEASE-CONSISTENCY CHECK FAILED:")
    for error in errors:
        print("  -", error)
    sys.exit(1)

print(f"release-consistency OK (R {r_version}, version {version_txt}, {sum(len(v) for v in bundles.values())} bundles)")