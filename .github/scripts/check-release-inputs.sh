#!/bin/bash
set -euo pipefail
test "$#" -eq 2 && test "$2" = repoconductor || exit 2
scripts=$(cd "$(dirname "$0")" && pwd -P)
py=${PYTHON:-python3.13}
version=$(PYTHON="$py" /bin/bash "$scripts/release-version.sh" "$1")
"$py" -IB "$scripts/../../ci/check_version.py" "v$version" --source "$1"
"$py" -IBS "$scripts/../../ci/test_release.py" -v
exec "$py" -IBS - "$scripts/release" <<'PY'
from pathlib import Path
import sys,unittest
here=Path(sys.argv[1]).resolve()
sys.path.insert(0,str(here))
suite=unittest.defaultTestLoader.discover(str(here),pattern="test_*.py")
result=unittest.TextTestRunner(verbosity=2).run(suite)
if not result.testsRun or not result.wasSuccessful() or result.skipped:
    raise SystemExit(1)
PY
