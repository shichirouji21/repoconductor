#!/bin/bash
set -euo pipefail
test "$#" -eq 1
exec "${PYTHON:-python3.13}" -IB - "$1" <<'PY'
from pathlib import Path
import re,sys
entries = re.findall(r"^version:[ \t]*([0-9]+\.[0-9]+\.[0-9]+)[ \t]*$",
                     (Path(sys.argv[1]) / "repoconductor.cabal").read_text(), re.MULTILINE)
if entries != ["2.0.0"]:
    raise SystemExit("missing, repeated or unexpected package version")
print(entries[0])
PY
