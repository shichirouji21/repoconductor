#!/bin/bash
set -euo pipefail
py=${PYTHON:-python3.13}
release="$(dirname "$0")/release"
case "${1:-}" in
  draft|attach) exec "$py" -IB "$release/workflow.py" job "$@" ;;
  resolve-tag)
    test "$#" -eq 3
    exec "$py" -IB - "$release" "$2" "$3" <<'PY'
import sys
from pathlib import Path
sys.path.insert(0, str(Path(sys.argv[1]).resolve()))
import release_control
print(release_control.resolve_tag(sys.argv[2],sys.argv[3]).source)
PY
    ;;
  *) exit 2 ;;
esac
