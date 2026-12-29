#!/bin/bash
set -euo pipefail
test "$#" -eq 6
exec "${PYTHON:-python3.13}" -IB "$(dirname "$0")/release/native_job.py" package "$@"
