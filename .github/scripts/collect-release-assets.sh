#!/bin/bash
set -euo pipefail
exec "${PYTHON:-python3.13}" -IB "$(dirname "$0")/release/workflow.py" job collect "$@"
