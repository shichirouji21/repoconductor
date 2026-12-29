"""Lossless transport for a separately retained record.

Dispatch carries the original proof and job metadata. Only large file lists
are elided. Reconstruct them from the observed assets and check against the
independently supplied digest of the *full* original record before use.
"""

import argparse
from copy import deepcopy
import hashlib
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import identity


def validate(envelope: dict, expected_run: dict) -> None:
    """Check structure only. This never establishes trust in the contents."""
    identity.validate_run(expected_run)
    identity._validate_record(envelope, compact=True)
    if envelope["run"]["attempt"] != 1:
        raise ValueError("expected first attempt")
    if envelope["run"] != expected_run:
        raise ValueError("wrong retained run identity")


def compact(record: dict) -> dict:
    identity._validate_record(record)
    result = deepcopy(record)
    for receipt in result["receipts"]:
        raw = identity.encode(receipt.pop("files"))
        receipt["files_sha256"] = hashlib.sha256(raw).hexdigest()
    validate(result, record["run"])
    return result


def restore(envelope: dict, digest: str, expected_run: dict, bundle: Path, work: Path) -> dict:
    """Reconstruct an original record using only freshly verified files."""
    validate(envelope, expected_run)
    identity._hex(digest)
    record = identity._check_bytes(envelope, bundle, work, compact=True)
    return identity.read_record(identity.encode(record), digest, expected_run)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="action", required=True)
    for name in ("compact", "restore"):
        command = commands.add_parser(name)
        command.add_argument("expected_run", type=Path)
        command.add_argument("input", type=Path)
        command.add_argument("digest")
        if name == "restore":
            command.add_argument("bundle", type=Path)
            command.add_argument("work", type=Path)
    args = parser.parse_args()
    try:
        run = identity.decode(identity._read(args.expected_run))
        raw = identity._read(args.input)
        if args.action == "compact":
            result = compact(identity.read_record(raw, args.digest, run))
        else:
            result = restore(identity.decode(raw), args.digest, run, args.bundle, args.work)
    except (OSError, ValueError) as error:
        sys.exit(f"invalid release evidence: {error}")
    sys.stdout.buffer.write(identity.encode(result))


if __name__ == "__main__":
    main()
