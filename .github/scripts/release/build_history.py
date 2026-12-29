"""Private per-stage evidence in a dedicated single-threaded package process."""

from contextlib import contextmanager
import hashlib
import os
from pathlib import Path
import subprocess
import sys
import time

import archives
import identity
from gmp import need

BUILD = ("unpack", "tools", "linux", "toybox", "git", "crypto", "fido", "ssh", "copy", "gmp",
         "dashboard", "stage", "materials", "pack")
VERIFY = ("inspect", "curl", "negative", "relink", "runtime", "transport", "linux-loader", "restored")
ALL = BUILD + VERIFY


def expected(target):
    omitted = {"linux", "linux-loader"} if target == "macos-arm64" else {"gmp"}
    return [step for step in ALL if step not in omitted]


@contextmanager
def _combined(stream):
    sys.stdout.flush()
    sys.stderr.flush()
    saved = {}
    try:
        for fd in (1, 2):
            saved[fd] = os.dup(fd)
            os.dup2(stream.fileno(), fd)
        yield
    finally:
        try:
            sys.stdout.flush()
            sys.stderr.flush()
        finally:
            for fd, original in saved.items():
                os.dup2(original, fd)
                os.close(original)


@contextmanager
def stage(directory: Path, name: str):
    """Preserve raw bytes privately even for incomplete and interrupted stages."""
    need(name in ALL and directory.is_dir(), "unknown build stage or missing workspace")
    log = directory / (name + ".log")
    receipt = directory / (name + ".json")
    need(not os.path.lexists(receipt), "stage already attempted")
    with log.open("xb") as stream:
        info = dict(stage=name, start_ns=time.time_ns(), timeout=False, exit=None, failure=None)
        try:
            with _combined(stream):
                yield
            info["exit"] = 0
        except BaseException as error:
            info["failure"] = type(error).__name__
            info["timeout"] = isinstance(error, subprocess.TimeoutExpired)
            if isinstance(error, subprocess.CalledProcessError):
                info["exit"] = error.returncode
            raise
        finally:
            stream.flush()
            info.update(end_ns=time.time_ns(), log=archives.digest(log), size=archives.size(log))
            with receipt.open("xb") as output:
                output.write(identity.encode(info))


def read(directory, name):
    need(name in ALL, "invalid stage")
    info = identity.decode((directory / (name + ".json")).read_bytes())
    log = directory / (name + ".log")
    need(info["stage"] == name and archives.digest(log) == info["log"]
         and archives.size(log) == info["size"], "changed build log")
    return info


def validate(rows, names):
    need(type(rows) is list and len(rows) == len(names), "incomplete build history")
    previous = 0
    for name, info in zip(names, rows, strict=True):
        identity._fields(info, ("stage", "start_ns", "end_ns", "timeout", "exit", "failure", "log", "size"),
                         "build history")
        identity._hex(info["log"])
        for field in ("start_ns","end_ns"):
            identity._number(info[field], "stage timestamp")
        need(type(info["size"]) is int and 0 <= info["size"] <= 1 << 30 and info["stage"] == name
             and type(info["exit"]) is int and info["exit"] == 0 and info["timeout"] is False
             and info["failure"] is None and previous <= info["start_ns"] <= info["end_ns"],
             "failed, missing or unordered verification stage")
        previous = info["end_ns"]


def sequence(directory, names):
    rows = [read(directory, name) for name in names]
    validate(rows,names)
    return rows
