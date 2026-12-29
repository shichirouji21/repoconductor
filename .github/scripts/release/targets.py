"""The complete portable release matrix, independent of the build host."""

from dataclasses import dataclass
from pathlib import Path
import platform
import re


@dataclass(frozen=True)
class Target:
    runner: str
    system: str
    machine: str
    host: str


TARGETS = {
    "linux-arm64": Target("ubuntu-24.04-arm", "Linux", "aarch64", "linux-aarch64"),
    "linux-x64": Target("ubuntu-24.04", "Linux", "x86_64", "linux-x86_64"),
    "macos-arm64": Target("macos-15", "Darwin", "arm64", "darwin-aarch64"),
}


def native(system: str, machine: str) -> str:
    for name, spec in TARGETS.items():
        if (system, machine) == (spec.system, spec.machine):
            return name
    raise ValueError("unsupported release platform")


def check_host(target: str) -> None:
    if native(platform.system(), platform.machine()) != target:
        raise ValueError("release target does not match this host")


def check_header(path: Path, target: str) -> None:
    """Discriminate CPU and file type in a collected archive, without execution.

    Native loader and linkage checks are separate. A plausible header alone is
    never permission to execute a member.
    """
    with path.open("rb") as stream:
        header = stream.read(64)
    if target == "macos-arm64":
        if (len(header) >= 32 and header[:8] == bytes.fromhex("cffaedfe0c000001")
                and int.from_bytes(header[12:16], "little") == 2):
            return
    elif target in ("linux-arm64", "linux-x64"):
        if (len(header) == 64 and header.startswith(b"\x7fELF\x02\x01\x01")
                and int.from_bytes(header[16:18], "little") in (2, 3)
                and int.from_bytes(header[18:20], "little") == (183 if target == "linux-arm64" else 62)
                and int.from_bytes(header[20:24], "little") == 1):
            return
    raise ValueError(f"program header does not match platform: {path.name}")


def version(tag: str) -> str:
    number = r"(?:0|[1-9][0-9]*)"
    if type(tag) is not str or len(tag) > 80 or not re.fullmatch(rf"v{number}\.{number}\.{number}", tag):
        raise ValueError("expected a stable vMAJOR.MINOR.PATCH tag")
    return tag[1:]


def asset(tag: str, target: str) -> str:
    version(tag)
    if type(target) is not str or target not in TARGETS:
        raise ValueError("unexpected release target")
    return f"repoconductor-{tag}-{target}.tar.gz"


def assets(tag: str) -> set[str]:
    return {asset(tag, key) for key in TARGETS} | {"SHA256SUMS"}
