"""Install authenticated compilers only in the private, disposable build tree."""

import argparse
import os
from pathlib import Path
import shutil
import subprocess
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import sources
import targets


def run(argv, cwd):
    print("run", *argv, flush=True)
    subprocess.run(argv, cwd=cwd, stdin=subprocess.DEVNULL, check=True)


def compiler(target: str, root: Path) -> None:
    targets.check_host(target)
    spec = sources.lock(target)
    for tool, directory in (("ghc-", "compiler"), ("cabal-install-", "cabal-bin")):
        [name] = [k for k, s in spec.items() if s["kind"] == "tool" and k.startswith(tool)]
        sources.extract(root / "inputs" / name, root / directory, spec[name]["sha256"])
    [build] = (root / "compiler").iterdir()
    if not build.name.startswith("ghc-9.10.3-") or build.is_symlink() or not build.is_dir():
        raise ValueError("unexpected compiler distribution layout")
    prefix = root / "ghc"
    prefix.mkdir()
    run(["./configure", f"--prefix={prefix}"], build)
    run(["make", "-j1", "install"], build)
    for exe, home, expected in (("ghc", "ghc/bin", "9.10.3"), ("cabal", "cabal-bin", "3.18.1.0")):
        path = root / home / exe
        if shutil.which(exe) != str(path) or not path.resolve(strict=True).is_relative_to(root / home):
            raise ValueError(f"{exe} did not resolve to the private toolchain")
        if subprocess.check_output([path, "--numeric-version"], cwd=root).strip() != expected.encode():
            raise ValueError(f"wrong {exe} version")
    run(["ghc", "--info"], root)
    run(["ghc-pkg", "list", "--global"], root)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("step", choices=["compiler"])
    parser.add_argument("target", choices=targets.TARGETS)
    parser.add_argument("root", type=Path)
    args = parser.parse_args()
    root = args.root
    if (root.resolve(strict=True) != root or root.stat().st_uid != os.getuid()
            or root.stat().st_mode & 0o077):
        raise ValueError("need a private build root")
    compiler(args.target, root)


if __name__ == "__main__":
    main()
