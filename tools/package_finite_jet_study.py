"""Deterministic USTAR for isolated exact finite jet mathematics."""
import hashlib
import io
import json
import pathlib
import sys
import tarfile

ROOT = pathlib.Path(__file__).resolve().parents[1]
FILES = (
    "LICENSE",
    "docs/exact-finite-jet-study.md",
    "math/finite-jet.lisp",
    "math/jet-cli.lisp",
    "math/jet-receipt.lisp",
    "math/test-finite-jet.lisp",
)


def package():
    files = {path: (ROOT / path).read_bytes() for path in FILES}
    manifest = {p: hashlib.sha256(v).hexdigest() for p, v in sorted(files.items())}
    files["MANIFEST.json"] = (
        json.dumps(manifest, sort_keys=True, separators=(",", ":")) + "\n"
    ).encode("ascii")
    out = io.BytesIO()
    with tarfile.open(fileobj=out, mode="w", format=tarfile.USTAR_FORMAT) as tar:
        for name, data in sorted(files.items()):
            item = tarfile.TarInfo(name)
            item.size = len(data)
            item.mode = 0o644
            item.uid = item.gid = item.mtime = 0
            item.uname = item.gname = ""
            tar.addfile(item, io.BytesIO(data))
    return out.getvalue()


if __name__ == "__main__":
    if len(sys.argv) != 2:
        raise SystemExit("usage: package_finite_jet_study.py OUTPUT.tar")
    data = package()
    pathlib.Path(sys.argv[1]).write_bytes(data)
    print(f"{hashlib.sha256(data).hexdigest()} {len(data)} bytes")
