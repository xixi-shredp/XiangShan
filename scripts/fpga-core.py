#!/usr/bin/env python3
"""Generate the VPK180 Core and apply the three existing RTL adaptations."""
import argparse
import os
from pathlib import Path
import shutil
import subprocess
import tempfile


ROOT = Path(__file__).resolve().parent.parent
PATCHES = Path(__file__).resolve().parent / "fpga-rtl"
MODULES = ("array_256x88.sv", "Queue65540_BundleMap.sv", "TLFIFOFixer.sv")


def generate(output: Path, jobs: int, config: str) -> None:
    command = [
        os.environ.get("MILL", "mill"), "-i", "-j", str(jobs),
        "-Djvm-xmx=32G", "-Djvm-xss=32m", "xiangshan.runMain", "top.TopMain",
        "--target-dir", str(output), "--config", config,
        "--issue", "E.b", "--num-cores", "1", "--target", "systemverilog",
        "--firtool-opt",
        "-O=release --disable-annotation-unknown "
        "--lowering-options=explicitBitcast,disallowLocalVariables,disallowPortDeclSharing,locationInfoStyle=none",
        "--split-verilog", "--dump-fir", "--llc", "OpenLLC", "--fpga-platform",
        "--reset-gen", "--firtool-opt", "--ignore-read-enable-mem",
        "--firtool-opt", "--default-layer-specialization=disable",
    ]
    subprocess.run(command, cwd=ROOT, env={**os.environ, "NOOP_HOME": str(ROOT)}, check=True)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="new directory for the adapted RTL")
    parser.add_argument("--config", default="FpgaBackendV2NoL3NoRVVConfig",
                        choices=("FpgaBackendV2NoL3NoRVVConfig", "FpgaDefaultNoL3NoRVVConfig"))
    parser.add_argument("--jobs", type=int, default=12)
    parser.add_argument("--raw-rtl", type=Path, help="reuse an existing split RTL generation")
    args = parser.parse_args()

    output = args.output.resolve()
    if output.exists():
        parser.error(f"output already exists: {output}")
    output.parent.mkdir(parents=True, exist_ok=True)

    with tempfile.TemporaryDirectory(prefix=".fpga-rtl-", dir=output.parent) as temporary:
        work = Path(temporary)
        raw = work / "raw"
        if args.raw_rtl is None:
            generate(raw, args.jobs, args.config)
        else:
            raw = args.raw_rtl.resolve(strict=True)

        adapted = work / "rtl"
        adapted.mkdir()
        for source in sorted(raw.rglob("*")):
            if not source.is_file() or source.suffix not in {".v", ".sv"}:
                continue
            destination = adapted / source.name
            if destination.exists():
                parser.error(f"duplicate RTL filename: {source.name}")
            shutil.copy2(source, destination)
        for name in MODULES:
            subprocess.run(
                ["patch", "--batch", "--forward", "--fuzz=0", "--no-backup-if-mismatch",
                 name, str(PATCHES / f"{name}.patch")],
                cwd=adapted,
                check=True,
            )
        if not (adapted / "XSTop.sv").is_file():
            parser.error("XSTop.sv is missing from generated RTL")
        adapted.rename(output)


if __name__ == "__main__":
    main()
