"""Compile CI Failure Doctor and gate detector-only downloads on a scan."""

import argparse
import re
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
LOCK = ROOT / ".github/workflows/ci-doctor.lock.yml"
COMPILER_VERSION = "v1.4.8"
ACTION_SHA = "77d9990c6365a3aec005be071518ac236abafce5"
SETUP_STEPS = (
    "Download container images",
    "Install AWF binary",
    "Setup Node.js",
    "Install GitHub Copilot CLI",
)
SCAN_NEEDED = "        if: steps.detection_guard.outputs.run_detection == 'true'\n"


def guard_setup(workflow):
    before, _, remaining = workflow.partition("\n  detection:\n")
    detection, separator, after = remaining.partition("\n  safe_outputs:\n")
    if not separator:
        raise ValueError("Expected detection and safe_outputs jobs")

    steps = re.split(r"(?=^      - name: )", detection, flags=re.MULTILINE)
    names = [step.partition("\n")[0].removeprefix("      - name: ") for step in steps]
    guard = "Check if detection needed"
    if any(names.count(name) != 1 for name in (*SETUP_STEPS, guard)):
        raise ValueError("Unexpected gh-aw detector setup steps")
    for name in SETUP_STEPS:
        index = names.index(name)
        heading, _, body = steps[index].partition("\n")
        if re.search(r"^        if:", body, re.MULTILINE):
            raise ValueError(f"Unexpected existing condition on {name}")
        steps[index] = heading + "\n" + SCAN_NEEDED + body

    # gh-aw pulls the detector images before it knows whether a scan is needed.
    download = names.index(SETUP_STEPS[0])
    guard_index = names.index(guard)
    if download + 1 != guard_index:
        raise ValueError("Expected the detection guard immediately after the image pull")
    steps[download], steps[guard_index] = steps[guard_index], steps[download]
    return before + "\n  detection:\n" + "".join(steps) + separator + after


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--compiler", help="Path to a standalone gh-aw compiler (default: gh aw)")
    parser.add_argument("--refresh-stop-time", action="store_true")
    args = parser.parse_args()
    compiler = [args.compiler] if args.compiler else ["gh", "aw"]
    version = subprocess.check_output([*compiler, "--version"], cwd=ROOT, text=True)
    if version.strip() != f"gh aw version {COMPILER_VERSION}":
        parser.error(f"Install gh-aw {COMPILER_VERSION} before compiling CI Doctor")
    command = [
        *compiler,
        "compile",
        "ci-doctor",
        "--strict",
        "--validate",
        "--action-mode",
        "action",
        "--action-tag",
        ACTION_SHA,
    ]
    if args.refresh_stop_time:
        command.append("--refresh-stop-time")

    original = LOCK.read_bytes()
    try:
        subprocess.run(command, cwd=ROOT, check=True)
        LOCK.write_bytes(guard_setup(LOCK.read_text(encoding="utf-8")).encode("utf-8"))
    except (Exception, KeyboardInterrupt):
        LOCK.write_bytes(original)
        raise


if __name__ == "__main__":
    main()
