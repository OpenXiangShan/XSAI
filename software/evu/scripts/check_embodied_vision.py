"""Check one complete same-guest XSAI/NEMU replay and save its measurements."""
import argparse
import hashlib
import json
import re
from pathlib import Path


def digest(path):
    result = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b""):
            result.update(block)
    return result.hexdigest()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for arg in ["log", "emu", "reference", "guest", "output"]:
        parser.add_argument(arg, type=Path)
    args = parser.parse_args()
    log = args.log.read_text(errors="replace")
    pattern = (r"\[VISION\] round=(\d+) mode=(\d+) words=(\d+) mismatch=(\d+) changed=(\d+) "
               r"guards=(\d+) flags=(\d+) cycles=(\d+)")
    rows = [list(map(int, row)) for row in re.findall(pattern, log)]
    expected_order = [(round_, (round_ + pos) % 3) for round_ in range(3) for pos in range(3)]
    if [tuple(row[:2]) for row in rows] != expected_order:
        raise ValueError(f"Missing or reordered guest run: {rows}")
    for round_, mode, words, mismatch, changed, guards, flags, cycles in rows:
        if ((words, mismatch, changed, guards, flags) != (1176, 0, 471 if mode == 1 else 0, 0, int(mode != 2))
                or cycles <= 0):
            raise ValueError(f"Invalid result for round {round_}, mode {mode}")
    counters = re.search(r"checked_stores=(\d+) checked_completions=(\d+) pending=(\d+)", log)
    if not counters or "[VISION] PASS" not in log or "HIT GOOD TRAP" not in log:
        raise ValueError("Missing difftest summary, software PASS or GOOD TRAP")
    stores, completed, pending = map(int, counters.groups())
    if stores <= 0 or completed <= 0 or pending != 0:
        raise ValueError(f"Incomplete difftest: {counters[0]}")
    names = ["evu_exact_divide", "evu_reciprocal", "scalar_table"]
    cycles = {name: [row[-1] for row in rows if row[1] == mode] for mode, name in enumerate(names)}
    result = {
        "status": "passed", "words_per_run": 1176, "cycles": cycles,
        "warm_mean_cycles": {name: sum(values[1:])/2 for name, values in cycles.items()},
        "words_different_from_model": dict(zip(names, [0, 471, 0])),
        "checked_stores": stores, "checked_completions": completed, "pending": pending,
        "sha256": {name: digest(getattr(args, name)) for name in ["log", "emu", "reference", "guest"]},
    }
    args.output.write_text(json.dumps(result, indent=2) + "\n")
    print(json.dumps(result))


if __name__ == "__main__":
    main()
