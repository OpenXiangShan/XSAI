"""Extract measured RTL cycles and the model comparison for three real RMSNorm rows."""
import argparse
import json
import re
from pathlib import Path
from statistics import mean


def summarize(raw):
    signature = "[HIDDEN-NORM] PASS rows=3 width=1024 errors=0"
    checks = re.search(r"checked_stores=(\d+) checked_completions=(\d+) pending=0\b", raw)
    if not checks or min(map(int, checks.groups())) <= 0 or signature not in raw or "HIT GOOD TRAP" not in raw:
        raise ValueError("incomplete hidden RMSNorm difftest")
    cycles, errors, ulps, model = {}, {}, {}, {}
    for row in ("input", "post", "final"):
        samples = [tuple(map(int, m)) for m in re.findall(
            rf"\[HIDDEN-NORM\] row={row} path=(\d+) sample=(\d+) cycles=(\d+) "
            r"different_from_model=(\d+) max_bf16_ulp=(\d+) path_mismatches=(\d+)", raw)]
        if [(p, s) for p, s, *_ in samples] != [(p ^ (s & 1), s) for s in range(3) for p in range(2)]:
            raise ValueError(f"missing or reordered samples for {row}")
        cycles[row] = {name: mean(c for p, s, c, *_ in samples if p == path and s > 0)
                       for path, name in enumerate(("expanded", "native"))}
        metrics = {(changed, ulp, mismatches) for _, _, _, changed, ulp, mismatches in samples}
        if len(metrics) != 1:
            raise ValueError("model comparison changed between runs")
        model[row], ulps[row], errors[row] = metrics.pop()
        if ulps[row] > 2 or errors[row]:
            raise ValueError(f"hidden RMSNorm numeric contract failed for {row}")
    return dict(roi="load seeds, eight partial sums, common FP32 rms factor, eight output tiles "
                "with BF16 gamma result, all stores and final drain", width=1024,
                mean_cycles=cycles, path_mismatches=errors, max_bf16_ulp=ulps,
                changed_model_codes=model, checked_stores=int(checks[1]),
                checked_completions=int(checks[2]), pending=0)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("log", type=Path)
    print(json.dumps(summarize(parser.parse_args().log.read_text()), indent=2))
