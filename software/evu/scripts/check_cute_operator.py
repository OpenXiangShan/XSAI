"""Check a completed CUTE/EVU guest log and return its cycle measurements."""
import argparse
import json
import re
from pathlib import Path


def require(condition, message):
    if not condition:
        raise ValueError(message)


def parse(log, op):
    text = log.read_text(errors="replace")
    require("MMA reference model backend: CPU" in text and "MMA verification:" in text, "missing MMA checker")
    require("HIT GOOD TRAP" in text, "missing good trap")
    require(not re.search("HIT BAD TRAP|MMA verification error|Assertion failed|Mismatch for|ABORT at", text),
            "failure in RTL/difftest")
    diff = re.search(r"checked_stores=(\d+) checked_completions=(\d+) pending=(\d+)\b", text)
    require(diff and int(diff[1]) > 0 and int(diff[2]) > 0 and int(diff[3]) == 0, "incomplete EVU difftest")
    tag = {"attention": "CUTE-ATTN", "lm_head": "CUTE-LM"}.get(op, "CUTE-LINEAR")
    records = re.findall(rf"\[{tag}\] ([^\r\n]+)", text)
    k, projections = {"attention": (128, 1), "qkv": (1024, 3), "o": (2048, 1),
                      "gate_up": (1024, 2), "down": (3072, 1), "lm_head": (1024, 1)}[op]
    expected_mmac = {"attention": 8, "lm_head": 32}.get(op, k // 64 * projections)
    require(any(s.startswith("PASS ") and f"mmacc_per_run={expected_mmac}" in s for s in records), "missing guest pass")
    samples, deltas = [], []
    stages = {"attention": ["qk", "softmax", "pv", "pack"], "lm_head": ["matrix", "pack"]}.get(
        op, ["encode", "matrix", "epilogue"])
    for record in records:
        if "sample=" not in record:
            continue
        fields = dict(re.findall(r"(\w+)=(-?\w+)", record))
        if op == "attention":
            require(all(int(fields[name]) == 0 for name in ["qk_diff", "prob_diff", "pv_err", "mask_err"]),
                    "attention output check failed")
            deltas.append(int(fields["out_diff"]))
        elif op == "lm_head":
            require(int(fields["errors"]) == 0 and 0 <= int(fields["top"]) - int(fields["tile_start"]) < 128,
                    "vocabulary logits failed")
            deltas.append(int(fields["model_diff"]))
        else:
            require(fields["op"] == op and int(fields["errors"]) == 0 and
                    (int(fields["k"]), int(fields["projections"])) == (k, projections),
                    "linear fixture or output check failed")
        sample = {key: int(fields[key]) for key in ["sample", "total", *stages]}
        sample["other"] = sample["total"] - sum(sample[key] for key in stages)
        require(all(sample[key] > 0 for key in stages) and sample["other"] >= 0, "invalid stage cycles")
        samples.append(sample)
    require([s["sample"] for s in samples] == [-1, 0, 1], "expected warmup and two timed samples")
    result = dict(operator=op, rows=8, columns_per_projection=128, k=k, projections=projections,
                  mmacc_per_run=expected_mmac, checked_stores=int(diff[1]), checked_completions=int(diff[2]),
                  pending=0, samples=samples,
                  warm_mean={key: (samples[1][key] + samples[2][key]) / 2 for key in ["total", *stages, "other"]})
    if op == "attention":
        require(len(set(deltas)) == 1, "BF16 comparison varies between runs")
        witness = re.findall(r"\[CUTE-PV\] ([^\r\n]+)", text)
        require(len(witness) == deltas[0], "expected a witness for each BF16 difference")
        result.update(model_bf16_context_differences=deltas[0], witnesses=witness)
    elif op == "lm_head":
        require(len(set(deltas)) == 1, "vocabulary differences vary between runs")
        result.update(model_bf16_logit_differences=deltas[0], top=int(fields["top"]), tile_start=int(fields["tile_start"]))
    return result


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("log", type=Path)
    parser.add_argument("operator", choices=["attention", "qkv", "o", "gate_up", "down", "lm_head"])
    args = parser.parse_args()
    print(json.dumps(parse(args.log, args.operator), indent=2))
