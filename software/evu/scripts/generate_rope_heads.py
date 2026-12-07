"""Export the first Q and K head of token 1 in a Qwen3 BF16 prefill."""
import argparse
import json
from pathlib import Path
from unittest.mock import patch

import torch
from transformers import AutoModelForCausalLM
from transformers.models.qwen3 import modeling_qwen3


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("model", type=Path)
    parser.add_argument("tokens", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    torch.set_num_threads(4)
    model = AutoModelForCausalLM.from_pretrained(
        args.model, local_files_only=True, torch_dtype=torch.bfloat16, attn_implementation="eager"
    ).eval()
    token_ids = json.loads(args.tokens.read_text())[:32]
    original = modeling_qwen3.apply_rotary_pos_emb
    sample = {}

    def capture(q, k, cos, sin, *rest, **kw):
        result = original(q, k, cos, sin, *rest, **kw)
        if not sample:
            for name, table in (("cos64", cos), ("sin64", sin)):
                row = table[0, 1]
                assert row.shape == (128,) and torch.equal(row[:64], row[64:])
                sample[name] = row[:64]
            for name, vec in zip(("query", "key", "query_rotated", "key_rotated"), (q, k, *result)):
                sample[name] = vec[0, 0, 1]
        return result

    with torch.inference_mode(), patch.object(modeling_qwen3, "apply_rotary_pos_emb", capture):
        model(torch.tensor([token_ids]), use_cache=False, logits_to_keep=1)
    lines = ["/* Qwen3-0.6B BF16, prefill32, layer 0, token index 1, head 0. */"]
    for name, tensor in sample.items():
        assert tensor.dtype == torch.bfloat16 and torch.isfinite(tensor).all()
        codes = tensor.contiguous().view(torch.uint16).tolist()
        lines.append(f"static const uint16_t {name}[{len(codes)}] ALIGN = {{")
        for start in range(0, len(codes), 8):
            lines.append("  " + ", ".join(f"0x{x:04x}" for x in codes[start:start + 8]) + ",")
        lines.append("};")
    args.output.write_text("\n".join(lines) + "\n")


if __name__ == "__main__":
    main()
