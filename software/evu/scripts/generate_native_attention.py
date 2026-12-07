"""Capture layer-zero BF16 QK, PV and Q/K RMSNorm gamma operands from Qwen3 eager."""
import argparse
import json
import struct
from pathlib import Path
from unittest.mock import patch

import torch
from transformers import AutoModelForCausalLM
from transformers.models.qwen3 import modeling_qwen3


def ordered_bits(a, b):
    value = 0.0
    for x, y in zip(a.float().tolist(), b.float().tolist(), strict=True):
        value = struct.unpack("<f", struct.pack("<f", value + x * y))[0]
    return struct.unpack("<I", struct.pack("<f", value))[0]


def main():
    args = argparse.ArgumentParser(description=__doc__)
    for field in ("model", "tokens", "output"):
        args.add_argument(field, type=Path)
    args.add_argument("--norm-inputs", type=Path, help="also export the two BF16 rows before RMSNorm")
    paths = args.parse_args()
    torch.set_num_threads(4)
    model = AutoModelForCausalLM.from_pretrained(
        paths.model, local_files_only=True, torch_dtype=torch.bfloat16, attn_implementation="eager"
    ).eval()
    tokens = json.loads(paths.tokens.read_text())[:32]
    sample = {}
    norm_inputs = {}
    attention = model.model.layers[0].self_attn
    original = modeling_qwen3.eager_attention_forward

    def norm_hook(prefix):
        def forward(module, inputs, output):
            row = inputs[0][0, 31, 0].float()
            norm_inputs[prefix] = inputs[0][0, 31, 0].detach()
            inv = torch.rsqrt(row.square().mean() + module.variance_epsilon)
            sample[prefix + "_normalized"] = (row * inv).bfloat16()
            sample[prefix + "_gamma"] = module.weight
            sample[prefix + "_result"] = output[0, 31, 0]
            assert torch.equal(sample[prefix + "_normalized"] * module.weight, sample[prefix + "_result"])
        return forward

    def capture(module, query, key, value, attention_mask, scaling, **kwargs):
        output, probabilities = original(module, query, key, value, attention_mask, scaling, **kwargs)
        if module is attention:
            sample["qk_a"], sample["qk_b"] = query[0, 0, 31], key[0, 0, 7]
            sample["pv_a"], sample["pv_b"] = probabilities[0, 0, 31], value[0, 0, :, 0]
            scores = query[:, :1] @ key[:, :1].transpose(-2, -1)
            sample["qk_model"] = scores[0, 0, 31, 7].reshape(1)
            sample["pv_model"] = output[0, 31, 0, :1]
        return output, probabilities

    hooks = [getattr(attention, name + "_norm").register_forward_hook(norm_hook(name)) for name in ("q", "k")]
    with torch.inference_mode(), patch.object(modeling_qwen3, "eager_attention_forward", capture):
        model(torch.tensor([tokens]), use_cache=False, logits_to_keep=1)
    for hook in hooks:
        hook.remove()
    if paths.norm_inputs:
        raw = ["/* Qwen3-0.6B BF16, layer 0, prefill32 token 31, head 0 before RMSNorm. */"]
        for prefix, row in norm_inputs.items():
            codes = row.contiguous().view(torch.uint16).tolist()
            assert len(codes) == 128
            raw.append(f"static const uint16_t {prefix}_row[128] ALIGN = {{")
            for offset in range(0, 128, 8):
                raw.append("  " + ", ".join(f"0x{x:04x}" for x in codes[offset:offset+8]) + ",")
            raw.append("};")
        paths.norm_inputs.write_text("\n".join(raw) + "\n")
    lines = ["/* Qwen3-0.6B BF16, eager prefill32, layer 0, head 0, query token 31. */"]
    for name, values in sample.items():
        assert values.dtype == torch.bfloat16 and torch.isfinite(values).all()
        codes = values.contiguous().view(torch.uint16).tolist()
        lines.append(f"static const uint16_t {name}[{len(codes)}] ALIGN = {{")
        for offset in range(0, len(codes), 8):
            lines.append("  " + ", ".join(f"0x{x:04x}" for x in codes[offset:offset+8]) + ",")
        lines.append("};")
    for prefix in ("qk", "pv"):
        result = ordered_bits(sample[prefix + "_a"], sample[prefix + "_b"])
        lines.append(f"static const uint32_t {prefix}_ordered = 0x{result:08x};")
    paths.output.write_text("\n".join(lines) + "\n")


if __name__ == "__main__":
    main()
