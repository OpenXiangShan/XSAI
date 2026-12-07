"""Capture a full-vocabulary Qwen3 BF16 model's top logit and the two K=1024 operands."""
import argparse
import json
from pathlib import Path

import torch
from transformers import AutoModelForCausalLM

from generate_native_attention import ordered_bits


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for field in ("model", "tokens", "output"):
        parser.add_argument(field, type=Path)
    paths = parser.parse_args()
    tokens = json.loads(paths.tokens.read_text())[:32]
    assert len(tokens) == 32
    torch.set_num_threads(4)
    model = AutoModelForCausalLM.from_pretrained(
        paths.model, local_files_only=True, torch_dtype=torch.bfloat16, attn_implementation="eager"
    ).eval()
    captured = []
    hook = model.lm_head.register_forward_pre_hook(lambda _, args: captured.append(args[0][0, -1]))
    with torch.inference_mode():
        logits = model(torch.tensor([tokens]), use_cache=False, logits_to_keep=1).logits[0, -1]
        assert logits.dtype == torch.bfloat16 and len(captured) == 1
        idx = int(logits.argmax())
        result = int(logits[idx].view(torch.uint16))
        hidden = captured[0]
        weight = model.lm_head.weight[idx]
        assert hidden.shape == weight.shape == (1024,) and model.lm_head.bias is None
        ordered = ordered_bits(hidden, weight)
    hook.remove()
    lines = [f"/* Qwen3-0.6B BF16, last token of prefill32, full vocabulary argmax {idx}. */",
             f"enum {{ lm_vocab = {logits.numel()}, lm_token = {idx}, lm_model = 0x{result:04x} }};",
             f"static const uint32_t lm_ordered = 0x{ordered:08x};"]
    for name, operand in (("hidden", hidden), ("weight", weight)):
        assert operand.dtype == torch.bfloat16 and torch.isfinite(operand).all()
        words = operand.contiguous().view(torch.uint16).tolist()
        lines.append(f"static const uint16_t lm_{name}[1024] ALIGN = {{")
        for start in range(0, len(words), 12):
            lines.append("  " + ", ".join(f"0x{word:04x}" for word in words[start:start+12]) + ",")
        lines.append("};")
    paths.output.write_text("\n".join(lines) + "\n")
    print(f"vocab={logits.numel()} token={idx} model_bf16={result:04x} ordered_fp32={ordered:08x}")


if __name__ == "__main__":
    main()
