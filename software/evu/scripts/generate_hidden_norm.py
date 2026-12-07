"""Export the three hidden-width RMSNorm rows for the last token of Qwen prefill."""
import argparse
import json
from pathlib import Path

import torch
from transformers import AutoModelForCausalLM


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for field in ("model", "tokens", "output"):
        parser.add_argument(field, type=Path)
    args = parser.parse_args()
    torch.set_num_threads(4)
    tokens = json.loads(args.tokens.read_text())[:32]
    assert len(tokens) == 32
    model = AutoModelForCausalLM.from_pretrained(args.model, local_files_only=True,
        torch_dtype=torch.bfloat16, attn_implementation="eager").eval()
    layer = model.model.layers[0]
    samples = {}

    def capture(name):
        def hook(module, inputs, output):
            assert module.variance_epsilon == 1.e-6
            samples[name] = (inputs[0][0, -1], module.weight, output[0, -1])
        return hook

    hooks = [norm.register_forward_hook(capture(name)) for name, norm in (
        ("input", layer.input_layernorm), ("post", layer.post_attention_layernorm),
        ("final", model.model.norm))]
    with torch.inference_mode():
        model(torch.tensor([tokens]), use_cache=False, logits_to_keep=1)
    for hook in hooks:
        hook.remove()
    lines = ["/* Qwen3-0.6B BF16 eager, prefill32, token position 31. */"]
    for slot, tensors in samples.items():
        for role, tensor in zip(("x", "gamma", "expected"), tensors, strict=True):
            assert tensor.dtype == torch.bfloat16 and tensor.shape == (1024,)
            assert torch.isfinite(tensor).all()
            codes = tensor.contiguous().view(torch.uint16).tolist()
            lines.append(f"static const uint16_t {slot}_{role}[1024] ALIGN = {{")
            for offset in range(0, 1024, 16):
                lines.append("  " + ", ".join(f"0x{x:04x}" for x in codes[offset:offset+16]) + ",")
            lines.append("};")
    args.output.write_text("\n".join(lines) + "\n")


if __name__ == "__main__":
    main()
