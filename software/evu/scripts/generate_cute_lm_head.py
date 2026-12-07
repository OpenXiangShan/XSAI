"""Capture eight BF16 hidden rows and the 128-token vocabulary tile containing the last argmax."""
import argparse
import json
from pathlib import Path

import torch
from transformers import AutoModelForCausalLM


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("model", "tokens", "output"):
        parser.add_argument(name, type=Path)
    args = parser.parse_args()
    torch.set_num_threads(4)
    model = AutoModelForCausalLM.from_pretrained(
        args.model, local_files_only=True, torch_dtype=torch.bfloat16, attn_implementation="eager"
    ).eval()
    capture = []
    hook = model.lm_head.register_forward_pre_hook(lambda _, operands: capture.append(operands[0].detach()))
    tokens = json.loads(args.tokens.read_text())[:32]
    with torch.inference_mode():
        logits = model(torch.tensor([tokens]), logits_to_keep=8, use_cache=False).logits[0]
        assert logits.dtype == torch.bfloat16 and logits.shape == (8, 151936) and len(capture) == 1
        top = int(logits[-1].argmax())
        start = top // 128 * 128
        hidden = capture[0][0]
        weights = model.lm_head.weight[start:start+128]
        absolute = hidden.double().abs() @ weights.double().T.abs()
        nearest = hidden.double() @ weights.double().T
    hook.remove()
    with args.output.open("w") as out:
        print(f"enum {{ VOCAB_START={start}, EXPECTED_TOP={top} }};", file=out)
        for name, tensor in [("hidden", hidden), ("weight", weights), ("target", logits[:, start:start+128]),
                             ("nearest", nearest.float()), ("bound", (absolute * (2048 * 2**-24)).float())]:
            assert torch.isfinite(tensor).all()
            width = tensor.element_size() * 8
            rows, cols = tensor.shape
            dtype = torch.uint16 if width == 16 else torch.uint32
            print(f"static const uint{width}_t {name}[{rows}][{cols}] ALIGN = {{", file=out)
            for row in tensor.contiguous().view(dtype).tolist():
                print("  {" + ",".join(f"0x{x:x}" for x in row) + "},", file=out)
            print("};", file=out)


if __name__ == "__main__":
    main()
