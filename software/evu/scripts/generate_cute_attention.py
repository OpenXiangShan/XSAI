"""Capture one real 8 x 128 attention tile at both model rounding boundaries."""
import argparse
import json
from pathlib import Path
from unittest.mock import patch

import torch
from transformers import AutoModelForCausalLM
from transformers.models.qwen3 import modeling_qwen3


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("model", "tokens", "output"):
        parser.add_argument(name, type=Path)
    args = parser.parse_args()
    tokens = json.loads(args.tokens.read_text())[:128]
    assert len(tokens) == 128
    torch.set_num_threads(4)
    model = AutoModelForCausalLM.from_pretrained(
        args.model, local_files_only=True, torch_dtype=torch.bfloat16, attn_implementation="eager"
    ).eval()
    first = model.model.layers[0].self_attn
    forward = modeling_qwen3.eager_attention_forward
    tensors = {}

    def capture(module, query, key, value, attention_mask, scaling, **kwargs):
        result, prob = forward(module, query, key, value, attention_mask, scaling, **kwargs)
        if module is first:
            q, k, v = query[0, 0, -8:], key[0, 0], value[0, 0]
            qk = (query[:, :1] @ key[:, :1].transpose(-2, -1))[0, 0, -8:]
            masked = qk * scaling + attention_mask[0, 0, -8:, :128]
            assert torch.equal(masked.float().softmax(dim=-1).bfloat16(), prob[0, 0, -8:])
            assert (masked[:, :120] > -1e9).all()
            assert ((masked < -1e9) == torch.triu(torch.ones(8, 128), diagonal=121).bool()).all()
            tensors.update(query=q, key=k, value=v, qk_ref=qk, prob_ref=prob[0, 0, -8:],
                           output_ref=result[0, -8:, 0])
            pv = prob[0, 0, -8:].double()
            tensors["pv_nearest"] = (pv @ v.double()).float()
            # Products of two BF16s are exact in binary32 for this fixture.
            # Cover the 128 terms and alignment/rounding of the CUTE tree.
            tensors["pv_bound"] = (pv.abs() @ v.double().abs() * (256 * 2**-24)).float()
            assert scaling == 128 ** -0.5
        return result, prob

    with torch.inference_mode(), patch.object(modeling_qwen3, "eager_attention_forward", capture):
        model(torch.tensor([tokens]), use_cache=False, logits_to_keep=1)
    with args.output.open("w") as out:
        print("/* Qwen3 layer 0, head 0, queries 120..127; token-major BF16. */", file=out)
        for name, tensor in tensors.items():
            rows, cols = tensor.shape
            assert cols == 128 and rows == (128 if name in ("key", "value") else 8)
            assert torch.isfinite(tensor).all()
            bits = tensor.element_size() * 8
            uint = torch.uint16 if bits == 16 else torch.uint32
            print(f"static const uint{bits}_t {name}[{rows}][{cols}] ALIGN = {{", file=out)
            for row in tensor.contiguous().view(uint).tolist():
                print("  {" + ",".join(f"0x{x:0{bits // 4}x}" for x in row) + "},", file=out)
            print("};", file=out)


if __name__ == "__main__":
    main()
