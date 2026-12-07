"""Build the first Qwen3 layer's BF16 gate/up fixture for one token."""
import argparse
from pathlib import Path

import torch


def write_vector(stream, name, tensor):
    words = tensor.contiguous().view(torch.uint16).tolist()
    print(f"static const uint16_t {name}[SILU_WIDTH] __attribute__((aligned(64))) = {{", file=stream)
    for index in range(0, len(words), 12):
        print("  " + ", ".join(f"0x{w:04x}" for w in words[index:index + 12]) + ",", file=stream)
    print("};", file=stream)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("capture", type=Path)
    parser.add_argument("header", type=Path)
    args = parser.parse_args()
    layer = torch.load(args.capture, map_location="cpu", weights_only=True)
    tensors = [layer["model.layers.0.mlp." + name][field] for name, field in
               (("gate_proj", "y"), ("up_proj", "y"), ("down_proj", "x"))]
    for tensor in tensors:
        assert tensor.dtype == torch.bfloat16 and tensor.shape == (1, 32, 3072)
        assert torch.isfinite(tensor).all()
    gate, up, captured = [tensor[0, 0] for tensor in tensors]
    x = gate.double()
    ideal = (x / (1 + torch.exp(-x))).to(torch.bfloat16)
    assert torch.equal((ideal * up).view(torch.uint16), captured.view(torch.uint16))
    with args.header.open("w") as output:
        print("/* Qwen3-0.6B, layer 0, token 0 of prefill32. */", file=output)
        print(f"enum {{ SILU_WIDTH = {gate.numel()} }};", file=output)
        for name, tensor in (("gate", gate), ("up", up), ("ideal_mid", ideal), ("captured_out", captured)):
            write_vector(output, name, tensor)


if __name__ == "__main__":
    main()
