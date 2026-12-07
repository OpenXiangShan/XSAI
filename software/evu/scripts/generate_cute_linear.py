"""Use BF16 captured activations and official blocked FP8 weights for a full-K tile."""
import argparse
from pathlib import Path

import torch
from safetensors import safe_open


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for field in ("captures", "checkpoint", "output"):
        parser.add_argument(field, type=Path)
    parser.add_argument("op", choices=["qkv", "o", "gate_up", "down"])
    args = parser.parse_args()
    torch.set_num_threads(4)
    family = "self_attn" if args.op in ("qkv", "o") else "mlp"
    names = {"qkv": ["q", "k", "v"], "gate_up": ["gate", "up"]}.get(args.op, [args.op])
    names = [f"model.layers.0.{family}.{name}_proj" for name in names]
    capture = torch.load(args.captures, map_location="cpu", weights_only=True)
    x = capture[names[0]]["x"][0, :8]
    assert all(torch.equal(x, capture[name]["x"][0, :8]) for name in names)
    groups = x.shape[1] // 128
    x = x.reshape(8, groups, 128).transpose(0, 1).contiguous()
    sx = x.float().abs().amax(dim=2) / 448
    assert (sx > 0).all() and x.dtype == torch.bfloat16
    codes = (x.float() / sx[:, :, None]).clamp(-448, 448).to(torch.float8_e4m3fn)
    with safe_open(args.checkpoint, framework="pt", device="cpu") as model:
        weights = torch.stack([model.get_tensor(n + ".weight")[:128].reshape(128, groups, 128)
                               .transpose(0, 1).view(torch.uint8) for n in names], dim=1).contiguous()
        sw = torch.stack([model.get_tensor(n + ".weight_scale_inv")[0].float()
                          for n in names], dim=1).contiguous()
    a, w = codes.float().double(), weights.view(torch.float8_e4m3fn).float().double()
    dots = torch.einsum("grk,gpnk->gprn", a, w)
    scales = sx[:, None, :, None].double() * sw[:, :, None, None].double()
    ideal = (dots * scales).sum(dim=0)
    absolute = torch.einsum("grk,gpnk->gprn", a.abs(), w.abs()) * scales.abs()
    # Each G128 includes a rounded CUTE dot and two FP32 multiplications.
    # Sequential FP32 accumulation adds at most 'groups' further roundings.
    bound = (absolute.sum(dim=0) * ((256 + 2 + groups) * 2**-24)).float()
    buffers = {
        "model_input": x.transpose(0, 1).contiguous().view(torch.uint16), "code_ref": codes.view(torch.uint8),
        "sx_ref": sx.view(torch.uint32), "weight": weights, "ws": sw.view(torch.uint32),
        "ref": ideal.float().view(torch.uint32), "bound": bound.view(torch.uint32),
    }
    with args.output.open("w") as out:
        print(f'#define LINEAR_OP "{args.op}"\n#define LINEAR_GROUPS {groups}\n#define LINEAR_PROJ {len(names)}', file=out)
        for name, tensor in buffers.items():
            width = tensor.element_size() * 8
            print(f"static const uint{width}_t {name}[{tensor.numel()}] ALIGN = {{", file=out)
            values = tensor.flatten().tolist()
            for i in range(0, len(values), 32):
                print("  " + ",".join(f"0x{x:x}" for x in values[i:i+32]) + ",", file=out)
            print("};", file=out)


if __name__ == "__main__":
    main()
