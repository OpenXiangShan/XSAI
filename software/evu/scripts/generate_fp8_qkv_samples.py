"""Regenerate fp8_qkv_group_samples.h from a layer-0 capture and FP8 checkpoint."""
import argparse
from pathlib import Path
import torch
from safetensors import safe_open

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument('captures', type=Path, help='PyTorch first-layer x/y captures')
parser.add_argument('weights', type=Path, help='Qwen3-0.6B-FP8 model.safetensors')
args = parser.parse_args()
captures = torch.load(args.captures, weights_only=True, map_location='cpu')
base = 'model.layers.0.self_attn'
x = captures[base + '.q_proj']['x'][0, 0, :128].contiguous()
assert all(torch.equal(x, captures[f'{base}.{p}_proj']['x'][0, 0, :128]) for p in ('k', 'v'))
assert x.dtype == torch.bfloat16
scale = x.float().abs().amax() / 448
assert torch.isfinite(scale) and scale > 0
q = (x.float() / scale).clamp(-448, 448).to(torch.float8_e4m3fn)


def emit(kind, name, values):
    values = values.reshape(-1).tolist()
    print(f'static const {kind} {name}[{len(values)}] __attribute__((aligned(64))) = {{')
    for start in range(0, len(values), 16):
        print('  ' + ', '.join(f'0x{v:x}' for v in values[start:start+16]) + ',')
    print('};')
print('/* Qwen3-0.6B, layer 0, token 0, K=0..127, channel 0 of Q/K/V. */')
emit('uint16_t', 'x_bf16', x.view(torch.uint16))
emit('uint8_t', 'expected_payload', q.view(torch.uint8))
emit('uint32_t', 'expected_scale', scale.reshape(1).view(torch.uint32))
with safe_open(args.weights, framework='pt') as checkpoint:
    for p in ('q', 'k', 'v'):
        name = f'{base}.{p}_proj.weight'
        w = checkpoint.get_tensor(name)[0, :128].contiguous()
        sw = checkpoint.get_tensor(name + '_scale_inv')[0, 0].float()
        target = ((q.float().double() * w.float().double()).sum().float() * scale * sw)
        emit('uint8_t', p + '_codes', w.view(torch.uint8))
        emit('uint32_t', p + '_scale', sw.reshape(1).view(torch.uint32))
        emit('uint32_t', p + '_answer', target.reshape(1).view(torch.uint32))
