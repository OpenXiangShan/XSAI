"""Prepare one unscaled BF16 B tile for CUTE's 8 x 128 x 32 matrix operation."""
import argparse
import math
from pathlib import Path
import struct


# FP formats contain only finite codes. Their sign is independent of magnitude.
FLOAT_LAYOUT = {"MXFP4": (2, 1), "NVFP4": (2, 1), "MXE2M3": (2, 3), "MXE3M2": (3, 2)}
FORMATS = ("MXINT4", *FLOAT_LAYOUT)


def raw_bf16(fmt, code):
    if fmt == "MXINT4":
        value = (code ^ 8) - 8
    else:
        exp_bits, frac_bits = FLOAT_LAYOUT[fmt]
        exp_mask = (1 << exp_bits) - 1
        exp = (code >> frac_bits) & exp_mask
        frac = code & ((1 << frac_bits) - 1)
        bias = (1 << (exp_bits - 1)) - 1
        mantissa = frac + ((1 << frac_bits) if exp else 0)
        value = math.ldexp(mantissa, max(exp, 1) - bias - frac_bits)
        if code >> (exp_bits + frac_bits):
            value = -value
    return struct.unpack("<I", struct.pack("<f", value))[0] >> 16


def prepare_weight_tile(payload, fmt, columns):
    """Input is N tightly packed output-channel rows, each one G16/G32 block."""
    if fmt not in FORMATS or not 1 <= columns <= 128:
        raise ValueError("expected a supported format and 1..128 output columns")
    k = 16 if fmt == "NVFP4" else 32
    is_fp6 = fmt in ("MXE2M3", "MXE3M2")
    stride = k if is_fp6 else k // 2
    if len(payload) != columns * stride:
        raise ValueError(f"expected {columns * stride} packed bytes, got {len(payload)}")
    table = [raw_bf16(fmt, code) for code in range(64 if is_fp6 else 16)]
    tile = bytearray(128 * 32 * 2)
    for column in range(columns):
        row = payload[column * stride : (column + 1) * stride]
        for index in range(k):
            if is_fp6:
                code = row[index] & 63
            else:
                code = (row[index // 2] >> (4 * (index % 2))) & 15
            struct.pack_into("<H", tile, (column * 32 + index) * 2, table[code])
    return bytes(tile)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("format", choices=FORMATS)
    parser.add_argument("columns", type=int, help="active output channels, 1..128")
    parser.add_argument("input", type=Path, help="packed payload, without block scales")
    parser.add_argument("output", type=Path, help="8192-byte little-endian BF16 tile")
    args = parser.parse_args()
    try:
        tile = prepare_weight_tile(args.input.read_bytes(), args.format, args.columns)
    except ValueError as error:
        parser.error(str(error))
    args.output.write_bytes(tile)


if __name__ == "__main__":
    main()
