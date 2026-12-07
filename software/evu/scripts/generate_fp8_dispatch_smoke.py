"""Generate an exact, model-free projection fixture for the FP8 dispatch guest."""

import argparse
from pathlib import Path
import struct


def fp32_bits(value):
    return struct.unpack(">I", struct.pack(">f", value))[0]


def array(stream, name, width, dimensions, entries):
    shape = "".join(f"[{size}]" for size in dimensions)
    print(f"static const uint{width}_t {name}{shape} ALIGN = {{", file=stream)
    for indices, word in entries:
        index = "".join(f"[{i}]" for i in indices)
        print(f"  {index} = 0x{word:x},", file=stream)
    print("};", file=stream)


def write_fixture(directory):
    # Each G128 has one nonzero activation and weight. +/-448 quantizes
    # with scale 1, and +/-1 weights have E4M3FN codes 0x38 and 0xb8.
    rows, groups, columns = 8, 24, 128
    directory.mkdir(parents=True, exist_ok=True)
    with (directory / "fixture.h").open("w") as full, (directory / "raw_fixture.h").open("w") as raw:
        def activation(r, g):
            return -448 if (r + g) % 2 else 448

        def weight_sign(c, g):
            return -1 if (c // 2 + g) % 2 else 1

        def residual(r, c):
            return -64 if (r + c) % 2 else 64

        # Products from all groups have the same sign for each output.
        # The BF16 endpoint rounds before adding the residual.
        def bf16(word):
            return (word + 0x7fff + ((word >> 16) & 1)) >> 16

        def expected(r, c, g, add):
            partial = (g + 1) * activation(r, 0) * weight_sign(c, 0)
            result = bf16(fp32_bits(partial))
            if add:
                rounded = struct.unpack(">f", struct.pack(">I", result << 16))[0]
                result = bf16(fp32_bits(rounded + residual(r, c)))
            return result

        array(full, "input", 16, (rows, groups, 128),
              (((r, g, g), fp32_bits(activation(r, g)) >> 16) for r in range(rows) for g in range(groups)))
        array(full, "weight", 8, (groups, columns, 128),
              (((g, c, g), 0xb8 if weight_sign(c, g) < 0 else 0x38)
               for g in range(groups) for c in range(columns)))
        array(full, "scales", 32, (groups,), (((g,), fp32_bits(1)) for g in range(groups)))
        array(full, "residual", 16, (rows, columns),
              (((r, c), fp32_bits(residual(r, c)) >> 16) for r in range(rows) for c in range(columns)))
        array(full, "gold", 16, (2, 2, rows, groups, columns),
              (((path, add, r, g, c), expected(r, c, g, add))
               for path in range(2) for add in range(2) for r in range(rows)
               for g in range(groups) for c in range(columns)))
        array(raw, "raw_input", 16, (rows, 128),
              (((r, 0), fp32_bits(activation(r, 0)) >> 16) for r in range(rows)))
        array(raw, "raw_weight", 8, (columns, 128),
              (((c, 0), 0xb8 if weight_sign(c, 0) < 0 else 0x38) for c in range(columns)))
        array(raw, "raw_scale", 32, (rows,), (((r,), fp32_bits(1)) for r in range(rows)))
        array(raw, "raw_gold", 32, (2, rows, columns),
              (((path, r, c), fp32_bits(activation(r, 0) * weight_sign(c, 0)))
               for path in range(2) for r in range(rows) for c in range(columns)))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    write_fixture(parser.parse_args().directory)
