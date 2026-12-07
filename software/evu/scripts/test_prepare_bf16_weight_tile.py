import struct
import unittest

from prepare_bf16_weight_tile import prepare_weight_tile


class WeightTileTest(unittest.TestCase):
    def test_integer_zero_and_signed_nibbles(self):
        tile = prepare_weight_tile(bytes([0x80, 0xf7]) * 16, "MXINT4", 2)
        self.assertEqual(len(tile), 8192)
        self.assertEqual(struct.unpack_from("<4H", tile), (0, 0xc100, 0x40e0, 0xbf80))
        self.assertEqual(tile[:64], tile[64:128])
        self.assertEqual(tile[128:], bytes(8192 - 128))

    def test_fp4_signed_zero_and_nv_padding(self):
        for fmt, k in (("MXFP4", 32), ("NVFP4", 16)):
            tile = prepare_weight_tile(bytes([0x18, 0xf7]) * (k // 4), fmt, 1)
            self.assertEqual(struct.unpack_from("<4H", tile), (0x8000, 0x3f00, 0x40c0, 0xc0c0))
            self.assertEqual(tile[k * 2:], bytes(8192 - k * 2))

    def test_fp6_subnormal_max_and_signed_zero(self):
        for fmt, minimum, maximum in (("MXE2M3", 0x3e00, 0x40f0),
                                      ("MXE3M2", 0x3d80, 0x41e0)):
            tile = prepare_weight_tile(bytes([0xe0, 1, 31, 63]) * 8, fmt, 1)
            self.assertEqual(struct.unpack_from("<4H", tile), (0x8000, minimum, maximum, maximum | 0x8000))

    def test_invalid_shape_and_size(self):
        for columns, data in ((0, b""), (129, bytes(129 * 16)), (1, bytes(15)), (1, bytes(17))):
            with self.assertRaises(ValueError):
                prepare_weight_tile(data, "MXINT4", columns)


if __name__ == "__main__":
    unittest.main()
