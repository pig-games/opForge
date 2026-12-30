"""Checks for the offline paired-coordinate model. No A6000 access."""
from struct import unpack_from
import unittest

from check_texture_xy import compare, prediction


class TextureCoordinates(unittest.TestCase):
    def test_selectors_change_only_the_predicted_byte(self):
        reads, writes = prediction(False), prediction(True)
        self.assertEqual(len(reads), 17704)
        self.assertEqual(len(writes), 17704)
        for group, (x, y) in enumerate(((0, 0), (5, 2), (15, 7), (3, 15))):
            start = 4 + 7 * 632 * group
            before = reads[start:start + 632]
            self.assertEqual(unpack_from(">6I", before, 608),
                             (x << 16, y << 16, 9 << 16, 11 << 16, 4, 268))
            self.assertEqual(before[528:], writes[start + 528:start + 632])
            for i, word in enumerate((0x3001, 0x3009, 0xB001, 0xB009, 0x3001, 0x3001)):
                offset = (9 if word & 8 else x) + 16 * (11 if word & 0x8000 else y)
                at = start + (i + 1) * 632
                dest = (547, 547, 547, 547, 531, 571)[i]
                read = bytearray(before)
                read[dest] = offset
                self.assertEqual(reads[at:at + 632], read)
                write = bytearray(writes[start:start + 632])
                write[4 + offset] = (0x5E, 0x5E, 0x5E, 0x5E, 0x7A, 0x7C)[i]
                self.assertEqual(writes[at:at + 632], write)

    def test_partial_or_changed_records_fail(self):
        for store in (False, True):
            raw = prediction(store)
            compare(store, raw)
            for changed in (raw[:-1], raw + bytes(1), prediction(not store)):
                with self.assertRaises(ValueError):
                    compare(store, changed)
            for byte in (0, 4, 8, 264, 272, 528, 532, 612, 628, 636 + 547, -1):
                damaged = bytearray(raw)
                damaged[byte] ^= 1
                with self.assertRaises(ValueError):
                    compare(store, damaged)


if __name__ == "__main__":
    unittest.main()
