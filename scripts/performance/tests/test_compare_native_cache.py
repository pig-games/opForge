import struct
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parents[1]))
import compare_native_cache as cache


def metadata(rows, key=b"abc"):
    program = b""
    if rows is not None:
        body = b"mod\0" + key.ljust(4, b"\0") + bytes(4) + rows
        program = struct.pack(">4s6I", b"CFP2", 28 + len(body), len(key), 3, 0, 1, len(rows)) + body
    start = 60 + 4 + 280 + 40
    data = bytearray(start)
    struct.pack_into(">4s5I", data, 0, b"OIC3", start + len(program), 0, 4, 1, 1)
    struct.pack_into(">I", data, 48, len(program))
    return data + program


class NativeCacheComparison(unittest.TestCase):
    def test_compare_objects_and_capture_independently_of_build_key(self):
        with tempfile.TemporaryDirectory() as directory:
            left, right = (Path(directory) / name for name in ("left", "right"))
            for root in (left, right):
                root.mkdir()
                (root / "module.ofm").write_bytes(b"object")
                (root / "module.ofi").write_bytes(metadata(b"rows"))
            marker = right / "module.ofi"
            marker.write_bytes(metadata(b"rows", b"xyz"))
            self.assertEqual(cache.compare(left, right, 1), 4)
            for rows in (b"Rows", b"", None):
                marker.write_bytes(metadata(rows))
                with self.assertRaisesRegex(ValueError, "configuration rows differ"):
                    cache.compare(left, right, 1)
            marker.unlink()
            with self.assertRaisesRegex(ValueError, "different .ofi"):
                cache.compare(left, right, 1)
            marker.write_bytes(metadata(b"rows"))
            (right / "module.ofm").write_bytes(b"changed")
            with self.assertRaisesRegex(ValueError, "object differs"):
                cache.compare(left, right, 1)
            with self.assertRaisesRegex(ValueError, "expected 2"):
                cache.compare(left, right, 2)

    def test_reject_invalid_bounds_and_distinguish_absent_program(self):
        self.assertIsNone(cache.configuration_rows(metadata(None)))
        self.assertEqual(cache.configuration_rows(metadata(b"")), b"")
        data = metadata(b"rows")
        program = data.index(b"CFP2")
        for offset in (0, 4, 16, 48, program, program + 4, program + 20, program + 24):
            with self.subTest(offset=offset), self.assertRaises(ValueError):
                invalid = data.copy()
                struct.pack_into(">I", invalid, offset, 0xFFFFFFFF)
                cache.configuration_rows(invalid)


if __name__ == "__main__":
    unittest.main()
