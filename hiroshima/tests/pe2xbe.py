"""Convert a PE linked at 0x10000 into an unsigned .xbe for the loader tests.

Usage: pe2xbe.py input.pe output.xbe [retail|debug]
"""
import hashlib
import struct
import sys

BASE = 0x10000
KEYS = {"debug": (0x94859D4B, 0xEFB1F152), "retail": (0xA8FC57AB, 0x5B6D40B6)}
HEADER_SIZE = 0x1000
SECTION_TABLE = 0x178


def convert(pe, key="retail"):
    nt = struct.unpack_from("<I", pe, 0x3C)[0]
    count, optional_size = struct.unpack_from("<H12xH", pe, nt + 6)
    entry, image_base = struct.unpack_from("<I8xI", pe, nt + 24 + 16)
    image_size = struct.unpack_from("<I", pe, nt + 24 + 56)[0]
    assert image_base == BASE

    headers, body, thunks = b"", b"", None
    for i in range(count):
        name, vsize, rva, raw_size, raw = struct.unpack_from(
            "<8s4I", pe, nt + 24 + optional_size + 40 * i)
        assert rva >= HEADER_SIZE
        raw_size = min(raw_size, vsize) if raw else 0
        data = pe[raw:raw + raw_size]
        if name.rstrip(b"\0") == b".kthunk":
            thunks = BASE + rva
        digest = hashlib.sha1(struct.pack("<I", raw_size) + data).digest()
        headers += struct.pack("<9I20s", 7, BASE + rva, vsize, HEADER_SIZE + len(body),
                               raw_size, 0, 0, 0, 0, digest)
        body += data
    assert thunks

    entry_key, thunk_key = KEYS[key]
    out = bytearray(HEADER_SIZE)
    out[0:4] = b"XBEH"
    struct.pack_into("<4I", out, 0x104, BASE, HEADER_SIZE, image_size, SECTION_TABLE)
    struct.pack_into("<2I", out, 0x11C, count, BASE + SECTION_TABLE)
    struct.pack_into("<I", out, 0x128, (BASE + entry) ^ entry_key)
    struct.pack_into("<I", out, 0x158, thunks ^ thunk_key)
    out[SECTION_TABLE:SECTION_TABLE + len(headers)] = headers
    return bytes(out) + body


if __name__ == "__main__":
    with open(sys.argv[1], "rb") as source:
        result = convert(source.read(), *sys.argv[3:4])
    with open(sys.argv[2], "wb") as target:
        target.write(result)
