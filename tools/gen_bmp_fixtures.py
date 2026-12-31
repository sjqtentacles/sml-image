#!/usr/bin/env python3
"""Generate test/fixtures_bmp.sml.

    python3 -I tools/gen_bmp_fixtures.py > test/fixtures_bmp.sml

Small BMP files assembled field by field, one per header size, bit depth and
compression that Image.decodeBmp reads. For the uncompressed files the
expected RGBA8 raster is derived from the pixel grid the file was packed from.
For the run-length files the stream is written out by hand and the expected
raster is what Pillow decodes. Every file must also be read identically by
Pillow (required: the script fails without it), which is the independent check.
The one tolerated difference: 16-bit channels are scaled to 8 bits by rounding
to nearest here and by truncation in Pillow, so those may differ by 1.
"""
import io
import struct
import sys

from PIL import Image


def file_header(off, size):
    return b"BM" + struct.pack("<IHHI", size, 0, 0, off)


def info(w, h, bpp, comp=0, used=0, size=40, extra=b""):
    head = struct.pack("<IiiHHIIiiII", size, w, h, 1, bpp, comp, 0, 2835, 2835, used, 0)
    return head + extra + bytes(size - 40 - len(extra))


def core(w, h, bpp):
    return struct.pack("<IHHHH", 12, w, h, 1, bpp)


def pack_rows(grid, bpp, top_down=False):
    """grid[y][x] is a palette index (bpp <= 8), a 16-bit value, or (b, g, r)."""
    rows = grid if top_down else grid[::-1]
    out = b""
    for row in rows:
        if bpp == 24:
            line = b"".join(bytes(p) for p in row)
        elif bpp == 16:
            line = b"".join(struct.pack("<H", p) for p in row)
        elif bpp == 8:
            line = bytes(row)
        else:
            line = bytearray((len(row) * bpp + 7) // 8)
            for x, p in enumerate(row):
                line[x * bpp // 8] |= p << (8 - bpp - x * bpp % 8)
            line = bytes(line)
        out += line + b"\xAA" * (-len(line) % 4)     # padding bytes are not zero on purpose
    return out


def bmp(dib, palette, pixels):
    off = 14 + len(dib) + len(palette)
    return file_header(off, off + len(pixels)) + dib + palette + pixels


PAL = [(10, 20, 30), (200, 100, 50), (0, 255, 0), (255, 255, 255), (1, 2, 3), (90, 80, 70)]


def pal4(n):       # BGRX entries
    return b"".join(bytes((b, g, r, 0)) for r, g, b in PAL[:n])


def pal3(n):       # BGR entries (core header)
    return b"".join(bytes((b, g, r)) for r, g, b in PAL[:n])


def rgba_of_indices(grid):
    return b"".join(bytes(PAL[i]) + b"\xFF" for row in grid for i in row)


def scale(v, bits):
    m = (1 << bits) - 1
    return (v * 255 + m // 2) // m


def build():
    out = []
    g1 = [[0, 1, 1, 0, 1], [1, 0, 0, 0, 1], [1, 1, 0, 1, 0]]
    out.append(("1-bit 5x3 bottom-up", 5, 3, rgba_of_indices(g1),
                bmp(info(5, 3, 1), pal4(2), pack_rows(g1, 1))))
    g1w = [[(x * 7 + y * 3) % 5 % 2 for x in range(17)] for y in range(2)]
    out.append(("1-bit 17x2 top-down", 17, 2, rgba_of_indices(g1w),
                bmp(info(17, -2, 1), pal4(2), pack_rows(g1w, 1, True))))
    g4 = [[0, 1, 2, 3, 4], [5, 4, 3, 2, 1], [2, 2, 0, 5, 5]]
    out.append(("4-bit 5x3 bottom-up", 5, 3, rgba_of_indices(g4),
                bmp(info(5, 3, 4, used=6), pal4(6), pack_rows(g4, 4))))
    g8 = [[0, 5, 3], [4, 1, 2]]
    out.append(("8-bit 3x2 bottom-up", 3, 2, rgba_of_indices(g8),
                bmp(info(3, 2, 8, used=6), pal4(6), pack_rows(g8, 8))))
    out.append(("8-bit 3x2 top-down", 3, 2, rgba_of_indices(g8),
                bmp(info(3, -2, 8, used=6), pal4(6), pack_rows(g8, 8, True))))
    full = pal4(6) + bytes(4 * 250)
    out.append(("8-bit, 256-entry table (biClrUsed 0)", 3, 2, rgba_of_indices(g8),
                bmp(info(3, 2, 8), full, pack_rows(g8, 8))))
    out.append(("core header, 8-bit", 3, 2, rgba_of_indices(g8),
                bmp(core(3, 2, 8), pal3(6) + bytes(3 * 250), pack_rows(g8, 8))))
    out.append(("core header, 4-bit", 5, 3, rgba_of_indices(g4),
                bmp(core(5, 3, 4), pal3(6) + bytes(3 * 10), pack_rows(g4, 4))))
    out.append(("core header, 1-bit", 5, 3, rgba_of_indices(g1),
                bmp(core(5, 3, 1), pal3(2), pack_rows(g1, 1))))
    g24 = [[(30, 20, 10), (60, 50, 40), (90, 80, 70)], [(1, 2, 3), (4, 5, 6), (255, 0, 128)]]
    rgba24 = b"".join(bytes((r, g, b, 255)) for row in g24 for b, g, r in row)
    out.append(("core header, 24-bit", 3, 2, rgba24, bmp(core(3, 2, 24), b"", pack_rows(g24, 24))))
    out.append(("24-bit 3x2 bottom-up (padded rows)", 3, 2, rgba24,
                bmp(info(3, 2, 24), b"", pack_rows(g24, 24))))
    out.append(("24-bit, 108-byte header", 3, 2, rgba24,
                bmp(info(3, 2, 24, size=108), b"", pack_rows(g24, 24))))
    out.append(("24-bit, 124-byte header", 3, 2, rgba24,
                bmp(info(3, 2, 24, size=124), b"", pack_rows(g24, 24))))
    # 16-bit: (r, g, b) fields of 5-5-5 and 5-6-5
    f555 = [[(31, 0, 0), (0, 31, 0), (0, 0, 31)], [(1, 2, 3), (16, 16, 16), (31, 31, 31)]]
    g555 = [[r << 10 | g << 5 | b for r, g, b in row] for row in f555]
    rgba555 = b"".join(bytes((scale(r, 5), scale(g, 5), scale(b, 5), 255))
                       for row in f555 for r, g, b in row)
    out.append(("16-bit BI_RGB (5-5-5)", 3, 2, rgba555,
                bmp(info(3, 2, 16), b"", pack_rows(g555, 16))))
    f565 = [[(31, 0, 0), (0, 63, 0), (0, 0, 31)], [(1, 2, 3), (16, 32, 16), (31, 63, 31)]]
    g565 = [[r << 11 | g << 5 | b for r, g, b in row] for row in f565]
    rgba565 = b"".join(bytes((scale(r, 5), scale(g, 6), scale(b, 5), 255))
                       for row in f565 for r, g, b in row)
    m565 = struct.pack("<III", 0xF800, 0x07E0, 0x001F)
    out.append(("16-bit BI_BITFIELDS (5-6-5), masks after a 40-byte header", 3, 2, rgba565,
                bmp(info(3, 2, 16, comp=3), m565, pack_rows(g565, 16))))
    out.append(("16-bit BI_BITFIELDS (5-6-5), 52-byte header", 3, 2, rgba565,
                bmp(info(3, 2, 16, comp=3, size=52, extra=m565), b"", pack_rows(g565, 16))))
    out.append(("16-bit BI_BITFIELDS (5-6-5), 56-byte header", 3, 2, rgba565,
                bmp(info(3, 2, 16, comp=3, size=56, extra=m565 + bytes(4)), b"",
                    pack_rows(g565, 16))))
    out.append(("16-bit BI_BITFIELDS (5-6-5), 108-byte header", 3, 2, rgba565,
                bmp(info(3, 2, 16, comp=3, size=108, extra=m565 + bytes(4)), b"",
                    pack_rows(g565, 16))))
    m555 = struct.pack("<III", 0x7C00, 0x03E0, 0x001F)
    out.append(("16-bit BI_BITFIELDS (5-5-5)", 3, 2, rgba555,
                bmp(info(3, 2, 16, comp=3), m555, pack_rows(g555, 16))))
    # run-length streams, written by hand; the expected raster is Pillow's
    rle8 = bytes([3, 1, 2, 2, 0, 0,                 # row 0: 1 1 1 2 2, end of line
                  0, 3, 5, 4, 3, 0, 2, 0, 0, 0,     # row 1: literal 5 4 3 (+pad), run 0 0, EOL
                  0, 5, 1, 2, 3, 4, 5, 0, 0, 0,     # row 2: literal of odd length (+pad), EOL
                  5, 3, 0, 1])                      # row 3: 3 3 3 3 3, end of bitmap
    out.append(("RLE8 5x4", 5, 4, None, bmp(info(5, 4, 8, comp=1, used=6), pal4(6), rle8)))
    rle8d = bytes([2, 1, 0, 2, 2, 1, 1, 4,          # 1 1, skip 2 right and 1 up, one 4
                   0, 0, 6, 5, 0, 0, 0, 1])         # EOL, row 2: six 5s, EOL, end
    out.append(("RLE8 6x3 with a delta", 6, 3, None,
                bmp(info(6, 3, 8, comp=1, used=6), pal4(6), rle8d)))
    rle4 = bytes([5, 0x12, 0, 0,                    # row 0: 1 2 1 2 1, EOL
                  0, 5, 0x54, 0x32, 0x10, 0, 0, 0,  # row 1: literal 5 4 3 2 1 (3 bytes + pad), EOL
                  0, 3, 0x01, 0x20, 2, 0x33, 0, 0,  # row 2: literal 0 1 2 (2 bytes), run 3 3, EOL
                  4, 0x44, 1, 0x50, 0, 1])          # row 3: 4 4 4 4 5, end of bitmap
    out.append(("RLE4 5x4", 5, 4, None, bmp(info(5, 4, 4, comp=2, used=6), pal4(6), rle4)))
    rle4d = bytes([3, 0x12, 0, 2, 1, 1, 2, 0x34,    # 1 2 1, skip 1 right and 1 up, 3 4
                   0, 0, 6, 0x50, 0, 0, 0, 1])      # EOL, row 2: 5 0 5 0 5 0, EOL, end
    out.append(("RLE4 6x3 with a delta", 6, 3, None,
                bmp(info(6, 3, 4, comp=2, used=6), pal4(6), rle4d)))
    return out


def main():
    print("(* fixtures_bmp.sml -- GENERATED by tools/gen_bmp_fixtures.py. Do not edit.")
    print("")
    print("   BMP files assembled field by field; each was also decoded by Pillow and")
    print("   gave the raster recorded here (16-bit channels within 1: Pillow truncates")
    print("   where this library rounds). Row padding bytes are 0xAA, not 0.")
    print("")
    print("   Each entry: (name, width, height, expected RGBA8 in hex, file in hex). *)")
    print("")
    print("structure BmpFixtures =")
    print("struct")
    print("  val files = [")
    entries = []
    for name, w, h, rgba, data in build():
        im = Image.open(io.BytesIO(data))
        got = im.convert("RGBA").tobytes()
        if rgba is None:
            rgba = got
        # 5- and 6-bit channels: Pillow truncates v*255/max, Image.decodeBmp rounds
        # to nearest (as it does for 32-bit BI_BITFIELDS), so allow a step of 1.
        slack = 1 if name.startswith("16-bit") else 0
        if (im.size != (w, h) or len(got) != len(rgba)
                or any(abs(a - b) > slack for a, b in zip(got, rgba))):
            raise SystemExit("Pillow disagrees on " + name)
        print("%-58s %s" % (name, im.mode), file=sys.stderr)
        hexs = data.hex().upper()
        parts = ['"%s"' % hexs[i:i + 96] for i in range(0, len(hexs), 96)]
        entries.append('    ("%s", %d, %d,\n     "%s",\n     String.concat\n      [%s])'
                       % (name, w, h, rgba.hex().upper(), ",\n       ".join(parts)))
    print(",\n".join(entries))
    print("  ]")
    print("end")


if __name__ == "__main__":
    main()
