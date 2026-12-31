#!/usr/bin/env python3
"""Generate test/fixtures_png.sml.

    python3 -I tools/gen_png_fixtures.py > test/fixtures_png.sml

Every PNG file in the fixture set is written by this script; no third-party
image is used. There is one image per legal colour type and bit depth, with
and without Adam7 interlace, with and without tRNS where it is allowed, using
all five filter types, several IDAT chunks, and sizes from 1x1 upwards. The
expected RGBA8 raster comes straight from the generated samples (not from
decoding the file). Everything is deterministic (a fixed linear congruential
generator), so a second run gives the same bytes.

Each file is then read with Pillow (required) and compared:
  - all four channels, where Pillow converts to 8 bits as the PNG
    specification describes (8-bit files; 16-bit RGB, RGBA, gray+alpha;
    1/2/4-bit gray and palette without tRNS);
  - 16-bit gray: Pillow keeps 16 bits, so its values shifted right by 8 are
    compared with the gray channel, and alpha follows the specification
    (11.3.2.1: the tRNS sample value is transparent, every other one opaque);
  - 1/2/4/16-bit gray and 16-bit RGB with tRNS: Pillow's colours are compared
    and alpha again follows the specification, because Pillow applies the
    colour key after its own conversion.

Conversion rules (the ones documented in src/image.sig): 16-bit samples keep
the high byte; 1/2/4-bit gray is multiplied by 255 // (2**depth - 1); tRNS
gives palette alpha, or alpha 0 for the one matching gray / RGB colour.
"""
import struct
import sys
import zlib

CHANNELS = {0: 1, 2: 3, 3: 1, 4: 2, 6: 4}
ADAM7 = [(0, 0, 8, 8), (4, 0, 8, 8), (0, 4, 4, 8), (2, 0, 4, 4),
         (0, 2, 2, 4), (1, 0, 2, 2), (0, 1, 1, 2)]


def paeth(a, b, c):
    p = a + b - c
    pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
    if pa <= pb and pa <= pc:
        return a
    return b if pb <= pc else c


def passes(w, h, interlaced):
    out = []
    for x0, y0, dx, dy in (ADAM7 if interlaced else [(0, 0, 1, 1)]):
        pw = len(range(x0, w, dx))
        ph = len(range(y0, h, dy))
        if pw and ph:
            out.append((x0, y0, dx, dy, pw, ph))
    return out


def to_rgba(samples, ct, depth, plte, trns):
    """One pixel's full-depth samples -> (r, g, b, a) in 8 bits."""
    def s8(s):
        if depth == 16:
            return s >> 8
        if depth == 8:
            return s
        return s * (255 // ((1 << depth) - 1))
    if ct == 0:
        g = samples[0]
        key = None
        if trns is not None:
            key = struct.unpack(">H", trns)[0] % (1 << depth)
        return (s8(g), s8(g), s8(g), 0 if g == key else 255)
    if ct == 2:
        key = None
        if trns is not None:
            key = tuple(k % (1 << depth) for k in struct.unpack(">HHH", trns))
        return tuple(s8(s) for s in samples) + (0 if tuple(samples) == key else 255,)
    if ct == 3:
        i = samples[0]
        a = trns[i] if trns is not None and i < len(trns) else 255
        return (plte[3 * i], plte[3 * i + 1], plte[3 * i + 2], a)
    if ct == 4:
        return (s8(samples[0]),) * 3 + (s8(samples[1]),)
    return tuple(s8(s) for s in samples)


def unpack_row(row, pw, ct, depth):
    n = pw * CHANNELS[ct]
    if depth == 8:
        vals = list(row[:n])
    elif depth == 16:
        vals = [row[2 * k] * 256 + row[2 * k + 1] for k in range(n)]
    else:
        vals = [(row[k * depth // 8] >> (8 - depth - k * depth % 8)) & ((1 << depth) - 1)
                for k in range(n)]
    c = CHANNELS[ct]
    return [vals[i * c:(i + 1) * c] for i in range(pw)]


def decode(data):
    """Reference decoder: PNG bytes -> (width, height, RGBA8 bytes)."""
    assert data[:8] == b"\x89PNG\r\n\x1a\n"
    pos, idat, plte, trns = 8, b"", None, None
    while True:
        (n,), typ = struct.unpack(">I", data[pos:pos + 4]), data[pos + 4:pos + 8]
        body = data[pos + 8:pos + 8 + n]
        assert zlib.crc32(typ + body) == struct.unpack(">I", data[pos + 8 + n:pos + 12 + n])[0]
        pos += 12 + n
        if typ == b"IHDR":
            w, h, depth, ct, _, _, il = struct.unpack(">IIBBBBB", body)
        elif typ == b"PLTE":
            plte = body
        elif typ == b"tRNS":
            trns = body
        elif typ == b"IDAT":
            idat += body
        elif typ == b"IEND":
            break
    raw = zlib.decompress(idat)
    bits = CHANNELS[ct] * depth
    bpp = max(1, bits // 8)
    out = bytearray(4 * w * h)
    p = 0
    for x0, y0, dx, dy, pw, ph in passes(w, h, il == 1):
        rb = (pw * bits + 7) // 8
        prev = bytearray(rb)
        for j in range(ph):
            ft, line = raw[p], bytearray(raw[p + 1:p + 1 + rb])
            p += rb + 1
            for i in range(rb):
                a = line[i - bpp] if i >= bpp else 0
                b = prev[i]
                c = prev[i - bpp] if i >= bpp else 0
                line[i] = (line[i] + [0, a, b, (a + b) // 2, paeth(a, b, c)][ft]) & 255
            for i, s in enumerate(unpack_row(line, pw, ct, depth)):
                o = 4 * ((y0 + j * dy) * w + x0 + i * dx)
                out[o:o + 4] = bytes(to_rgba(s, ct, depth, plte, trns))
            prev = line
    return w, h, bytes(out)


class Lcg:
    def __init__(self, seed):
        self.s = seed

    def next(self, n):
        self.s = (self.s * 1103515245 + 12345) % (1 << 31)
        return (self.s >> 8) % n


def chunk(typ, body):
    return struct.pack(">I", len(body)) + typ + body + struct.pack(">I", zlib.crc32(typ + body))


def encode(w, h, ct, depth, interlaced, with_trns, seed, idats=2, big_palette=False):
    """Write a PNG from generated samples; returns (file, RGBA8 bytes)."""
    rng = Lcg(seed)
    c = CHANNELS[ct]
    npal = (1 << depth if big_palette else min(1 << depth, 7)) if ct == 3 else 0
    plte = bytes(rng.next(256) for _ in range(3 * npal)) if ct == 3 else None
    top = npal if ct == 3 else 1 << depth
    # few distinct values, so that a tRNS colour key really occurs
    pool = [rng.next(top) for _ in range(3)]
    px = [[[pool[rng.next(3)] if with_trns and ct != 3 else rng.next(top) for _ in range(c)]
           for _ in range(w)] for _ in range(h)]
    trns = None
    if with_trns:
        if ct == 0:
            trns = struct.pack(">H", px[h // 2][w // 2][0])
        elif ct == 2:
            trns = struct.pack(">HHH", *px[h // 2][w // 2])
        elif ct == 3:
            trns = bytes(rng.next(256) for _ in range(max(1, npal - 2)))
    bits = c * depth
    bpp = max(1, bits // 8)
    raw = bytearray()
    ft = seed % 5
    for x0, y0, dx, dy, pw, ph in passes(w, h, interlaced):
        rb = (pw * bits + 7) // 8
        prev = bytearray(rb)
        for j in range(ph):
            vals = [s for i in range(pw) for s in px[y0 + j * dy][x0 + i * dx]]
            line = bytearray(rb)
            for k, s in enumerate(vals):
                if depth == 8:
                    line[k] = s
                elif depth == 16:
                    line[2 * k], line[2 * k + 1] = s >> 8, s & 255
                else:
                    line[k * depth // 8] |= s << (8 - depth - k * depth % 8)
            raw.append(ft)
            for i in range(rb):
                a = line[i - bpp] if i >= bpp else 0
                b = prev[i]
                cc = prev[i - bpp] if i >= bpp else 0
                raw.append((line[i] - [0, a, b, (a + b) // 2, paeth(a, b, cc)][ft]) & 255)
            prev = line
            ft = (ft + 1) % 5
    z = zlib.compress(bytes(raw), 9)
    f = b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", w, h, depth, ct, 0, 0,
                                                             1 if interlaced else 0))
    if plte is not None:
        f += chunk(b"PLTE", plte)
    if trns is not None:
        f += chunk(b"tRNS", trns)
    f += chunk(b"tEXt", b"Comment\0generated")
    # the zlib stream is cut into `idats` chunks at arbitrary places
    step = max(1, (len(z) + idats - 1) // idats)
    for i in range(0, len(z), step):
        f += chunk(b"IDAT", z[i:i + step])
    f += chunk(b"IEND", b"")
    rgba = b"".join(bytes(to_rgba(px[y][x], ct, depth, plte, trns))
                    for y in range(h) for x in range(w))
    return f, rgba


def pillow_check(name, data, w, h, rgba, depth, ct, has_trns):
    """Compare the expected raster with Pillow's reading of the file."""
    import io
    from PIL import Image
    im = Image.open(io.BytesIO(data))
    im.load()
    if im.size != (w, h):
        raise SystemExit("Pillow disagrees on the size of " + name)
    if im.mode.startswith("I;16") or im.mode == "I":
        vals = list(im.get_flattened_data())
        if [v >> 8 for v in vals] != list(rgba[0::4]):
            raise SystemExit("Pillow disagrees on " + name)
        return "gray>>8"
    got = im.convert("RGBA").tobytes()
    if got == rgba:
        return "rgba"
    key_only = has_trns and ((ct == 0 and depth != 8) or (ct == 2 and depth == 16))
    same_rgb = all(got[i:i + 3] == rgba[i:i + 3] for i in range(0, len(rgba), 4))
    if key_only and same_rgb:
        return "rgb"
    raise SystemExit("Pillow disagrees on " + name)


def sml_entry(name, w, h, rgba, data):
    hexs = data.hex().upper()
    parts = ['"%s"' % hexs[i:i + 96] for i in range(0, len(hexs), 96)]
    return ('    ("%s", %d, %d, 0wx%08X : Word32.word, String.concat\n      [%s])'
            % (name, w, h, zlib.crc32(rgba), ",\n       ".join(parts)))


COMBOS = [(0, 1), (0, 2), (0, 4), (0, 8), (0, 16), (2, 8), (2, 16),
          (3, 1), (3, 2), (3, 4), (3, 8), (4, 8), (4, 16), (6, 8), (6, 16)]
KEYED = [(0, 1), (0, 2), (0, 4), (0, 8), (0, 16), (2, 8), (2, 16),
         (3, 1), (3, 2), (3, 4), (3, 8)]


def main():
    made, notes = [], []
    seed = [1]

    def add(w, h, ct, depth, il, tr, idats=2, big=False):
        name = "c%dd%02d-%dx%d%s%s%s" % (ct, depth, w, h, "-adam7" if il else "",
                                         "-trns" if tr else "", "-full" if big else "")
        data, rgba = encode(w, h, ct, depth, il, tr, seed[0], idats, big)
        seed[0] += 1
        if decode(data) != (w, h, rgba):
            raise SystemExit("reference decoder disagrees on " + name)
        notes.append((name, pillow_check(name, data, w, h, rgba, depth, ct, tr)))
        made.append(sml_entry(name, w, h, rgba, data))

    for ct, depth in COMBOS:
        add(7, 5, ct, depth, False, False)
        add(13, 11, ct, depth, True, False)
        add(32, 32, ct, depth, False, False, idats=3)       # 160 rows: every filter 6 times
    for ct, depth in KEYED:
        add(6, 5, ct, depth, False, True)
        add(9, 9, ct, depth, True, True)
    # widths that leave unused bits in the last byte of a row
    for w, h, ct, depth in [(30, 30, 0, 1), (29, 29, 0, 2), (31, 31, 0, 4),
                            (31, 31, 3, 4), (27, 9, 3, 1), (21, 7, 3, 2)]:
        add(w, h, ct, depth, False, False, idats=1)
        add(w, h, ct, depth, True, False, idats=5)
    # palettes that use every index the depth allows, with and without tRNS
    for depth in (1, 2, 4, 8):
        add(32, 16, 3, depth, False, False, big=True)
        add(32, 16, 3, depth, True, True, big=True)
    # sizes where some Adam7 passes are empty
    for w, h in [(1, 1), (2, 1), (1, 2), (3, 2), (2, 3), (4, 4), (5, 1), (1, 9), (8, 8), (17, 3)]:
        add(w, h, 6, 8, True, False)
        add(w, h, 0, 1, True, False)
    for ct, depth in COMBOS:
        add(1, 1, ct, depth, False, False, idats=1)
    print("(* fixtures_png.sml -- GENERATED by tools/gen_png_fixtures.py. Do not edit.")
    print("")
    print("   Every file here was written by the generator: one per colour type and")
    print("   bit depth, plain and Adam7, with and without tRNS, cycling through the")
    print("   five filter types, in one to five IDAT chunks. No third-party image.")
    print("   The expected rasters come from the generated samples and were checked")
    print("   against Pillow's reading of each file (see the generator).")
    print("")
    print("   Each entry: (name, width, height, CRC-32 of the expected RGBA8 data,")
    print("   the file in hexadecimal). *)")
    print("")
    print("structure PngFixtures =")
    print("struct")
    print("  val made = [")
    print(",\n".join(made))
    print("  ]")
    print("end")
    for n in notes:
        print("%-28s pillow: %s" % n, file=sys.stderr)


if __name__ == "__main__":
    main()
