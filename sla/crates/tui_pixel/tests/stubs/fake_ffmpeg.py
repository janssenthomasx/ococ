#!/usr/bin/env python3
# Fake ffmpeg for the tui_pixel differential: implements the one
# engine call lib/tui_pixel.ml reaches through
# Image_resize.decode_rgba (-i pipe:0 -frames:v 1 -f rawvideo
# -pix_fmt rgba pipe:1) for the fixture formats the harness
# generates: PNG (8-bit, color types 0/2/3/4/6, all row filters,
# non-interlaced) and BMP (24/32-bit BI_RGB). Anything else exits
# nonzero, which run_ffmpeg maps to None exactly like a real
# ffmpeg failure. The SLA side scripts the same decode results as
# host facts (TODO(G175) pattern via the image_resize crate).
import sys, zlib, struct

def decode_png(data):
    if data[:8] != b"\x89PNG\r\n\x1a\n":
        raise ValueError("sig")
    pos = 8
    idat = b""
    plte = None
    trns = None
    w = h = depth = ctype = interlace = None
    while pos + 8 <= len(data):
        (ln,) = struct.unpack(">I", data[pos:pos+4])
        typ = data[pos+4:pos+8]
        chunk = data[pos+8:pos+8+ln]
        if typ == b"IHDR":
            w, h, depth, ctype, _comp, _filt, interlace = struct.unpack(">IIBBBBB", chunk)
        elif typ == b"PLTE":
            plte = chunk
        elif typ == b"tRNS":
            trns = chunk
        elif typ == b"IDAT":
            idat += chunk
        elif typ == b"IEND":
            break
        pos += 12 + ln
    if depth != 8 or interlace != 0:
        raise ValueError("unsupported png")
    ch = {0: 1, 2: 3, 3: 1, 4: 2, 6: 4}[ctype]
    raw = zlib.decompress(idat)
    stride = w * ch
    rows = []
    prev = bytearray(stride)
    p = 0
    for _y in range(h):
        f = raw[p]; p += 1
        row = bytearray(raw[p:p+stride]); p += stride
        if f == 1:
            for i in range(ch, stride):
                row[i] = (row[i] + row[i-ch]) & 0xFF
        elif f == 2:
            for i in range(stride):
                row[i] = (row[i] + prev[i]) & 0xFF
        elif f == 3:
            for i in range(stride):
                a = row[i-ch] if i >= ch else 0
                row[i] = (row[i] + ((a + prev[i]) >> 1)) & 0xFF
        elif f == 4:
            for i in range(stride):
                a = row[i-ch] if i >= ch else 0
                b = prev[i]
                c = prev[i-ch] if i >= ch else 0
                pa = abs(b - c); pb = abs(a - c); pc = abs(a + b - 2 * c)
                pr = a if (pa <= pb and pa <= pc) else (b if pb <= pc else c)
                row[i] = (row[i] + pr) & 0xFF
        elif f != 0:
            raise ValueError("filter")
        rows.append(bytes(row))
        prev = row
    out = bytearray()
    for row in rows:
        for x in range(w):
            px = row[x*ch:(x+1)*ch]
            if ctype == 6:
                out += px
            elif ctype == 2:
                out += px + b"\xff"
            elif ctype == 0:
                out += bytes([px[0], px[0], px[0], 255])
            elif ctype == 4:
                out += bytes([px[0], px[0], px[0], px[1]])
            elif ctype == 3:
                i = px[0]
                r, g, b = plte[i*3], plte[i*3+1], plte[i*3+2]
                a = trns[i] if trns and i < len(trns) else 255
                out += bytes([r, g, b, a])
    return bytes(out)

def decode_bmp(data):
    if data[:2] != b"BM":
        raise ValueError("sig")
    (off,) = struct.unpack("<I", data[10:14])
    (hsz,) = struct.unpack("<I", data[14:18])
    if hsz < 40:
        raise ValueError("header")
    (w,) = struct.unpack("<i", data[18:22])
    (h,) = struct.unpack("<i", data[22:26])
    (bpp,) = struct.unpack("<H", data[28:30])
    (comp,) = struct.unpack("<I", data[30:34])
    if comp != 0 or bpp not in (24, 32):
        raise ValueError("unsupported bmp")
    top_down = h < 0
    h = abs(h)
    ch = bpp // 8
    stride = ((w * ch + 3) // 4) * 4
    out = bytearray()
    for y in range(h):
        sy = y if top_down else (h - 1 - y)
        base = off + sy * stride
        for x in range(w):
            p = base + x * ch
            b, g, r = data[p], data[p+1], data[p+2]
            a = data[p+3] if ch == 4 else 255
            out += bytes([r, g, b, a])
    return bytes(out)

def main():
    data = sys.stdin.buffer.read()
    try:
        if data[:8] == b"\x89PNG\r\n\x1a\n":
            px = decode_png(data)
        elif data[:2] == b"BM":
            px = decode_bmp(data)
        else:
            raise ValueError("unknown")
    except Exception:
        return 1
    if b"null" in b" ".join(a.encode() for a in sys.argv):
        return 0
    sys.stdout.buffer.write(px)
    return 0

if __name__ == "__main__":
    sys.exit(main())
