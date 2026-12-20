#!/usr/bin/env python3
# Fake ffmpeg for the image_resize differential: implements the
# candidate rules shared with the SLA harness host.
#   IR_ARGS_FILE  append one argv line per invocation
#   IR_DECODABLE  1/0 -> exit code of the "-f null" probe
#   IR_DECODE     ok/fail -> rawvideo decode outcome (cat IR_PIXELS)
#   IR_PIXELS     file with canned RGBA pixels for decode
#   IR_RULES      "mime:quality:tw:th:len;..." first match wins,
#                 tw/th 0 = any, len < 0 = encode failure
#   IR_DEFAULT_LEN fallback candidate length
import os
import sys


def main():
    args = sys.argv[1:]
    args_file = os.environ.get("IR_ARGS_FILE", "")
    if args_file:
        with open(args_file, "a") as f:
            f.write(" ".join(args) + "\n")
    data = sys.stdin.buffer.read()
    if "null" in args:
        return 0 if os.environ.get("IR_DECODABLE", "1") == "1" else 1
    if "-s" in args:
        # encode
        w = h = 0
        tw = th = None
        codec = None
        qscale = None
        i = 0
        while i < len(args):
            a = args[i]
            if a == "-s":
                w, h = (int(x) for x in args[i + 1].split("x"))
                i += 2
            elif a == "-vf":
                spec = args[i + 1]
                assert spec.startswith("scale=") and spec.endswith(":flags=lanczos"), spec
                tw, th = (int(x) for x in spec[6:-len(":flags=lanczos")].split(":"))
                i += 2
            elif a == "-vcodec":
                codec = args[i + 1]
                i += 2
            elif a == "-q:v":
                qscale = int(args[i + 1])
                i += 2
            else:
                i += 1
        if tw is None:
            tw, th = w, h
        if codec == "png":
            mime, quality = "image/png", 0
        else:
            mime = "image/jpeg"
            quality = {7: 80, 10: 70, 15: 55, 19: 40}[qscale]
        length = int(os.environ.get("IR_DEFAULT_LEN", "-1"))
        for rule in os.environ.get("IR_RULES", "").split(";"):
            if not rule:
                continue
            rm, rq, rtw, rth, rlen = rule.split(":")
            if rm == mime and int(rq) == quality and (int(rtw) == 0 or int(rtw) == tw) and (int(rth) == 0 or int(rth) == th):
                length = int(rlen)
                break
        if length < 0:
            return 1
        sys.stdout.buffer.write(bytes((i * 31 + length) % 256 for i in range(length)))
        return 0
    # decode rawvideo
    if os.environ.get("IR_DECODE", "ok") != "ok":
        return 1
    pixels_path = os.environ.get("IR_PIXELS", "")
    if pixels_path and os.path.exists(pixels_path):
        with open(pixels_path, "rb") as f:
            sys.stdout.buffer.write(f.read())
    return 0


if __name__ == "__main__":
    sys.exit(main())
