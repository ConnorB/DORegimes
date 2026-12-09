"""Convert an RGB figure to a CMYK TIFF for L&O, keeping colours close to the original.

Usage: python3 to_cmyk.py INPUT [OUTPUT]   (OUTPUT defaults to INPUT, replaced in place)

Uses LittleCMS (via Pillow) with the Coated FOGRA39 profile, relative colorimetric
intent and black point compensation. On Figure 1 this gave about half the colour
shift of macOS `sips` with the Generic CMYK profile (mean dE 2.3 vs 4.3); sips
ignores the rendering intent. The input is assumed to be sRGB (ragg and Inkscape
exports carry no profile). Keeps the dpi tag, writes LZW, embeds the CMYK profile.
"""

import os
import sys
import tempfile

from PIL import Image, ImageCms

CMYK_PROFILE = (
    "/Library/Application Support/Adobe/Color/Profiles/Recommended/CoatedFOGRA39.icc"
)


def to_cmyk(src_path, out_path=None):
    out_path = out_path or src_path
    src = Image.open(src_path)
    dpi = src.info.get("dpi")
    rgb = src.convert("RGB")  # drops any (fully opaque) alpha channel

    cmyk_profile = ImageCms.getOpenProfile(CMYK_PROFILE)
    transform = ImageCms.buildTransform(
        ImageCms.createProfile("sRGB"),
        cmyk_profile,
        "RGB",
        "CMYK",
        renderingIntent=ImageCms.Intent.RELATIVE_COLORIMETRIC,
        flags=ImageCms.Flags.BLACKPOINTCOMPENSATION,
    )
    cmyk = ImageCms.applyTransform(rgb, transform)

    # write to a temp file first so an in-place conversion never leaves a half-written file
    fd, tmp = tempfile.mkstemp(suffix=".tiff", dir=os.path.dirname(os.path.abspath(out_path)))
    os.close(fd)
    try:
        save_args = dict(compression="tiff_lzw", icc_profile=cmyk_profile.tobytes())
        if dpi:
            save_args["dpi"] = dpi
        cmyk.save(tmp, **save_args)
        os.replace(tmp, out_path)
    finally:
        if os.path.exists(tmp):
            os.remove(tmp)


if __name__ == "__main__":
    if len(sys.argv) not in (2, 3):
        sys.exit(__doc__)
    to_cmyk(*sys.argv[1:])
