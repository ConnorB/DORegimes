"""Export Figure 8 (fig_8.pptx) to a 1200 dpi TIFF with sharp SVG pictures.

PowerPoint keeps the STIX font, but its PDF export turns every SVG picture
(stream networks, plants) into a ~300 ppi bitmap, which looks blurry at
1200 dpi. LibreOffice keeps the vectors but swaps STIX for another font.

So this script:
  1. has PowerPoint export the slide with its SVG pictures hidden, and the
     slide with each SVG picture swapped for a solid magenta block;
  2. renders both at 1200 dpi with pdftoppm; the magenta left showing is
     where each picture is not covered by shapes on top of it (the arrows,
     the blue boxes hiding parts of plants);
  3. renders each SVG at 1200 dpi with rsvg-convert and pastes it into the
     picture-free render, only where its magenta shows.

Needs: Microsoft PowerPoint, pdftoppm (poppler), rsvg-convert (librsvg),
Python with numpy and Pillow.

Usage: python3 Code/export_fig8.py [output.tif]
"""

import re
import shutil
import subprocess
import sys
import tempfile
import zipfile
from pathlib import Path

import numpy as np
from PIL import Image

ROOT = Path(__file__).resolve().parents[1]
PPTX = ROOT / "Figs" / "Conceptual Figure" / "fig_8.pptx"
OUT_TIF = ROOT / "Figs" / "Manuscript" / "fig_8.tiff"
OUT_PDF = PPTX.with_suffix(".pdf")  # PowerPoint's own PDF, kept for reference
DPI = 1200
EMU = 914400  # EMU per inch

Image.MAX_IMAGE_PIXELS = None


def powerpoint_pdf(pptx: Path, pdf: Path) -> None:
    """Have PowerPoint save pptx as pdf (keeps fonts exactly as PowerPoint draws them)."""
    script = f'''tell application "Microsoft PowerPoint"
  open POSIX file "{pptx}"
  save active presentation in POSIX file "{pdf}" as save as PDF
  close active presentation saving no
end tell'''
    subprocess.run(["osascript", "-e", script], check=True)
    if not pdf.exists():
        raise RuntimeError(f"PowerPoint did not write {pdf}")


def render(pdf: Path) -> np.ndarray:
    """Render a one-page PDF at DPI; returns an RGB array."""
    stem = pdf.with_suffix("")
    subprocess.run(
        ["pdftoppm", "-r", str(DPI), "-png", "-singlefile", str(pdf), str(stem)],
        check=True,
    )
    return np.asarray(Image.open(stem.with_suffix(".png")).convert("RGB"))


def svg_pictures(slide_xml: str, rels: dict) -> list:
    """(media path, x0, y0, x1, y1 in inches) for every SVG picture,
    following the group transforms; skips rotated or flipped pictures."""
    import xml.etree.ElementTree as ET

    ns = {
        "p": "http://schemas.openxmlformats.org/presentationml/2006/main",
        "a": "http://schemas.openxmlformats.org/drawingml/2006/main",
    }
    svg_ns = "{http://schemas.microsoft.com/office/drawing/2016/SVG/main}svgBlip"
    r_embed = (
        "{http://schemas.openxmlformats.org/officeDocument/2006/relationships}embed"
    )
    out = []

    def walk(parent, T):
        for ch in parent:
            tag = ch.tag.split("}")[1]
            if tag not in ("sp", "grpSp", "pic", "cxnSp"):
                continue
            x = ch.find("p:spPr/a:xfrm", ns)
            if x is None:
                x = ch.find("p:grpSpPr/a:xfrm", ns)
            if x is None:
                continue
            off, ext = x.find("a:off", ns), x.find("a:ext", ns)
            ox, oy = int(off.get("x")), int(off.get("y"))
            cx, cy = int(ext.get("cx")), int(ext.get("cy"))
            turned = x.get("rot") or x.get("flipH") == "1" or x.get("flipV") == "1"
            if tag == "pic":
                svg = ch.find(f".//{svg_ns}")
                if svg is not None and not turned:
                    (x0, y0), (x1, y1) = T(ox, oy), T(ox + cx, oy + cy)
                    out.append(
                        (rels[svg.get(r_embed)], x0 / EMU, y0 / EMU, x1 / EMU, y1 / EMU)
                    )
            elif tag == "grpSp" and not turned:
                co, ce = x.find("a:chOff", ns), x.find("a:chExt", ns)
                chx, chy = int(co.get("x")), int(co.get("y"))
                sx, sy = cx / int(ce.get("cx")), cy / int(ce.get("cy"))

                def T2(a, b, T=T, ox=ox, oy=oy, chx=chx, chy=chy, sx=sx, sy=sy):
                    return T(ox + (a - chx) * sx, oy + (b - chy) * sy)

                walk(ch, T2)

    root = ET.fromstring(slide_xml)
    walk(root.find(".//p:spTree", ns), lambda a, b: (a, b))
    return out


def write_pptx(dest: Path, replace: dict) -> None:
    """Copy PPTX to dest, swapping the zip members named in replace."""
    with (
        zipfile.ZipFile(PPTX) as zin,
        zipfile.ZipFile(dest, "w", zipfile.ZIP_DEFLATED) as zout,
    ):
        for item in zin.infolist():
            zout.writestr(item, replace.get(item.filename, zin.read(item)))


def main() -> None:
    with tempfile.TemporaryDirectory(dir=PPTX.parent, prefix=".fig8_export_") as tmp:
        tmp = Path(tmp)
        src = tmp / "src"
        with zipfile.ZipFile(PPTX) as z:
            z.extractall(src)
        slide_path = src / "ppt" / "slides" / "slide1.xml"
        slide = slide_path.read_text(encoding="utf-8")
        rels_xml = (src / "ppt" / "slides" / "_rels" / "slide1.xml.rels").read_text(
            encoding="utf-8"
        )
        rels = {
            m.group(1): (slide_path.parent / m.group(2)).resolve()
            for m in re.finditer(r'Id="([^"]+)"[^>]*Target="([^"]+)"', rels_xml)
        }
        pics = svg_pictures(slide, rels)

        # 1. the slide with every SVG picture hidden: everything else, sharp
        no_pics = re.sub(
            r"(<p:pic>(?:(?!</p:pic>).)*?<p:cNvPr )",
            r'\1hidden="1" ',
            slide,
            flags=re.DOTALL,
        )
        base_pptx = tmp / "no_pics.pptx"
        write_pptx(base_pptx, {"ppt/slides/slide1.xml": no_pics.encode("utf-8")})

        # 2. the slide with every SVG picture drawn as a solid magenta block:
        #    the magenta left showing is where each picture is not covered by
        #    shapes on top of it (such as the blue boxes over the plants)
        magenta = {}
        for svg in {p[0] for p in pics}:
            box = re.search(
                r'viewBox="([^"]+)"', svg.read_text(encoding="utf-8")
            ).group(1)
            name = "ppt/" + svg.relative_to((src / "ppt").resolve()).as_posix()
            magenta[name] = (
                f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="{box}" '
                f'preserveAspectRatio="none"><rect x="-1e5" y="-1e5" width="2e5" '
                f'height="2e5" fill="#ff00ff"/></svg>'
            ).encode()
        mask_pptx = tmp / "mask.pptx"
        write_pptx(mask_pptx, magenta)

        full_pdf, base_pdf, mask_pdf = (
            tmp / "full.pdf",
            tmp / "no_pics.pdf",
            tmp / "mask.pdf",
        )
        powerpoint_pdf(PPTX, full_pdf)  # kept as Figure 8's reference PDF
        powerpoint_pdf(base_pptx, base_pdf)
        powerpoint_pdf(mask_pptx, mask_pdf)
        out = render(base_pdf).astype(np.float32)
        m = render(mask_pdf).astype(np.float32)
        # 1 for magenta, 0 for anything else (white, water blue, ...)
        visible = np.clip((np.minimum(m[..., 0], m[..., 2]) - m[..., 1]) / 255.0, 0, 1)

        # 3. paste each picture, drawn at full resolution, into what shows of it,
        #    in slide order so later pictures sit on top of earlier ones
        H, W = visible.shape
        for svg, x0, y0, x1, y1 in pics:
            px0, py0 = round(x0 * DPI), round(y0 * DPI)
            w, h = round((x1 - x0) * DPI), round((y1 - y0) * DPI)
            png = tmp / f"pic_{px0}_{py0}.png"
            subprocess.run(
                ["rsvg-convert", "-w", str(w), "-h", str(h), str(svg), "-o", str(png)],
                check=True,
            )
            pic = np.asarray(Image.open(png).convert("RGBA").resize((w, h))).astype(
                np.float32
            )
            ya, yb = max(py0, 0), min(py0 + h, H)  # clip to the page
            xa, xb = max(px0, 0), min(px0 + w, W)
            p = pic[ya - py0 : yb - py0, xa - px0 : xb - px0]
            a = p[..., 3:] / 255.0 * visible[ya:yb, xa:xb, None]
            out[ya:yb, xa:xb] = out[ya:yb, xa:xb] * (1 - a) + p[..., :3] * a

        if len(sys.argv) <= 1:
            shutil.copyfile(full_pdf, OUT_PDF)

    out_tif = Path(sys.argv[1]) if len(sys.argv) > 1 else OUT_TIF
    Image.fromarray(np.clip(out + 0.5, 0, 255).astype(np.uint8)).save(
        out_tif, compression="tiff_lzw", dpi=(DPI, DPI)
    )
    print(
        f"wrote {out_tif} ({W} x {H} px, {DPI} dpi), {len(pics)} SVG pictures sharpened"
    )


if __name__ == "__main__":
    main()
