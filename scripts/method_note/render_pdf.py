"""How NEIS thinks (US batteries), step 3: index.html -> PDF with headless Edge (path: OPSI_EDGE).

Usage: python render_pdf.py                       writes the PDF beside index.html
       python render_pdf.py shot OUT.png W H [dark]  writes a screenshot, for checking the layout
"""
import os, pathlib, subprocess, sys, tempfile, time

NOTE = pathlib.Path(__file__).resolve().parents[2] / "docs" / "how_neis_thinks_batteries"
EDGE = os.environ.get("OPSI_EDGE") or os.path.join(os.environ.get("PROGRAMFILES(X86)", ""), "Microsoft", "Edge", "Application", "msedge.exe")


def edge(out, *args, page=NOTE / "index.html"):
    out = pathlib.Path(out).resolve()
    out.unlink(missing_ok=True)
    p = subprocess.Popen([EDGE, "--headless=new", "--disable-gpu", f"--user-data-dir={tempfile.mkdtemp()}", "--virtual-time-budget=8000", *args, page.as_uri()],
                         stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    for _ in range(80):  # Edge can hang after writing the file, so wait for the file, then stop only our own process
        time.sleep(0.5)
        if out.exists() and out.stat().st_size > 5000:
            time.sleep(1)
            break
    p.terminate()
    print(out, out.stat().st_size if out.exists() else "not written")


if __name__ == "__main__":
    if sys.argv[1:2] == ["shot"]:
        out, w, h = sys.argv[2:5]
        extra = ["--blink-settings=preferredColorScheme=0"] if "dark" in sys.argv[5:] else []
        edge(out, f"--screenshot={pathlib.Path(out).resolve()}", f"--window-size={w},{h}", "--hide-scrollbars", *extra)
    else:
        out = NOTE / "How_NEIS_thinks_US_batteries.pdf"
        edge(out, "--no-pdf-header-footer", f"--print-to-pdf={out}")
