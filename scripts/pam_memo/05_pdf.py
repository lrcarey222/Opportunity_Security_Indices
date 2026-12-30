"""PAM battery memo, step 5: index.html -> PAM_battery_memo.pdf with headless Edge (path: OPSI_EDGE). Usage: python 05_pdf.py [out.pdf]
The memo's own PDF is not written while the page still has places marked PENDING; a draft to another path is."""
import os, subprocess, sys, tempfile, time, pathlib
H = pathlib.Path(__file__).resolve().parents[2] / "docs" / "portfolio" / "pam_battery_memo"; edge = os.environ.get("OPSI_EDGE") or os.path.join(os.environ.get("PROGRAMFILES(X86)", ""), "Microsoft", "Edge", "Application", "msedge.exe")
out = pathlib.Path(sys.argv[1]).resolve() if len(sys.argv) > 1 else H / "PAM_battery_memo.pdf"
if len(sys.argv) < 2 and "PENDING:" in (H / "index.html").read_text(encoding="utf-8"): sys.exit("index.html still has PENDING places: rebuild it on the finished results first")
out.unlink(missing_ok=True); prof = tempfile.mkdtemp()
p = subprocess.Popen([edge, "--headless=new", "--disable-gpu", f"--user-data-dir={prof}", "--no-pdf-header-footer", "--virtual-time-budget=8000", f"--print-to-pdf={out}", (H / "index.html").as_uri()], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
for _ in range(80):   # Edge can hang after writing the file, so wait for the file and then stop only our own process
    time.sleep(0.5)
    if out.exists() and out.stat().st_size > 10000: time.sleep(1.5); break
p.terminate(); print(out, out.stat().st_size if out.exists() else "not written")
