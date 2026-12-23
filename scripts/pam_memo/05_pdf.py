"""PAM battery memo, step 5: index.html -> PAM_battery_memo.pdf with headless Edge (path: OPSI_EDGE). Usage: python 05_pdf.py"""
import os, subprocess, sys, tempfile, time, pathlib
H = pathlib.Path(__file__).resolve().parents[2] / "docs" / "portfolio" / "pam_battery_memo"; edge = os.environ.get("OPSI_EDGE") or os.path.join(os.environ.get("PROGRAMFILES(X86)", ""), "Microsoft", "Edge", "Application", "msedge.exe")
out = H / "PAM_battery_memo.pdf"; out.unlink(missing_ok=True); prof = tempfile.mkdtemp()
p = subprocess.Popen([edge, "--headless=new", "--disable-gpu", f"--user-data-dir={prof}", "--no-pdf-header-footer", "--virtual-time-budget=8000", f"--print-to-pdf={out}", (H / "index.html").as_uri()], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
for _ in range(80):   # Edge can hang after writing the file, so wait for the file and then stop only our own process
    time.sleep(0.5)
    if out.exists() and out.stat().st_size > 10000: time.sleep(1.5); break
p.terminate(); print(out, out.stat().st_size if out.exists() else "not written")
