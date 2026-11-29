import glob
import os

import pymupdf

os.makedirs("R_Data ve Python Data/kilavuz", exist_ok=True)
for f in glob.glob("turkiye-saglik-arastirmasi_*.pdf"):
    o = "R_Data ve Python Data/kilavuz/kilavuz_" + ("en" if f.endswith("_en.pdf") else "tr") + ".txt"
    d = pymupdf.open(f)
    with open(o, "w", encoding="utf-8") as fh:
        for i, p in enumerate(d):
            fh.write(f"\n=== SAYFA {i + 1} ===\n")
            fh.write(p.get_text())
    print(o, len(d))
