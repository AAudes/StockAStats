import os
import sys
from pathlib import Path

os.environ.setdefault("OPENBLAS_NUM_THREADS", "1")
ROOT = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT / "vendor"))

import numpy as np
from yahtzee import solver

cache = ROOT / "vendor" / "yahtzee" / "ev_table.npy"
if cache.exists():
    raise SystemExit(f"La table existe déjà : {cache}. La conserver ou la déplacer avant recalcul.")
table = solver.solve()
if table.shape != (8192, 64, 2) or not np.isfinite(table).all():
    raise RuntimeError("Table de valeurs invalide.")
if abs(float(table[0, 0, 0]) - 254.5896) > 0.02:
    raise RuntimeError(f"Score initial inattendu : {table[0, 0, 0]}")
np.save(cache, table)
print(f"Table enregistrée : {cache}")
