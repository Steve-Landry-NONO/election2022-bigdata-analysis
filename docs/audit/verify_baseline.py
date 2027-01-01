"""Independent, read-only audit of the two historical spreadsheets and PCA CSV.
Run from the repository root: python docs/audit/verify_baseline.py
Requires Python 3, openpyxl and numpy. Does not execute or modify the R scripts.
"""
import argparse
import csv
import hashlib
import json
from pathlib import Path
import numpy as np
from openpyxl import load_workbook


def git_blob_sha(path):
    data = path.read_bytes()
    return hashlib.sha1(f"blob {len(data)}\0".encode() + data).hexdigest()


def rows(path):
    with path.open("rb") as stream:
        wb = load_workbook(stream, read_only=True, data_only=True)
        result = list(wb.worksheets[0].values)
        wb.close()
    return result


OVERSEAS = {"ZA": "971", "ZB": "972", "ZC": "973", "ZD": "974",
            "ZM": "976", "ZN": "988", "ZP": "987", "ZS": "975",
            "ZW": "986", "ZX": "978"}


def canonical_key(dept, circo):
    # Source-specific normalization for these two 2022 files.
    if dept == "ZZ":
        return None  # French citizens abroad have no row in the INSEE file.
    if dept in OVERSEAS:
        return OVERSEAS[dept] + circo
    if len(dept) == 2 and (dept.isdigit() or dept in {"2A", "2B"}):
        return dept + "0" + circo
    raise ValueError(f"Unknown department: {dept}")


def main(root):
    ep = root / "data/resultats-par-niveau-cirlg-t1-france-entiere.xlsx"
    ip = root / "data/indic-stat-circonscriptions-legislatives-2022.xlsx"
    e = rows(ep)[1:]
    raw_insee = rows(ip)
    # Row 6: descriptive labels; rows 7-9: blank, variable codes, national average.
    i = raw_insee[9:]
    assert len(e) == 577 and len(i) == 566
    assert len({(r[0], r[2]) for r in e}) == len(e)
    assert len({r[0] for r in i}) == len(i)
    lookup = {r[0]: r for r in i}
    old_keys = [r[0] + r[2] for r in e]
    keys = [canonical_key(r[0], r[2]) for r in e]
    assert len({k for k in keys if k is not None}) == len(keys) - keys.count(None)
    joined = [lookup[k] for k in keys if k in lookup]
    assert len(joined) == 566
    unmatched = [{"departement": r[0], "circonscription": r[2]}
                 for r, k in zip(e, keys) if k not in lookup]
    assert all(r["departement"] == "ZZ" for r in unmatched)
    old_matches = sum(k in lookup for k in old_keys)
    assert old_matches == 0
    candidate_blocks = list(range(19, 103, 7))
    candidate_names = {tuple(r[j + 2] for j in candidate_blocks) for r in e}
    assert len(candidate_names) == 1
    counts = {name: sum(int(r[j]) for r in e) for name, j in
              [("inscrits", 5), ("abstentions", 6), ("votants", 8),
               ("blancs", 10), ("nuls", 13), ("exprimes", 16)]}
    anomalies = {
        "inscrits_vs_abstentions_plus_votants": sum(int(r[5]) != int(r[6]) + int(r[8]) for r in e),
        "votants_vs_blancs_plus_nuls_plus_exprimes": sum(int(r[8]) != int(r[10]) + int(r[13]) + int(r[16]) for r in e),
        "exprimes_vs_somme_voix": sum(int(r[16]) != sum(int(r[j + 4]) for j in candidate_blocks) for r in e),
    }
    assert not any(anomalies.values())
    # Historical numeric columns: 14 participation measures + 3 measures per candidate.
    cols = list(range(5, 19)) + [k for j in candidate_blocks for k in range(j + 4, j + 7)]
    matrix = np.asarray([[float(r[j]) for j in cols] for r in e])
    eigenvalues = np.linalg.eigvalsh(np.corrcoef(matrix, rowvar=False))[::-1]
    with (root / "results/acp_variance.csv").open(newline="", encoding="utf-8") as f:
        historical = np.asarray([float(r["eigenvalue"]) for r in csv.DictReader(f)])
    max_error = float(np.max(np.abs(eigenvalues - historical)))
    assert np.allclose(eigenvalues, historical, rtol=1e-8, atol=1e-10)
    missing = [sum(not isinstance(r[j], (int, float)) for r in joined)
               for j in range(2, 124)]
    report = {
        "source_git_blob_sha": {"elections": git_blob_sha(ep), "insee": git_blob_sha(ip)},
        "elections_rows": len(e), "elections_columns": len(e[0]),
        "insee_rows": len(i), "insee_indicators": len(i[0]) - 2,
        "old_key_matches": old_matches, "normalized_key_matches": len(joined),
        "unmatched": unmatched, "counts": counts,
        "weighted_abstention_percent": counts["abstentions"] / counts["inscrits"] * 100,
        "arithmetic_anomalies": anomalies,
        "insee_indicators_with_non_numeric_or_missing": sum(n > 0 for n in missing),
        "insee_full_numeric_rows": sum(all(isinstance(r[j], (int, float)) for j in range(2, 124)) for r in joined),
        "insee_missing_poverty": missing[96 - 2],
        "pca_shape": list(matrix.shape), "pca_max_eigenvalue_abs_error": max_error,
        "pca_first_2_cumulative_percent": float(eigenvalues[:2].sum() / eigenvalues.sum() * 100),
        "pca_first_5_cumulative_percent": float(eigenvalues[:5].sum() / eigenvalues.sum() * 100),
    }
    print(json.dumps(report, ensure_ascii=False, indent=2))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=Path("."))
    main(parser.parse_args().root)
