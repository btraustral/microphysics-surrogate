from pathlib import Path
import csv
import re
import statistics
import subprocess
from collections import defaultdict


ROOT = Path("/home/bastian/Microfisica")
CSV_PATH = ROOT / "datasets" / "warm1" / "wdm6_samples.csv"
NC_PATH = ROOT / "KiD-A-master-Tau" / "namelists" / "warm1_out.nc"


def run(cmd):
    return subprocess.check_output(cmd, text=True)


def parse_ncdump_1d(var_name, nc_path):
    text = run(["ncdump", "-v", var_name, str(nc_path)])
    match = re.search(r"data:\s*\n\s*" + re.escape(var_name) + r"\s*=\s*(.*?);\s*\n\}", text, re.S)
    if not match:
        raise ValueError(f"Could not parse variable {var_name!r} from ncdump output")
    raw = match.group(1)
    return [float(x) for x in re.findall(r"[-+]?\d*\.?\d+(?:[Ee][-+]?\d+)?", raw)]


def summarize_csv():
    sample_levels = defaultdict(int)
    sample_time = {}
    level_values = set()
    n_rows = 0
    sentinel_counts = defaultdict(int)

    tracked_fields = [
        "qr_pre_kgkg",
        "qi_pre_kgkg",
        "qs_pre_kgkg",
        "qg_pre_kgkg",
        "dqr_mphys_kgkgs",
        "dqi_mphys_kgkgs",
        "dqs_mphys_kgkgs",
        "dqg_mphys_kgkgs",
    ]

    with CSV_PATH.open() as f:
        reader = csv.DictReader(f)
        for row in reader:
            n_rows += 1
            sid = int(row["sample_id"])
            lev = int(row["level_index"])
            sample_levels[sid] += 1
            sample_time[sid] = int(row["time_step"])
            level_values.add(lev)
            for field in tracked_fields:
                val = float(row[field])
                if abs(val) >= 900.0:
                    sentinel_counts[field] += 1

    n_samples = len(sample_levels)
    n_levels = len(level_values)
    print("CSV summary")
    print("  rows:", n_rows)
    print("  samples:", n_samples)
    print("  levels:", n_levels)
    print("  rows match samples*levels:", n_rows == n_samples * n_levels)
    print("  unique level counts per sample:", sorted(set(sample_levels.values())))
    print("  sentinel counts:", dict(sentinel_counts))
    return sample_time


def consistency_checks():
    checks = {
        "theta": ("theta_pre_K", "theta_post_K", "dtheta_mphys_Ks"),
        "qv": ("qv_pre_kgkg", "qv_post_kgkg", "dqv_mphys_kgkgs"),
        "qc": ("qc_pre_kgkg", "qc_post_kgkg", "dqc_mphys_kgkgs"),
        "qr": ("qr_pre_kgkg", "qr_post_kgkg", "dqr_mphys_kgkgs"),
        "nc": ("nc_pre_numkg", "nc_post_numkg", "dnc_mphys_numkgs"),
        "nr": ("nr_pre_numkg", "nr_post_numkg", "dnr_mphys_numkgs"),
    }
    residuals = {name: [] for name in checks}

    with CSV_PATH.open() as f:
        reader = csv.DictReader(f)
        for row in reader:
            dt_sub = float(row["dt_sub_s"])
            for name, (pre_col, post_col, tend_col) in checks.items():
                pre = float(row[pre_col])
                post = float(row[post_col])
                tend = float(row[tend_col])
                if max(abs(pre), abs(post), abs(tend)) >= 900.0:
                    continue
                residuals[name].append(abs(post - (pre + tend * dt_sub)))

    print("Consistency checks")
    for name, values in residuals.items():
        if values:
            print(
                f"  {name}: n={len(values)} mean_abs={statistics.fmean(values):.6e} max_abs={max(values):.6e}"
            )
        else:
            print(f"  {name}: no valid rows")


def inspect_netcdf(sample_time):
    header = run(["ncdump", "-h", str(NC_PATH)])
    time_values = parse_ncdump_1d("time", NC_PATH)
    missing_from_csv = [int(t) for t in time_values if int(t) not in set(sample_time.values())]

    print("NetCDF summary")
    print("  diagnostic snapshots:", len(time_values))
    print("  first times:", time_values[:5])
    print("  last times:", time_values[-5:])
    if len(time_values) > 1:
        spacings = [b - a for a, b in zip(time_values[:-1], time_values[1:])]
        print("  unique spacing:", sorted(set(spacings)))
    print("  all diagnostic times present in CSV:", len(missing_from_csv) == 0)
    print("  selected variables present:")
    for token in [
        "theta(z, time)",
        "temperature(z, time)",
        "vapour(z, time)",
        "cloud_mass(z, time)",
        "rain_mass(z, time)",
        "dtheta_mphys(z, time)",
        "dqv_mphys(z, time)",
    ]:
        print(f"    {token}: {token in header}")


def main():
    if not CSV_PATH.exists():
        raise SystemExit(f"Missing CSV: {CSV_PATH}")
    if not NC_PATH.exists():
        raise SystemExit(f"Missing NetCDF: {NC_PATH}")
    sample_time = summarize_csv()
    consistency_checks()
    inspect_netcdf(sample_time)


if __name__ == "__main__":
    main()
