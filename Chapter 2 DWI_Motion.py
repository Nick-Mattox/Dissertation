#!/usr/bin/env python3

import subprocess
from pathlib import Path
import numpy as np
import csv
import sys

# -------------------------
# CONFIG
# -------------------------

DATA_ROOT = Path("/home/path/to/dset2")
OUT_ROOT = Path("/scratch/path/to/DWI_Motion")
OUT_ROOT.mkdir(parents=True, exist_ok=True)

CSV_FILE = OUT_ROOT / "DWI_motion_QC.csv"

SUBJECT_START = 1001
SUBJECT_END = 1082

# DWI filename pattern (use glob to account for different run number)
DWI_GLOB = "sub-*_ses-S1*_dwi.nii.gz"

# -------------------------
# CSV SETUP
# -------------------------

header = [
    "Subject",
    "Mean_FD",
    "Max_FD",
    "P95_FD",
    "Pct_FD_gt_0p5",
    "Pct_FD_gt_1p0"
]

with open(CSV_FILE, "w", newline="") as f:
    writer = csv.writer(f)
    writer.writerow(header)

# -------------------------
# MAIN LOOP
# -------------------------

for sid in range(SUBJECT_START, SUBJECT_END + 1):
    subject = f"sub-{sid}"
    print(f"\n=== Processing {subject} ===")

    subj_dir = DATA_ROOT / subject / "ses-S1" / "dwi"

    # Default NA row
    row_na = [subject, "NA", "NA", "NA", "NA", "NA"]

    if not subj_dir.exists():
        print(f"Directory not found: {subj_dir}")
        print("Writing NA row.")
        with open(CSV_FILE, "a", newline="") as f:
            csv.writer(f).writerow(row_na)
        continue

    # Find DWI file
    dwi_files = sorted(subj_dir.glob(DWI_GLOB))

    if len(dwi_files) == 0:
        print(f"No DWI file matching {DWI_GLOB} in {subj_dir}")
        print("Writing NA row.")
        with open(CSV_FILE, "a", newline="") as f:
            csv.writer(f).writerow(row_na)
        continue

    # If multiple, take the first (you can refine this later if needed)
    dwi_file = dwi_files[0]
    print(f"Using DWI file: {dwi_file}")

    # Output files
    motion_1d = OUT_ROOT / f"{subject}_motion.1D"
    fd_1d = OUT_ROOT / f"{subject}_FD.1D"
    volreg_out = OUT_ROOT / f"{subject}_volreg.nii.gz"

    # -------------------------
    # STEP 1: Run 3dvolreg
    # -------------------------

    cmd_volreg = [
        "3dvolreg",
        "-prefix", str(volreg_out),
        "-1Dfile", str(motion_1d),
        "-base", "0",
        "-zpad", "1",
        str(dwi_file)
    ]

    print("Running 3dvolreg...")
    # print(" ".join(cmd_volreg))

    try:
        subprocess.run(cmd_volreg, check=True)
    except subprocess.CalledProcessError as e:
        print(f"ERROR running 3dvolreg for {subject}")
        print(e)
        print("Writing NA row.")
        with open(CSV_FILE, "a", newline="") as f:
            csv.writer(f).writerow(row_na)
        continue

    # -------------------------
    # STEP 2: Compute FD
    # -------------------------

    cmd_fd = [
        "1d_tool.py",
        "-infile", str(motion_1d),
        "-derivative",
        "-collapse_cols", "euclidean_norm",
        "-write", str(fd_1d)
    ]

    print("Computing FD...")

    try:
        subprocess.run(cmd_fd, check=True)
    except subprocess.CalledProcessError as e:
        print(f"ERROR computing FD for {subject}")
        print(e)
        print("Writing NA row.")
        with open(CSV_FILE, "a", newline="") as f:
            csv.writer(f).writerow(row_na)
        continue

    # -------------------------
    # STEP 3: Load FD and summarize
    # -------------------------

    try:
        fd = np.loadtxt(fd_1d)

        # Handle edge case: single value
        if fd.ndim == 0:
            fd = np.array([fd])

        mean_fd = float(np.mean(fd))
        max_fd = float(np.max(fd))
        p95_fd = float(np.percentile(fd, 95))
        pct_above_05 = float(np.mean(fd > 0.5) * 100.0)
        pct_above_1 = float(np.mean(fd > 1.0) * 100.0)

        row = [
            subject,
            f"{mean_fd:.6f}",
            f"{max_fd:.6f}",
            f"{p95_fd:.6f}",
            f"{pct_above_05:.2f}",
            f"{pct_above_1:.2f}",
        ]

    except Exception as e:
        print(f"ERROR reading or summarizing FD for {subject}")
        print(e)
        print("Writing NA row.")
        row = row_na

    # -------------------------
    # STEP 4: Append to CSV
    # -------------------------

    with open(CSV_FILE, "a", newline="") as f:
        csv.writer(f).writerow(row)

    print(f"Finished {subject}")

# -------------------------
# DONE
# -------------------------

print("\nAll done.")
print("CSV written to:")
print(CSV_FILE)
