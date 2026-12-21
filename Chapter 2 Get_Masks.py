#!/usr/bin/env python3

import os
import subprocess

# -------------------------------------------------
# Manual segmentation mask root directories for EBC and Seahorse participants
# -------------------------------------------------
EBC_ROOT = "/home/data/path/to/first group of masks"
SEA_ROOT = "/home/data/path/to/second group of masks"

OUT_ROOT = "/scratch/path/to/Label_Masks"
os.makedirs(OUT_ROOT, exist_ok=True)

# -------------------------------------------------
# Labels to extract from manual segmentation files  
# 3 = Left anterior hippocampus
# 4 = Right anterior hippocampus
# 5 = Left posterior hippocampus
# 6 = Right posterior hippocampus
# -------------------------------------------------
LABELS = [3, 4, 5, 6]

# -------------------------------------------------
# Mask selection control
# -------------------------------------------------

# Subjects who should use the second mask, based on comparison of manual segmentation masks during visual QC
USE_SECOND_MASK = {
    "sub-101",
    "sub-102",
    "sub-104",
    "sub-107",
    "sub-109",
    "sub-110",
    "sub-115",
    "sub-119",
    "sub-120",
    "sub-121",
    "sub-122",
    "sub-123",
    "sub-124",
    "sub-125",
    "sub-130",
    "sub-137",
    "sub-139",
    "sub-1001",
    "sub-1009",
    "sub-1011",
    "sub-1012",
    "sub-1013",
    "sub-1014",
    "sub-1016",
    "sub-1017",
    "sub-1018",
    "sub-1019",
    "sub-1024",
    "sub-1057",
    "sub-1059",
}

# Filename templates for the two masks
MASK1_TEMPLATE = "COPY_{subj}_T1w.nii.gz"
MASK2_TEMPLATE = "CCOPY_{subj}_T1w.nii.gz"   

# -------------------------------------------------
# Main loop over both EBC and SEA root directories 
# -------------------------------------------------
for root in [EBC_ROOT, SEA_ROOT]:

    if not os.path.isdir(root):
        continue

    for entry in sorted(os.listdir(root)):
        if not entry.startswith("sub-"):
            continue

        subj_dir = os.path.join(root, entry)

        if not os.path.isdir(subj_dir):
            continue

        # Skip the EBC directory when looping SEA_ROOT
        if root == SEA_ROOT and entry == "EBC":
            continue

        subj = entry

        # Choose which mask to use for this subject
        if subj in USE_SECOND_MASK:
            mask_name = MASK2_TEMPLATE.format(subj=subj)
        else:
            mask_name = MASK1_TEMPLATE.format(subj=subj)

        t1_mask = os.path.join(subj_dir, mask_name)

        if not os.path.isfile(t1_mask):
            print(f"{subj}: missing selected mask ({mask_name}), skipping")
            continue

        print(f"Extracting labels for {subj} using {mask_name}")

        subj_out = os.path.join(OUT_ROOT, subj)
        os.makedirs(subj_out, exist_ok=True)

        # -------------------------------------------------
        # Label extraction 
        # -------------------------------------------------
        for val in LABELS:
            out_mask = os.path.join(subj_out, f"{subj}_label{val}.nii.gz")

            cmd = [
                "3dcalc",
                "-a", t1_mask,
                "-expr", f"equals(a,{val})",
                "-prefix", out_mask,
                "-overwrite"
            ]

            result = subprocess.run(
                cmd,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True
            )

            if result.returncode != 0:
                print(f"ERROR extracting label {val} for {subj}")
                print(result.stderr)

print("Label extraction complete.")
