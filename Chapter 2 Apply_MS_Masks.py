#!/usr/bin/env python3

import os
import subprocess
import csv
import pandas as pd

# --------------------------------------------------
# Paths to manual segementation, RSI, and out directories
# --------------------------------------------------
MASK_ROOT = "/scratch/path/to/Label_Masks"
RSI_ROOT  = "/home/data/path/to/dwi_analysis"
OUT_CSV   = "/home/data/path/to/output.csv"

RSI_SUFFIXES = [
    "_FNT_space-orig.nii",
    "_HND_space-orig.nii",
    "_HNI_space-orig.nii",
    "_HNT_space-orig.nii",
    "_RND_space-orig.nii",
    "_RNI_space-orig.nii",
    "_RNT_space-orig.nii",
]

LABELS = [3, 4, 5, 6]
LABEL_NAMES = {3: "LA", 4: "RA", 5: "LP", 6: "RP"}

# --------------------------------------------------
# Subjects and their masks + RSI files
# Added this to adjust for sub-1041 being listed as 1082 at CIS
# and sub-1080 being listed as 1081 at CIS
# --------------------------------------------------
subjects = [
    {"name": "sub-1041", "mask_subj": "sub-1041", "rsi_subj": "sub-1082"},
    {"name": "sub-1080", "mask_subj": "sub-1080", "rsi_subj": "sub-1081"}
]

# --------------------------------------------------
# Prepare CSV headers and organization
# --------------------------------------------------
columns = ["Subject"]
for label in LABELS:
    for suf in RSI_SUFFIXES:
        col_base = "{}_{}".format(LABEL_NAMES[label], suf.replace("_space-orig.nii", "").lstrip("_"))
        columns.append(f"{col_base}_Mean")
        columns.append(f"{col_base}_Voxel_Count")

# --------------------------------------------------
# Process subjects
# --------------------------------------------------
with open(OUT_CSV, "w", newline="") as f:
    writer = csv.DictWriter(f, fieldnames=columns)
    writer.writeheader()

    for subj_info in subjects:
        subj_name = subj_info["name"]
        mask_subj = subj_info["mask_subj"]
        rsi_subj = subj_info["rsi_subj"]

        print(f"\nProcessing {subj_name} (mask: {mask_subj}, RSI: {rsi_subj})")
        row = {"Subject": subj_name}

        mask_dir = os.path.join(MASK_ROOT, mask_subj)
        rsi_dir  = os.path.join(RSI_ROOT, rsi_subj)

        # Find mask files
        mask_files = {}
        for f in os.listdir(mask_dir):
            for label in LABELS:
                if f.endswith(f"_label{label}.nii.gz"):
                    mask_files[label] = os.path.join(mask_dir, f)

        for label in LABELS:
            if label not in mask_files:
                print(f"   Missing label {label}")
                continue

            mask_file = mask_files[label]

            # Count voxels
            try:
                vc = subprocess.run(
                    ["3dBrickStat", "-non-zero", "-count", mask_file],
                    stdout=subprocess.PIPE,
                    universal_newlines=True,
                    check=True
                )
                voxels = int(vc.stdout.strip()) if vc.stdout.strip() else 0
            except Exception as e:
                print(f"   Error counting voxels for {mask_file}: {e}")
                voxels = 0

            for suf in RSI_SUFFIXES:
                # Find RSI file
                rsi_file = None
                for f in os.listdir(rsi_dir):
                    if f.endswith(suf):
                        rsi_file = os.path.join(rsi_dir, f)
                        break

                mean_val = ""
                voxel_count = ""

                if rsi_file and voxels > 0:
                    try:
                        mv = subprocess.run(
                            ["3dmaskave", "-quiet", "-mask", mask_file, rsi_file],
                            stdout=subprocess.PIPE,
                            universal_newlines=True,
                            check=True
                        )
                        mean_val = mv.stdout.strip()
                        voxel_count = voxels
                    except Exception as e:
                        print(f"   Error computing mean for {mask_file} and {rsi_file}: {e}")

                col_base = "{}_{}".format(LABEL_NAMES[label], suf.replace("_space-orig.nii", "").lstrip("_"))
                row[f"{col_base}_Mean"] = mean_val
                row[f"{col_base}_Voxel_Count"] = voxel_count

        writer.writerow(row)

print("\nExtraction complete.")
print("CSV written to:", OUT_CSV)


# Paths to bind with other subjects
full_csv = "/home/data/mpath/to//RSI_HPC_Values_all_subjects.csv"
two_sub_csv = "/home/data/path/to//RSI_HPC_Values_two_subjects.csv"
output_csv = "/home/data/path/to/RSI_HPC_Values_all_subjects_fixed.csv"

# Load the full CSV
df_full = pd.read_csv(full_csv)

# Load the corrected two-subject CSV
df_two = pd.read_csv(two_sub_csv)

# Subjects to update
subjects_to_update = df_two['Subject'].tolist()  # ['sub-1041', 'sub-1081']

# Remove the old rows for these subjects in the full CSV
df_full = df_full[~df_full['Subject'].isin(subjects_to_update)]

# Append the corrected rows
df_full = pd.concat([df_full, df_two], ignore_index=True)

# Optional: sort by subject to keep original ordering (sub-101→sub-140 then sub-1001→sub-1082)
sub_order = list(range(101, 141)) + list(range(1001, 1083))
df_full['sub_num'] = df_full['Subject'].str.replace('sub-', '').astype(int)
df_full['sub_order'] = df_full['sub_num'].apply(lambda x: sub_order.index(x) if x in sub_order else 9999)
df_full = df_full.sort_values('sub_order').drop(columns=['sub_num', 'sub_order'])

# Save updated CSV
df_full.to_csv(output_csv, index=False)

print("Updated CSV saved to:", output_csv)
