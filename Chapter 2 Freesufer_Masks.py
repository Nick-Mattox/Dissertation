#!/usr/bin/env python3
import os
import subprocess

# --------------------------
# Configuration for FreeSurfer labels. You can change these labels to any other FS labels. 
# --------------------------

LABELS = {
    "G_cingul-Post-ventral": {
        "lh": 11131,
        "rh": 12131
    },
    "G_oc-temp_med-Parahip": {
        "lh": 11174,
        "rh": 12174
    }
}

OUT_ROOT = "/scratch/path/to//FS_Masks"
os.makedirs(OUT_ROOT, exist_ok=True)

# --------------------------
# FS subject remapping
# --------------------------
# key = output subject
# value = subject whose FS segmentation should be used to account for misnamings 

FS_REMAP = {
    "sub-1041": "sub-1082",
    "sub-1080": "sub-1081",
}

# --------------------------
# Set up cohorts for EBC and SEA participants 
# --------------------------

COHORTS = [
    {
        "name": "EBC",
        "subjects": [f"sub-{i:03d}" for i in range(101, 141)],
        "FS_ROOT": "/home/data/path/to//freesurfer_EBC",
        "t1_func": lambda subj: os.path.join(
            "/home/data/path/to//EBC",
            subj,
            f"{subj}_T1w.nii.gz"
        )
    },
    {
        "name": "SEA",
        "subjects": [f"sub-{i:04d}" for i in range(1001, 1083)],
        "FS_ROOT": "/home/data/path/to/freesurfer_SEA",
        "t1_func": lambda subj: os.path.join(
            "/home/data/path/to//hpc_manual_seg",
            subj,
            f"COPY_{subj}_T1w.nii.gz"
        )
    }
]

# --------------------------
# Main Loop
# --------------------------

for cohort in COHORTS:
    print(f"\n==============================")
    print(f"Processing cohort: {cohort['name']}")
    print(f"==============================\n")

    for subj in cohort["subjects"]:

        # Which FS subject should we actually use?
        fs_subj = FS_REMAP.get(subj, subj)

        fs_mgz = os.path.join(cohort["FS_ROOT"], fs_subj, "mri", "aparc.a2009s+aseg.mgz")
        manual_t1 = cohort["t1_func"](subj)

        subj_out_dir = os.path.join(OUT_ROOT, subj)
        os.makedirs(subj_out_dir, exist_ok=True)

        print(f"[{subj}] Using FS from: {fs_subj}")
        print(f"[{subj}] Using T1 from: {subj}")

        if not os.path.exists(fs_mgz):
            print(f"[{subj}] Missing FreeSurfer MGZ: {fs_mgz}, skipping.")
            continue

        if not os.path.exists(manual_t1):
            print(f"[{subj}] Missing manual T1: {manual_t1}, skipping.")
            continue

        for roi_name, hemis in LABELS.items():
            print(f"[{subj}] Processing {roi_name}...")

            for hemi in ["lh", "rh"]:
                label = hemis[hemi]

                native_mask = os.path.join(subj_out_dir, f"{subj}_{roi_name}_{hemi}_native.nii.gz")
                final_mask  = os.path.join(subj_out_dir, f"{subj}_{roi_name}_{hemi}.nii.gz")

                try:
                    # Extract hemisphere ROI
                    subprocess.run([
                        "mri_binarize",
                        "--i", fs_mgz,
                        "--match", str(label),
                        "--o", native_mask
                    ], check=True)

                    # Resample to manual T1
                    subprocess.run([
                        "mri_vol2vol",
                        "--mov", native_mask,
                        "--targ", manual_t1,
                        "--o", final_mask,
                        "--regheader",
                        "--nearest"
                    ], check=True)

                    # Cleanup native
                    os.remove(native_mask)

                    # --------------------------
                    # Sanity check: voxel count
                    # --------------------------
                    result = subprocess.run(
                        ["3dBrickStat", "-non-zero", "-count", final_mask],
                        stdout=subprocess.PIPE,
                        universal_newlines=True,
                        check=True
                    )
                    count = int(result.stdout.strip()) if result.stdout.strip() else 0

                    if count == 0:
                        print(f"WARNING: [{subj}] {roi_name} {hemi} mask is EMPTY!")
                    else:
                        print(f"[{subj}] {roi_name} {hemi} voxel count: {count}")

                except subprocess.CalledProcessError as e:
                    print(f"ERROR processing {subj} {roi_name} {hemi}: {e}")

print("\nAll FreeSurfer cortical ROI hemisphere masks processed.")
