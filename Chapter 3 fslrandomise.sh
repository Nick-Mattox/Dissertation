#!/bin/bash

# ----------------------------
# PATHS 
# ----------------------------
MERGE_DIR="/scratch/path/to/fslmerge_test" 
OUT_DIR="/scratch/path/to/fsl_test/group_analysis"
DESIGN="/scratch/path/to/fsl_test/design.mat"
CONTRAST="/scratch/path/to/fsl_test/design.con"

mkdir -p "$OUT_DIR"

module load fsl

# ----------------------------
# Get the RSI file names, can reduce to HNT and RND-RNT if necessary 
# ----------------------------
components=("FNT" "HND" "HNI" "HNT" "RND" "RNI" "RNT")

# ----------------------------
# EXPECTED SUBJECT COUNT
# ----------------------------
npts=$(grep NumPoints "$DESIGN" | awk '{print $2}')
echo "Design matrix expects $npts subjects"

# ----------------------------
# LOOP THROUGH METRICS
# ----------------------------
for comp in "${components[@]}"; do

    echo "--------------------------------------"
    echo "Processing $comp"
    echo "--------------------------------------"

    infile="${MERGE_DIR}/${comp}_NEW_all_subjects_ABCD_4D.nii.gz"

    # ----------------------------
    # Check file exists
    # ----------------------------
    if [[ ! -f "$infile" ]]; then
        echo "Missing merged file: $infile"
        continue
    fi

    # ----------------------------
    # Check number of volumes
    # ----------------------------
    nvols=$(fslnvols "$infile")
    echo "Volumes in file: $nvols"

    if [[ "$nvols" -ne "$npts" ]]; then
        echo "ERROR: $comp has $nvols volumes but design.mat has $npts rows"
        echo "Skipping to avoid invalid model"
        continue
    fi

    # ----------------------------
    # Create mask
    # ----------------------------
    mask="${MERGE_DIR}/${comp}_mask.nii.gz"
    echo "Creating mask: $mask"

    fslmaths "$infile" -Tmean -bin "$mask"

    # ----------------------------
    # Run randomise
    # ----------------------------
    echo "Running randomise for $comp"

    randomise \
        -i "$infile" \
        -o "${OUT_DIR}/${comp}_combined" \
        -d "$DESIGN" \
        -t "$CONTRAST" \
        -m "$mask" \
        -n 10000 \
        -T

    echo "Finished $comp"

done

echo "All metrics complete."