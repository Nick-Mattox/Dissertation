import pandas as pd
import numpy as np
import os

# ----------------------------
# PATHS 
# ----------------------------
CSV_FILE = "Design_Mat.csv"
BASE_DIR = "/scratch/path/to/smooth_test"
OUTPUT_DIR = "/scratch/path/to/fsl_test"

os.makedirs(OUTPUT_DIR, exist_ok=True)

# ----------------------------
# LOAD DATA
# ----------------------------
df = pd.read_csv(CSV_FILE)

cols = [
    "Subject",
    "Combined_Strategy",
    "Age_Months",
    "Child_Gender",
    "Mean_FD",
    "Parent_Ed_Cont"
]

df = df[cols]

# ----------------------------
# DROP MISSING Combined_Strategy
# ----------------------------
before = len(df)
df = df.dropna(subset=["Combined_Strategy"])
after = len(df)

print(f"Dropped {before - after} subjects missing Combined_Strategy")

# ----------------------------
# CREATE SUBJECT IDs
# ----------------------------
df["sub_id"] = df["Subject"].apply(lambda x: f"sub-{int(x)}")

# ----------------------------
# APPLY REMAPPING
# ----------------------------
remap = {
    "sub-1041": "sub-1082",
    "sub-1080": "sub-1081"
}
df["sub_id"] = df["sub_id"].replace(remap)

# ----------------------------
# REMOVE DUPLICATES AFTER REMAPPING
# ----------------------------
before = len(df)
df = df.drop_duplicates(subset="sub_id", keep="first")
after = len(df)

print(f"Removed {before - after} duplicate subjects after remapping")

# ----------------------------
# FIND SUBJECTS WITH IMAGING DATA
# ----------------------------
imaging_subjects = sorted([
    d for d in os.listdir(BASE_DIR)
    if d.startswith("sub-") and os.path.isdir(os.path.join(BASE_DIR, d))
])

print(f"Found {len(imaging_subjects)} imaging subjects")

# ----------------------------
# INTERSECT behavioral + imaging
# ----------------------------
df = df[df["sub_id"].isin(imaging_subjects)]

print(f"Subjects after filtering: {len(df)}")

# ----------------------------
# SORT SUBJECTS
# ----------------------------
df = df.sort_values("sub_id")

# ----------------------------
# SAVE SUBJECT ORDER
# ----------------------------
subject_list_file = os.path.join(OUTPUT_DIR, "subjects_in_model.txt")
df["sub_id"].to_csv(subject_list_file, index=False, header=False)

print(f"Saved subject list to {subject_list_file}")

# ----------------------------
# BUILD DESIGN MATRIX
# ----------------------------
X = np.column_stack([
    np.ones(len(df)),                 # 1 Intercept
    df["Combined_Strategy"],          # 2 Main predictor
    df["Age_Months"],                # 3 Covariate
    df["Child_Gender"],              # 4 Covariate
    df["Mean_FD"],                   # 5 Covariate
    df["Parent_Ed_Cont"]             # 6 Covariate
])

# ----------------------------
# WRITE design.mat
# ----------------------------
mat_file = os.path.join(OUTPUT_DIR, "design.mat")

with open(mat_file, "w") as f:
    f.write("/NumWaves 6\n")
    f.write(f"/NumPoints {X.shape[0]}\n")
    f.write("/PPheights 1 1 1 1 1 1\n\n")
    f.write("/Matrix\n")
    for row in X:
        f.write(" ".join(f"{v:.6f}" for v in row) + "\n")

print(f"Wrote {mat_file}")

# ----------------------------
# WRITE design.con
# ----------------------------
con_file = os.path.join(OUTPUT_DIR, "design.con")

with open(con_file, "w") as f:
    f.write("/NumWaves 6\n")
    f.write("/NumContrasts 1\n")
    f.write("/PPheights 1\n\n")
    f.write("/Matrix\n")
    f.write("0 1 0 0 0 0\n")   # TEST Combined_Strategy

print(f"Wrote {con_file}")

print("DONE")