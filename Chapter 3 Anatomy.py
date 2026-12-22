#!/usr/bin/env python3

import os
import numpy as np
import pandas as pd
import nibabel as nib
import matplotlib.pyplot as plt
from nilearn import plotting
from nilearn.image import new_img_like
from matplotlib.colors import ListedColormap
from scipy.ndimage import binary_dilation

# ======================================================
# PATHS
# ======================================================

BASE = "/scratch/path/toA/fsl_test/alt_randomise/outputs"

GM_DIR = os.path.join(
    BASE,
    "Expanded_Cluster_Reports/TFCE_GM_Nearest"
)

FIG_DIR = os.path.join(BASE, "Figures")
os.makedirs(FIG_DIR, exist_ok=True)

components = ["HNT", "RND", "RNI", "RNT"]

THRESH = "UNCORRECTED_p005"

OUT_FIG = os.path.join(
    FIG_DIR,
    "TFCE_p005_SELECTED_CLUSTERS_ONLY.png"
)

# ======================================================
# KEEP ONLY THESE CLUSTERS
# ======================================================

KEEP = {

    "HNT": [14, 15, 16, 17],

    "RND": [
        8, 9, 11, 12, 13,
        15, 16, 17, 18, 19, 20, 21, 22
    ],

    "RNI": [5, 7],

    "RNT": [
        14, 15, 16, 17, 18, 19, 20, 21,
        22, 23, 24, 26, 27, 28, 29, 31
    ]
}

# ======================================================
# COLOR PALETTE
# ======================================================

colors = [
    "red", "blue", "lime", "gold", "magenta",
    "cyan", "orange", "purple", "deeppink",
    "yellowgreen", "brown", "pink", "teal",
    "navy", "coral", "darkgreen", "darkred"
]

# ======================================================
# MAKE CLUSTERS LOOK BIGGER / MORE CONTINUOUS
# ======================================================

# 0 = none
# 1 = mild
# 2 = moderate
# 3 = strong
DILATION_ITERATIONS = 2

# ======================================================
# LOAD TABLES
# ======================================================

cluster_tables = {}

all_cluster_ids = []

for comp in components:

    f = os.path.join(
        GM_DIR,
        f"{comp}_{THRESH}_cluster_report.csv"
    )

    if not os.path.exists(f):
        continue

    df = pd.read_csv(f)
    cluster_tables[comp] = df

    for cid in KEEP[comp]:
        all_cluster_ids.append(cid)

all_cluster_ids = sorted(set(all_cluster_ids))

# consistent color mapping across panels
color_map = {
    cid: colors[i % len(colors)]
    for i, cid in enumerate(all_cluster_ids)
}

# ======================================================
# FIGURE
# ======================================================

fig = plt.figure(figsize=(28, 20))

for i, comp in enumerate(components, start=1):

    ax = fig.add_subplot(2, 2, i)

    cluster_file = os.path.join(
        GM_DIR,
        f"{comp}_{THRESH}_cluster_index.nii.gz"
    )

    if not os.path.exists(cluster_file):
        continue

    img = nib.load(cluster_file)
    data = img.get_fdata()

    out = np.zeros(data.shape)

    keep_ids = KEEP[comp]

    # Only keep requested clusters
    for cid in keep_ids:

        mask = (data == cid)

        if np.sum(mask) == 0:
            continue

        # enlarge / smooth cluster appearance
        if DILATION_ITERATIONS > 0:
            mask = binary_dilation(
                mask,
                iterations=DILATION_ITERATIONS
            )

        out[mask] = cid

    out_img = new_img_like(img, out)

    cmap = ListedColormap(
        ["black"] + [color_map[cid] for cid in all_cluster_ids]
    )

    plotting.plot_glass_brain(
        out_img,
        display_mode="lyrz",
        threshold=0.5,
        cmap=cmap,
        colorbar=False,
        plot_abs=False,
        black_bg=False,
        axes=ax,
        title=f"{comp} (Selected p < .005)",
        figure=fig
    )

plt.tight_layout()

plt.savefig(
    OUT_FIG,
    dpi=600,
    bbox_inches="tight"
)

print(f"Saved figure: {OUT_FIG}")