import os
import nibabel as nib
import numpy as np

def dice_coefficient(mask1, mask2):
    """
    Compute the Dice coefficient between two binary masks.

    Parameters:
    - mask1 (numpy array): First binary mask.
    - mask2 (numpy array): Second binary mask.

    Returns:
    - dice (float): Dice similarity coefficient.
    """
    intersection = np.sum((mask1 > 0) & (mask2 > 0))
    total = np.sum(mask1 > 0) + np.sum(mask2 > 0)

    if total == 0:
        return 1.0  # If both masks are empty, return perfect overlap

    return 2.0 * intersection / total

def process_subjects_for_dice(base_dir_1, base_dir_2, start_id, end_id, output_file):
    """
    Compute Dice coefficients for all subjects using two separate base directories.

    Parameters:
    - base_dir_1 (str): Directory where the first set of masks are located.
    - base_dir_2 (str): Directory where the second set of masks are located.
    - start_id (int): Starting subject ID.
    - end_id (int): Ending subject ID.
    - output_file (str): Path to the output file for storing Dice coefficients.

    Returns:
    - None
    """
    with open(output_file, "w") as out_f:
        out_f.write("Subject_ID,Dice_Coefficient\n")

        for i in range(start_id, end_id + 1):
            subject_id = f"sub-{i}"
            mask1_path = os.path.join(base_dir_1, subject_id, f"COPY_{subject_id}_T1w.nii.gz")
            mask2_path = os.path.join(base_dir_2, subject_id, f"CCOPY_{subject_id}_T1w.nii.gz")

            if not os.path.isfile(mask1_path) or not os.path.isfile(mask2_path):
                print(f"Missing masks for subject {subject_id}, skipping...")
                continue

            print(f"Processing subject {subject_id}...")

            mask1 = nib.load(mask1_path).get_fdata()
            mask2 = nib.load(mask2_path).get_fdata()

            dice = dice_coefficient(mask1, mask2)
            out_f.write(f"{subject_id},{dice:.4f}\n")
            print(f"Dice coefficient for {subject_id}: {dice:.4f}")

# Example usage
EBC_base_dir = "/home/data/path/toEBC"  # Path to directory for pilot 
SEA_base_dir = "/home/data/path/to/hpc_manual_seg"  # Path to directory for Seahorse
EBC_start_sub_ = sub-101
EBC_end_sub = sub-140
EBC_output_file_path = "/home/data/EBC_dice_coefficients.csv"  # Change to desired output path
SEA_start_sub = sub-1001
SEA_end_sub = sub-1082
SEA_output_file_path = "/home/data/SEA_dice_coefficients.csv"  # Change to desired output path

process_subjects_for_dice(EBC_base_dir, SEA_base_dir, EBC_start_sub, EBC_end_sub, EBC_output_file_path, SEA_start_sub, SEA_end_sub, SEA_output_file_path)
