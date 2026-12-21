import os
import pandas as pd
import pydicom
from collections import defaultdict

def extract_dicom_info(dicom_dir):
    """
    Extracts Repetition Time (TR) and Number of Volumes for each scan type from DICOM headers.

    Parameters:
    dicom_dir (str): Directory containing DICOM files.

    Returns:
    dict: Dictionary mapping scan types to (TR, NumVolumes).
    """
    scan_info = defaultdict(lambda: {"TR": None, "NumVolumes": 0})

    for root, _, files in os.walk(dicom_dir):
        for file in files:
            if file.endswith(".dcm"):
                dicom_file = os.path.join(root, file)
                try:
                    dicom_data = pydicom.dcmread(dicom_file, stop_before_pixels=True)

                    # Use SeriesDescription or SeriesNumber to group scans
                    scan_type = dicom_data.SeriesDescription if hasattr(dicom_data, "SeriesDescription") else f"Series_{dicom_data.SeriesNumber}"
                    
                    # Extract TR if not already set
                    if scan_info[scan_type]["TR"] is None and hasattr(dicom_data, "RepetitionTime"):
                        scan_info[scan_type]["TR"] = float(dicom_data.RepetitionTime)  # TR in ms

                    # Count number of volumes
                    scan_info[scan_type]["NumVolumes"] += 1

                except Exception as e:
                    print(f"Error reading DICOM file {dicom_file}: {e}")

    return scan_info

def extract_scan_info(dicom_base_dir, output_csv):
    """
    Extracts TR and number of volumes for each scan type and saves them to a CSV file.

    Parameters:
    dicom_base_dir (str): Directory containing subject subdirectories with DICOM files.
    output_csv (str): Path to the output CSV file.
    """
    subject_data = []

    for subject in os.listdir(dicom_base_dir):
        subject_path = os.path.join(dicom_base_dir, subject)
        if os.path.isdir(subject_path):
            scan_info = extract_dicom_info(subject_path)

            for scan_type, values in scan_info.items():
                tr, num_volumes = values["TR"], values["NumVolumes"]
                total_duration = (tr * num_volumes) / 1000 if tr and num_volumes else None  # Convert ms to sec
                subject_data.append([subject, scan_type, tr, num_volumes, total_duration])

    # Convert to DataFrame
    final_df = pd.DataFrame(subject_data, columns=["Subject_ID", "Scan_Type", "TR (ms)", "NumVolumes", "TotalDuration_sec"])

    # Save to CSV
    final_df.to_csv(output_csv, index=False)
    print(f"Scan TR and volume data saved to {output_csv}")

# Example usage
dicom_directory = "/hpome/data/dset"  # Replace with actual directory containing DICOM files
final_output_csv = "/home/data/All Scan Times.csv"

extract_scan_info(dicom_directory, final_output_csv)

