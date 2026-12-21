import os
import pandas as pd

# Define subject ID ranges
EBC_subjects = [f"sub-{i}" for i in range(101, 140)]
SEA_subjects = [f"sub-{i}" for i in range(1001, 1082)]
all_subjects = EBC_subjects + SEA_subjects

# Define columns
columns = ["Subject", "Mean_3", "Volume_3", "Mean_4", "Volume_4", "Mean_5", "Volume_5", "Mean_6", "Volume_6"]

# Function to extract values from a given .txt file
def extract_values_from_file(file_path):
    try:
        with open(file_path, "r") as f:
            lines = f.readlines()
            values = lines[2].split()  # Extract the third line (index 2) and split values
            return values
    except Exception as e:
        print(f"Error reading {file_path}: {e}")
        return ["NA"] * 8  # Return NA values for missing data

def compile_data(base_dirs, output_dir, output_filename, suffix):
    data = []
    for subject in all_subjects:
        values = ["NA"] * 8
        for base_dir in base_dirs:
            file_path = os.path.join(base_dir, f"{subject}_{suffix}")
            if os.path.exists(file_path):
                values = extract_values_from_file(file_path)
                break  # Stop searching if found
        data.append([subject] + values)
    
    # Create DataFrame
    df = pd.DataFrame(data, columns=columns)
    
    # Determine output directory based on base_dirs
    output_path = os.path.join(output_dir, output_filename)
    df.to_csv(output_path, index=False)
    print(f"CSV saved: {output_path}")

# Define base directories where files are stored
EBC_base_dir = "/home/data/dset/path/to/EBC"
SEA_base_dir = "/home/data/path/to/hpc_manual_seg"
output_dir = "/home/data/path/to/output"  # 

# Compile data for both types of ROI stats
compile_data([EBC_base_dir, SEA_base_dir], output_dir, "ROI_Stats.csv", "AP_ROI_Stats.txt")
compile_data([EBC_base_dir, SEA_base_dir], output_dir, "2nd_Tracing_ROI_Stats.csv", "AP_2nd_Tracing_ROI_Stats.txt")