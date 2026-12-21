import os
import pandas as pd
import re

# Set the base directory containing all subjects
base_dir = "/home/data/path/tofreesurfer_EBC"  # Change this to your actual directory
output_dir = "/home/data/path/to/output"  # Directory where temporary CSV files will be stored
final_output_file = os.path.join(output_dir, "EBC_Freesurfer_data.csv")  # Final merged CSV

# List of .stats files to extract
stats_files_to_extract = {
    "aseg.stats",
    "wmparc.stats",
    "lh.aparc.a2009s.stats",
    "rh.aparc.a2009s.stats",
    "lh.BA_exvivo.stats",
    "rh.BA_exvivo.stats"
}

# Regular expression to match subject folder names like "sub-101"
subject_pattern = re.compile(r"^sub-\d{3}$")

# Function to parse aseg.stats (subcortical structures)
def parse_aseg_stats(stats_file):
    volume_data = {}
    with open(stats_file, 'r') as f:
        for line in f:
            if line.startswith("#") or line.strip() == "":
                continue
            fields = line.split()
            if len(fields) >= 5 and fields[0].isdigit():
                structure = f"aseg_{fields[4]}"
                volume = fields[3]
                volume_data[structure] = volume
    return volume_data

# Function to parse wmparc.stats separately
def parse_wmparc_stats(stats_file):
    volume_data = {}
    with open(stats_file, 'r') as f:
        for line in f:
            if line.startswith("#") or line.strip() == "":
                continue
            fields = line.split()
            if len(fields) >= 5 and fields[0].isdigit():
                structure = f"wmparc_{fields[4]}"
                volume = fields[3]
                volume_data[structure] = volume
    return volume_data

# Function to parse aparc.a2009s.stats (cortical thickness, area, volume)
def parse_aparc_a2009s_stats(stats_file, file_name):
    volume_data = {}
    with open(stats_file, 'r') as f:
        for line in f:
            if line.startswith("#") or "ColHeaders" in line:
                continue  # Skip comments and headers
            fields = line.split()
            if len(fields) >= 10:  # Ensure valid aparc.stats data row
                structure = f"{file_name}_{fields[0]}"  # Region name
                thickness = fields[4]  # Mean cortical thickness (mm)
                area = fields[2]  # Surface area (mm²)
                volume = fields[3]  # Cortical volume (mm³)

                # Ensure valid numeric values before adding
                try:
                    volume_data[f"{structure}_thickness"] = float(thickness)
                    volume_data[f"{structure}_volume"] = float(volume)
                except ValueError:
                    continue  # Skip lines that do not contain valid numeric values
                
    return volume_data


# Function to parse BA_exvivo.stats (Brodmann areas)
def parse_BA_exvivo_stats(stats_file, file_name):
    volume_data = {}
    with open(stats_file, 'r') as f:
        for line in f:
            if line.startswith("#") or "ColHeaders" in line:
                continue
            fields = line.split()
            if len(fields) >= 5:
                structure = f"{file_name}_{fields[0]}"
                volume = fields[3]
                volume_data[structure] = volume
    return volume_data

# Process each .stats file separately
csv_files = []
subjects = sorted([d for d in os.listdir(base_dir) if os.path.isdir(os.path.join(base_dir, d)) and subject_pattern.match(d)])

for file in stats_files_to_extract:
    file_data = []

    for subject in subjects:
        stats_dir = os.path.join(base_dir, subject, "stats")
        stats_file = os.path.join(stats_dir, file)

        if os.path.exists(stats_file):
            subject_data = {"Subject": subject}

            if file == "aseg.stats":
                volume_data = parse_aseg_stats(stats_file)
            elif file == "wmparc.stats":
                volume_data = parse_wmparc_stats(stats_file)
            elif file in {"lh.aparc.a2009s.stats", "rh.aparc.a2009s.stats"}:
                volume_data = parse_aparc_a2009s_stats(stats_file, file)
            elif file in {"lh.BA_exvivo.stats", "rh.BA_exvivo.stats"}:
                volume_data = parse_BA_exvivo_stats(stats_file, file)
            else:
                continue

            subject_data.update(volume_data)
            file_data.append(subject_data)

    # Convert data to DataFrame and save
    if file_data:
        df = pd.DataFrame(file_data)
        output_csv = os.path.join(output_dir, f"{file}.csv")
        df.to_csv(output_csv, index=False)
        csv_files.append(output_csv)

# Merge all CSV files into a final output
merged_df = pd.read_csv(csv_files[0])
for csv_file in csv_files[1:]:
    df = pd.read_csv(csv_file)
    merged_df = pd.merge(merged_df, df, on="Subject", how="outer")

# Save the final merged CSV
merged_df.to_csv(final_output_file, index=False)
print(f"Merged volume data saved to {final_output_file}")