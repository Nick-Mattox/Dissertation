import os
import subprocess

def process_subjects(base_dir, start_id, end_id, output_prefix):
    """
    Process ROI data for subjects.

    Parameters:
    - base_dir (str): Directory where subject directories are located.
    - start_id (int): Starting subject ID.
    - end_id (int): Ending subject ID.
    - output_prefix (str): Prefix for the output file names.

    Returns:
    - None
    """
    for i in range(start_id, end_id + 1):
        subject_id = f"sub-{i}"
        subject_dir = os.path.join(base_dir, subject_id)

        if not os.path.isdir(subject_dir):
            print(f"Subject directory not found: {subject_dir}")
            continue

        print(f"Processing data for subject: {subject_id}")

        roi_file = os.path.join(subject_dir, f"COPY_{subject_id}_T1w.nii.gz")
        if not os.path.isfile(roi_file):
            print(f"ROI file not found for subject: {subject_id}")
            continue

        output_file = os.path.join(subject_dir, f"{subject_id}_{output_prefix}_ROI_Stats.txt")

        afni_command = [
            "3dROIstats",
            "-mask", roi_file,
            "-nzvolume",
            "-mask_f2short",
            "-1Dformat",
            os.path.join(subject_dir, f"{subject_id}_T1w.nii.gz")
        ]

        try:
            with open(output_file, "w") as output:
                subprocess.run(afni_command, stdout=output, check=True)
            print(f"Statistics dumped to: {output_file}")
        except subprocess.CalledProcessError as e:
            print(f"Error processing subject {subject_id}: {e}")


def collect_volumes(base_dir, start_id, end_id, output_file, output_prefix):
    """
    Collect volume data into a single file.

    Parameters:
    - base_dir (str): Directory where subject directories are located.
    - start_id (int): Starting subject ID.
    - end_id (int): Ending subject ID.
    - output_file (str): Path to the consolidated output file.
    - output_prefix (str): Prefix of the volume files to collect.

    Returns:
    - None
    """
    with open(output_file, "w") as consolidated:
        for i in range(start_id, end_id + 1):
            subject_id = f"sub-{i}"
            subject_dir = os.path.join(base_dir, subject_id)

            volume_file = os.path.join(subject_dir, f"{subject_id}_{output_prefix}_ROI_Stats.txt")
            if not os.path.isfile(volume_file):
                print(f"Volume file not found for subject: {subject_id}")
                continue

            with open(volume_file, "r") as vf:
                consolidated.write(vf.read())

            print(f"Appended data for subject: {subject_id}")

def process_second_tracings(base_dir, start_id, end_id, output_prefix):
    """
    Process second tracing ROI data for subjects.

    Parameters:
    - base_dir (str): Directory where subject directories are located.
    - start_id (int): Starting subject ID.
    - end_id (int): Ending subject ID.
    - output_prefix (str): Prefix for the output file names.

    Returns:
    - None
    """
    for i in range(start_id, end_id + 1):
        subject_id = f"sub-{i}"
        subject_dir = os.path.join(base_dir, subject_id)

        if not os.path.isdir(subject_dir):
            print(f"Subject directory not found: {subject_dir}")
            continue

        print(f"Processing second tracing data for subject: {subject_id}")

        roi_file = os.path.join(subject_dir, f"CCOPY_{subject_id}_T1w.nii.gz")
        if not os.path.isfile(roi_file):
            print(f"Second tracing ROI file not found for subject: {subject_id}")
            continue

        output_file = os.path.join(subject_dir, f"{subject_id}_{output_prefix}_2nd_Tracing_ROI_Stats.txt")

        afni_command = [
            "3dROIstats",
            "-mask", roi_file,
            "-nzvolume",
            "-mask_f2short",
            "-1Dformat",
            os.path.join(subject_dir, f"{subject_id}_T1w.nii.gz")
        ]

        try:
            with open(output_file, "w") as output:
                subprocess.run(afni_command, stdout=output, check=True)
            print(f"Statistics dumped to: {output_file}")
        except subprocess.CalledProcessError as e:
            print(f"Error processing second tracing for subject {subject_id}: {e}")


def collect_second_tracing_volumes(base_dir, start_id, end_id, output_file, output_prefix):
    """
    Collect second tracing volume data into a single file.

    Parameters:
    - base_dir (str): Directory where subject directories are located.
    - start_id (int): Starting subject ID.
    - end_id (int): Ending subject ID.
    - output_file (str): Path to the consolidated output file.
    - output_prefix (str): Prefix of the second tracing volume files to collect.

    Returns:
    - None
    """
    with open(output_file, "w") as consolidated:
        for i in range(start_id, end_id + 1):
            subject_id = f"sub-{i}"
            subject_dir = os.path.join(base_dir, subject_id)

            volume_file = os.path.join(subject_dir, f"{subject_id}_{output_prefix}_2nd_Tracing_ROI_Stats.txt")
            if not os.path.isfile(volume_file):
                print(f"Second tracing volume file not found for subject: {subject_id}")
                continue

            with open(volume_file, "r") as vf:
                consolidated.write(vf.read())

            print(f"Appended second tracing data for subject: {subject_id}")