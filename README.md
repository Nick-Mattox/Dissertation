This repository contains all the R and Python scripts used in my dissertation work at FIU. The prefixes indicate which chapter each script supported. 

Chapter 1: Hippocampal, Parahippocampal, and Retrosplenial volumes predicting Geometric and Landmark strategy scores on a Spatial Reorientation Task.
The included scripts cover extracting manual and Freesurfer segmentation volumes from each region of interest, and dice similarity coefficients calculations
for the former. It also includes the scripts to extract and calculate T1 scan times, which were used as a proxy for motion. The GAM testing script 
was an early model attempted, but the final version used a probit model. The results and tables/figures created via these scripts are reported in
the paper at this link: https://doi.org/10.1111/desc.70327 

Chapter 2: Same ROIs and outcomes are chapter 1, but using Restriction Spectrum Imaging (RSI) rather than volumes. These scripts include processes
to apply manual and Freesurfer segmentation masks to diffusion images, extract DWI motion paremeters, and conduct multiple imputation using Blimp.

Chapter 3: Uses RSI to examine gray and white matter clusters associated with Spatial Reorientation task accuracy. The chapter 3 scripts cover building
the design matrix for the full-brain analysis, using fslramdomise, and visualizing the results as clusters and based on anatomical boundaries.

The script Make Atlas Image.R is a summary of the results across these 3 chapters, which is displayed in the image Atlas Image.pdf. 
