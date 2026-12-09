# BIOS 611 Final Project

This repository contains final project for BIOS 611. 

# Rice Diet Study

## Project Overview

This project aims to reproduce selected figures and statistical analyses from the original publication investigating the effects of the Rice Diet on patients with malignant hypertension. 

### Reference

**Sanoff SL, et al. [*Treating Malignant Hypertension With the Low-Sodium, Low-Protein, and Low-Fat Rice Diet.*](https://pmc.ncbi.nlm.nih.gov/articles/PMC12711289/) Hypertension.**

### Objectives
- Reproduce figures 2-4 and statistical analyses from the original publication.
- Establish a reproducible data analysis workflow. 

### Data 
The data that support the findings of this study are available in the Duke Research Data Repository at [https://research.repository.duke.edu/](https://research.repository.duke.edu/).

### Repository Structure
- source_data/: data files
- code/: data cleaning and analysis scripts
- Dockerfile: Reproducible computing environment
- README.md: project documentation

Below folders will be created: 
- out/: generated final figures and analysis outputs
- derived_data/: generated data and model outputs from data cleaning and analyses


### Reproducibility Instructions
0. Open terminal
1. Clone the repository
    - `git clone https://github.com/janela227/bios611_finalproject.git`
    - `cd bios611_finalproject`: navigate to the project folder
3. Run docker 
    - `open -a Docker`
4. Build Docker image using the provided Dockerfile
    - `chmod +x ./start.sh`
    - `./start.sh`
5. Go to http://localhost:8787/. Login using 'rstudio' Username and provided password.
6. Go to terminal in Rstudio and generate results using Makefile 
    - `cd work`
    - `make all` : to produce all results
    - `make out/FinalReport.html` : to produce final report

#### Note on Reproducibility:
The analysis results presented in this report differ from results in the original publication due to limitations in data availability. For example, patient's age values are not available in the publicly accessible dataset; therefore, age groups are reported instead. Other differences in variable availability and analytical methods may also contribute to discrepancies between the reproduced and originally published results.

