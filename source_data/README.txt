This readme file was generated on 2025-06-09

-------------------
GENERAL INFORMATION
-------------------

Title of Dataset: Data from: Treating malignant hypertension with the low-sodium, low-protein, and low-fat rice diet

Author Contact Information (Name, Institution, Email, ORCID):

	Scott L. Sanoff MD MPH
	Department of Medicine, Division of Nephrology, Duke University School of Medicine
	scott.sanoff@duke.edu
	ORCID: 0009-0008-5783-1530

	Philip J. Klemmer, MD 
	School of Medicine, University of North Carolina at Chapel Hill
	philipjklemmer@gmail.com
	ORCID: 0009-0004-6517-0788

	Francis A. Neelon, MD
	School of Medicine, Duke University School of Medicine
	frankneelon@gmail.com
	ORCID: 0000-0003-2358-2763

	Jong Ok La
	Duke Molecular Physiology Institute, Duke University School of Medicine
	jongok.la@duke.edu
	ORCID: 0009-0004-3263-2851

	David Lopez
	Department of Medicine, Division of Nephrology, Duke University School of Medicine
	david.a.lopez@duke.edu
	ORCID: 0009-0004-8563-0104

	Anastacia Bohannon 
	Department of Medicine, Division of Nephrology, Duke University School of Medicine
	anastacia.bohannon@duke.edu
	ORCID: 0009-0000-4401-3426
	
	William McDowell
	Department of Medicine, Division of Nephrology, Duke University School of Medicine
	william.mcdowell@duke.edu
	ORCID: 0009-0005-8452-2192

	Fredrich C. Luft, MD
	Experimental and Clinical Research Center (ECRC), a cooperation of Charité - Universitätsmedizin Berlin and Max Delbrück Center for Molecular Medicine (MDC) Max Delbrück Center for Molecular Medicine
	friedrich.luft@charite.de
	ORCID: 0000-0002-8635-1199

	Yi-Ju Li, PhD
	Department of Biostatistics and Bioinformatics, Duke University School of Medicine
	yiju.li@duke.edu
	ORCID: 0000-0001-6996-4834

	Lin Pao-Hwa, PhD 
	Department of Medicine, Division of Nephrology, Duke University School of Medicine
	pao.hwa.lin@duke.edu
	ORCID: 0000-0001-5982-9241

Date of data collection: 1940-1982

Geographic location of data collection: Durham, NC

--------------------
DATA & FILE OVERVIEW
--------------------

File list (filenames, directory structure (for zipped files) and brief description of all data files):
 
data_dictionary_MH.xlsx - Data dictionary for the dataset used in the Treating malignant hypertension with the low-sodium, low-protein, and low-fat rice diet paper.

deidentified_mh.csv - Deidentified data used from the above paper. Data last updated 02-04-2025

MH_1stpaper_analysis_code.R - R code used to create the analysis for the above paper.

--------------------------
METHODOLOGICAL INFORMATION
--------------------------

Description of methods used for collection/generation of data: 

Statistical Analysis - Data described visually and numerically using median (IQR) for continuous variables, and frequency (percentage) for categorical variable. Linear regression and linear mixed effects models are used to analyze outcomes of interest. All analysis done using R version 4.4.3.

--------------------------
DATA-SPECIFIC INFORMATION <Create sections for EACH data file or set, as appropriate>
--------------------------

Variable/field list: deidentified_mh.csv
variable		data type	unit		description
record_id		character			Unique id for each individual.
sex			numeric				Patient's sex, 1 being male and 2 being female.
age_group		character	year		Age group of the patient, typically at the beginning of the study.
height_meters		numeric		meter		Patient's height in meters, typically taken at the beginning of the study.
day			numeric		day		Sequential count of days from when the patient began the program.
program_start_year	numeric		year		The year in which the patient began the rice diet.
bp_dia			integer		mmHg		Diastolic blood pressure reading.
bp_sys			integer		mmHg		Systolic blood pressure reading.
weight_meas_2		integer				Unit of measurement for the recorded weight, 1 being kilograms, 2 being pounds, and 3 being unknown.
weight_txt		numeric				Weight recorded.
bmi			numeric		kg/m2		Body Mass Index
corrected_eye_h		numeric				Hemorrhage found in fundus photograph: 1, no hemorrhage found: 0, other response or questionable data: 999.
corrected_eyes_e	numeric				Exudates found in fundus photograph: 1, no exudates found: 0, other response or questionable data: 999.
corrected_eye_p		numeric				Papilledema found in fundus photograph: 1, no papilledema found: 0, other response or questionable data: 999.
npn_cleaned		numeric		mg/dL		Non-protein nitrogen
medications_used	character			Medications used by the patient on the given day.

Variable/field list: MH_1stpaper_analysis_code.R
variable 			description
before1958			Indicator variable for whether patient started k-regimen before 1958-1-1 
time.in.program			Time in program, prior to 30-day break (in days)
time.in.program.total		Time in program, total (in days)
sbp.baseline			Average of available bp_sys recorded from day -7 to day 1
dbp.baseline			Average of available bp_dia recorded from day -7 to day 1
weight.entry			Average of available weight_kg recorded from day -2 to day 1
bmi.entry			Body Mass Index calculated using weight.entry and height_meters
ucl.entry			Average of available chloride_urine recorded from day -7 to day 1
npn.entry			Average of available npn_cleaned recorded from day -7 to day 1
meds.4weeks.yn			Indicator variable for whether patient used medication between day 0 and day 28
death.4w			Indicator variable for whether patient had DOD within 28 days from start of k-regimen 
baseline.class 			Class III if retinal hemorrhage only. Class IV if both retinal hemorrhage and papilledema. Class V if papilledema only
sbp.wX				Average of available bp_sys for week 1-4
dbp.wX				Average of available bp_dia for week 1-4
ucl.wX				Average of available chloride_urine for week 1-4
sbp.delta			sbp.w4 (or sbp.w3 if w4 not available) - sbp.baseline
dbp.delta			dbp.w4 (or dbp.w3 if w4 not available) - dbp.baseline	

-------------------------
USE and ACCESS INFORMATION <to be completed by RDR staff based upon information entered in metadata deposit form>
--------------------------

Data License: CC0

Other Rights Information: 

To cite the data: Lin, P-H., Neelon, F. A., Klemmer, P. J., Sanoff, S. L., & Li, Y-J. (2025). Data from: Treating malignant hypertension with the low-sodium, low-protein, and low-fat rice diet. Duke Research Data Repository. https://doi.org/10.7924/r4g167t53