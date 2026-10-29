SHELL := /bin/bash -l

.PHONY: all clean

all: derived_data/mh_clean.csv \
out/table1.html \
out/figure2.png \
out/figure3a.png \
out/figure3b.png \
out/figure3c.png

clean:
	rm -rf derived_data/*
	rm -rf out/*

# This creates a cleaned dataframe 
derived_data/mh_clean.csv: source_data/deidentified_mh.csv \
source_data/ucl_mh.csv \
code/clean_data.R
	Rscript code/clean_data.R
 
out/table1.html: derived_data/mh_clean.csv \
code/table1.R
	Rscript code/table1.R
	
out/figure2.png: derived_data/mh_clean.csv \
code/figure2.R
	Rscript code/figure2.R

out/figure3a.png: derived_data/mh_clean.csv \
code/figure3a.R
	Rscript code/figure3a.R
	
out/figure3b.png: derived_data/mh_clean.csv \
code/figure3b.R
	Rscript code/figure3b.R
	
out/figure3c.png: derived_data/plot_data.csv \
code/figure3c.R
	Rscript code/figure3c.R

out/figure4.png: derived_data/mh_clean.csv \
code/figure4.R
	Rscript code/figure4.R
	
# out/final_report.html: final_report.Rmd 
#	R -e "rmarkdown::render('final_report.Rmd', output_dir = 'out')"
 