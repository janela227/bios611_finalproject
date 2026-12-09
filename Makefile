SHELL := /bin/bash -l

.PHONY: all clean

all: derived_data/mh_clean.csv \
derived_data/optimal_cutpoint.rds \
out/table1.html \
out/figure2.png \
out/figure3a.png \
out/figure3b.png \
out/figure3c.png \
out/figure4.png \
out/linear_regresion.html \
out/FinalReport.html

clean:
	rm -rf derived_data/*
	rm -rf out/*


# include utils.R. to the make file

# This creates a cleaned dataframe 
derived_data/mh_clean.csv derived_data/optimal_cutpoint.rds &: code/utils.R \
source_data/deidentified_mh.csv \
source_data/ucl_mh.csv \
code/clean_data.R
	Rscript code/clean_data.R
 
out/table1.html: code/utils.R \
derived_data/mh_clean.csv \
code/table1.R
	Rscript code/table1.R
	
out/figure2.png: code/utils.R \
derived_data/mh_clean.csv \
code/figure2.R
	Rscript code/figure2.R

out/figure3a.png: code/utils.R \
derived_data/mh_clean.csv \
code/figure3a.R
	Rscript code/figure3a.R
	
out/figure3b.png: code/utils.R \
derived_data/mh_clean.csv \
code/figure3b.R
	Rscript code/figure3b.R
	
out/figure3c.png: code/utils.R \
derived_data/plot_data.csv \
code/figure3c.R
	Rscript code/figure3c.R

out/figure4.png: code/utils.R \
derived_data/mh_clean.csv \
code/figure4.R
	Rscript code/figure4.R
	
out/linear_regresion.html: code/utils.R \
derived_data/mh_clean.csv \
code/table2.R
	Rscript code/table2.R
	
out/FinalReport.html: code/utils.R \
out/table1.html \
out/figure2.png out/figure3a.png \
out/figure3b.png  \
out/figure3c.png \
out/figure4.png \
out/linear_regresion.html \
code/FinalReport.Rmd
	Rscript -e "rmarkdown::render('code/FinalReport.Rmd', output_dir = 'out')"
