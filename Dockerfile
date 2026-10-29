FROM rocker/rstudio:4.5.1
ENV PASSWORD=fkWhd
RUN apt update && apt install -y man-db
RUN yes | unminimize
RUN R -e "options(repos = c(CRAN='https://cloud.r-project.org')); \
    install.packages(c( \
      'dplyr', \
      'matlab', \
      'gridExtra', \
      'readr', \
      'ggplot2', \
      'stringr', \
      'lubridate', \
      'plotly', \
      'ggpmisc', \
      'table1', \
      'lcmm', \
      'lme4' \
      'lmerTest', \
      'survival', \
      'ggsurvfit', \
      'survminer', \
      'readxl', \
      'cutpointr' \
      'reshape2' \
      'htmltools'
    ), dependencies=TRUE)"
RUN apt update -y && apt install -y pandoc

