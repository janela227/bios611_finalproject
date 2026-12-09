FROM rocker/tidyverse:4.5.1
# ENV PASSWORD=yourpasswordhere
RUN apt update && apt install -y man-db
RUN yes | unminimize
RUN R -e "options(repos = c(CRAN='https://cloud.r-project.org')); \
    install.packages(c( \
      'kableExtra', \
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
      'lme4', \
      'ggsurvfit', \
      'survminer', \
      'readxl', \
      'cutpointr', \
      'Rmisc', \
      'cutpointr', \
      'htmltools'), dependencies=TRUE)"
RUN R -e "install.packages('lmerTest')"
RUN R -e "install.packages('survival')"
RUN R -e "install.packages('reshape2')"
RUN apt update -y && apt install -y pandoc

