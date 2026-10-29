#!/bin/bash

docker build . -t final_project
docker run -p 8787:8787 -v $(pwd):/home/rstudio/work -it final_project
# -e USERID=$(id -u) -e GROUPID=$(id -g)
