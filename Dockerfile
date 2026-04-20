FROM rocker/tidyverse:4.3

RUN Rscript -e "install.packages(c( \
  'cowplot', \
  'corrplot', \
  'patchwork', \
  'lattice', \
  'cluster', \
  'DescTools', \
  'lmtest', \
  'gvlma', \
  'GGally' \
), repos='https://cloud.r-project.org')"

WORKDIR /project
COPY . .

CMD ["Rscript", "analysis/obesity_analysis.R"]
