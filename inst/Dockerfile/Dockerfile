FROM rocker/shiny:latest

# Install system dependencies
RUN apt-get update && apt-get install -y \
    libgdal-dev \
    libgeos-dev \
    libproj-dev \
    gdal-bin \
    libfftw3-dev \
    libmagick++-dev \
    libudunits2-dev \
    git \
    docker.io \
    cmake \
    ffmpeg \
    libavcodec-dev \
    libavdevice-dev \
    libavfilter-dev \
    libavformat-dev \
    libswscale-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    && rm -rf /var/lib/apt/lists/*

# Install necessary R packages
RUN R -e "install.packages(c( \
    'abind', 'av', 'bslib', 'callr', 'colourpicker', 'DBI', 'digest', 'dplyr', 'DT', \
    'duckdb', 'fs', 'ggplot2', 'ggpubr', 'glue', 'htmltools', \
    'jsonlite', 'lubridate', 'magick', 'plotly', 'png', 'purrr', 'readr', \
    'remotes', 'sf', 'shiny', 'shinyalert', 'shinyBS', 'shinybusy', \
    'shinyFiles', 'shinyjs', 'shinydashboard', 'shinyjqui', 'shinythemes', 'shinyWidgets', \
    'sortable', 'stringr', 'tidyr', 'xfun', 'zip' \
))"

# Install Bioconductor and dependencies
RUN R -e "install.packages('BiocManager', repos='http://cran.rstudio.com/')"
RUN R -e "BiocManager::install('EBImage', force=TRUE)"

# Install missing dependencies explicitly
RUN R -e "install.packages(c('devtools', 'pkgbuild', 'pkgload', 'rcmdcheck'), repos='http://cran.rstudio.com/')"

# Install GitHub packages
RUN R -e "remotes::install_github('ornelles/EBImageExtra', dependencies = TRUE, force = TRUE)"
RUN R -e "remotes::install_github('dill/emoGG', dependencies = TRUE, force = TRUE)"
RUN R -e "remotes::install_github('qBioTurin/FORGE4FLAME@f4fv2.1', dependencies = TRUE, force = TRUE)"

# Set working directory
WORKDIR /usr/local/lib/R/site-library/FORGE4FLAME/

# Cleanup
RUN rm -fr FLAMEGPU-FORGE4FLAME

# Expose Shiny Server port
EXPOSE 3838

# Start Shiny app
CMD ["R", "-e", "FORGE4FLAME::FORGE4FLAME.run(FromDocker = TRUE)"]
