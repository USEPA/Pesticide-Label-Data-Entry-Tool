FROM ghcr.io/usepa/r_studio:latest

RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    && rm -rf /var/lib/apt/lists/*

RUN R -e "install.packages(c('shiny', 'readxl', 'DT', 'curl', 'dplyr', 'openssl', 'xml2', 'shinyWidgets', \ 
         'shinyvalidate', 'openxlsx', 'purrr', 'bslib', 'readr', 'tibble', 'stringr', 'shinythemes'))"

WORKDIR /srv/shiny-server/app
COPY . /srv/shiny-server/app


EXPOSE 3838

CMD ["R", "-e", "shiny::runApp('/srv/shiny-server/app', host='0.0.0.0', port=3838)"]