
FROM rocker/r-ver:4.6.2

WORKDIR /app

RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libfontconfig1-dev \
    libfreetype6-dev \
    libpng-dev \
    && rm -rf /var/lib/apt/lists/*

RUN R -e "install.packages('shiny', repos='https://cloud.r-project.org', dependencies=TRUE)" \
    && R -e "stopifnot(requireNamespace('shiny', quietly=TRUE))"

RUN R -e "install.packages(c('bslib','readr','dplyr','ggplot2','plotly','DT','scales'), repos='https://cloud.r-project.org')"

COPY . /app

EXPOSE 10000

CMD ["R", "-e", "shiny::runApp('/app/dashboard', host='0.0.0.0', port=as.integer(Sys.getenv('PORT', '10000')))"]
