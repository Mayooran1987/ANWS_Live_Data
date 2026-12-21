FROM rocker/shiny:4.4.0

RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev libssl-dev libxml2-dev && \
    rm -rf /var/lib/apt/lists/*

RUN R -e "install.packages(c( \
      'shiny','shinydashboard','zentraR','dplyr','lubridate', \
      'plotly','DT','tibble' \
    ), repos='https://cloud.r-project.org')"

COPY . /srv/shiny-server/zentra
WORKDIR /srv/shiny-server/zentra

EXPOSE 3838
CMD ["/usr/bin/shiny-server"]