# Base Shiny Server image (Force amd64 on M-series Macs)
FROM --platform=linux/amd64 rocker/shiny:latest

# Install required system libraries only
RUN apt-get update && apt-get install -y \
    libcurl4-gnutls-dev \
    libssl-dev \
    libxml2-dev \
    libcairo2-dev \
    libxt-dev && \
    apt-get clean

# Install R packages your app needs
RUN R -e "install.packages(c('shiny', 'shinydashboard', 'dplyr', 'ggplot2', 'plotly', 'DT'), repos='https://cloud.r-project.org/')"

# Copy your Shiny app
COPY app.R /srv/shiny-server/app.R
COPY airline_data.csv /srv/shiny-server/airline_data.csv

# Permissions
RUN chown -R shiny:shiny /srv/shiny-server

# Expose Shiny port
EXPOSE 3838

# Launch Shiny Server
CMD ["/usr/bin/shiny-server"]
