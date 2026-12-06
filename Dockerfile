# Build:  docker build -t ancestree .
# Run:    docker run -p 3838:3838 -e ANCESTREE_MAILTO=team@example.org ancestree
# Open:   http://localhost:3838
FROM rocker/shiny:4.4.1

RUN install2.r --error --skipinstalled httr2 jsonlite writexl bslib DT readxl

COPY . /tmp/ancestree
RUN R CMD INSTALL /tmp/ancestree && rm -rf /srv/shiny-server/* \
 && cp /tmp/ancestree/deploy/app.R /srv/shiny-server/app.R

EXPOSE 3838
CMD ["/usr/bin/shiny-server"]
