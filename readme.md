Welcome

This repo explores the effect of the Red Line on Food Access in Baltimore City

Data Sources:
- MDOT MTA GTFS Feeds (https://www.mta.maryland.gov/developer-resources)
  - Light rail
  - Local Bus
  - Commuter Bus
  - Marc train
- OpenStreetMap and Overpass Turbo
  - Grocery Stores in all of Maryland
- Geofabrik OpenStreetMap (https://download.geofabrik.de/north-america/us/maryland/index.html)
- US Census Bureau (https://data.census.gov/profile/Baltimore_city,_Maryland?g=050XX00US24510)  

In order to see output, launch R and run:  
census_fetch.R
census_clean.R
analysis.R
plot.r

QGIS was used for visualization purposes, refrence QGIS Analysis/qgis_analysis.qgz

This QGIS file imports output/baltimore_tracts_r5r_food_access.geojson and creates choropleth map visualizations for:
- BRT Food Access Score Gain (%)
- LRT Food Access Score Gain (%)
- LRT Diff BRT Food Access Score Gain (%)
