# Storm Pulse Through a Synthetic Watershed

A graduate advanced hydrology GIS project analyzing one precipitation event and its modeled pulse through a synthetic stream network for Salt Creek, California.

## Project question

How does a selected storm pulse propagate through a gage-delineated synthetic watershed when reach travel time is represented using reach length and an effective travel-time coefficient?

## Study area

- Watershed: Salt Creek, California
- Gage: USGS-10254050
- Basin area: 221.998716 km²
- Coordinate reference system: NAD 1983 UTM Zone 11N
- Network: 24,630 synthetic reaches
- Strahler stream-order range: 1–8

## Selected storm

The selected event was event 24:

- Start: 1989-01-04 06:00 UTC
- End: 1989-01-04 12:00 UTC
- Duration: 7 hours
- Total precipitation: 22.6 mm
- Maximum hourly precipitation: 7.45 mm/hour
- Peak observed discharge: 99 ft³/s at 1989-01-04 17:00 UTC
- Discharge completeness through the observed peak: 100%

Events were identified using a wet-hour threshold of at least 0.5 mm/hour, at least 12 dry hours between events, an observed discharge response above the pre-storm baseline, and complete discharge coverage through the observed peak.

## Data sources

Precipitation came from NASA Giovanni using the area-averaged NLDAS FORA0125 H v2.0 hourly product:

- [NASA Giovanni precipitation query](https://giovanni.gsfc.nasa.gov/giovanni/#service=ArAvTs&starttime=1987-01-01T00:00:00Z&endtime=2026-12-01T23:59:59Z&bbox=-115.8987,33.2247,-114.9648,34.0047&data=NLDAS_FORA0125_H_2_0_Rainf)
- [NASA NLDAS-2 forcing data](https://ldas.gsfc.nasa.gov/nldas/nldas-2-forcing-data)

Observed discharge came from the U.S. Geological Survey:

- [USGS station USGS-10254050](https://waterdata.usgs.gov/monitoring-location/USGS-10254050/)
- [USGS Water Data download service](https://api.waterdata.usgs.gov/download/)

All timestamps were interpreted in UTC.

## Methods

The project uses:

1. RStudio and R for precipitation, discharge, event selection, effective precipitation, routing, plots, and animation.
2. ArcGIS Pro for the existing Fill-derived DEM workflow and synthetic stream network.
3. Strahler stream order for network classification.
4. Reach geometry for reach length.
5. A basin-wide runoff coefficient of 0.00796.
6. Effective precipitation calculated as:

   `effective precipitation = runoff coefficient × precipitation`

7. A length-based effective travel-time coefficient of approximately 0.000298 hours per meter.
8. Cumulative travel time calculated through the directed network from headwaters toward the gage.

Effective precipitation is calculated from the runoff coefficient. It is not a second observed precipitation dataset. The routing model represents lagged pulse arrival and does not estimate measured physical velocity or reach-scale discharge.

## Main outputs

- [Complete Quarto HTML report](index.html)
- [Three-panel storm animation](outputs/storm_animation.gif)
- [Selected event data](data/event.csv)
- [Event data with discharge](data/event_with_discharge.csv)
- [Event data with effective precipitation](data/event_with_effective_precipitation.csv)
- [Reach pulse table](outputs/reach_pulse_table.csv)

## Reproduction

The report was rendered locally in RStudio using Quarto.

The analysis source is:

- [`index.qmd`](index.qmd)

The project uses relative paths for report outputs. The original large precipitation record, raw DEM products, and other oversized source files are not included in this public repository. The source datasets are linked above.

The synthetic network was prepared in ArcGIS Pro and exported as a GeoPackage using NAD 1983 UTM Zone 11N.

## Limitations

- NLDAS precipitation is area-averaged and may miss small, localized desert storms.
- The arid region has relatively sparse and uneven precipitation-gage coverage, limiting direct validation.
- The runoff coefficient is event-specific and depends on the selected baseflow and response-window methods.
- The synthetic network is DEM-derived and may differ from surveyed channels.
- The model does not estimate physical velocity, channel depth, reach-scale discharge, flood depth, inundation, or return intervals.
- This first version analyzes one storm and one gage-delineated basin.

## Permanent archive

- Zenodo DOI: [10.5281/zenodo.25583358](https://doi.org/10.5281/zenodo.25583358)
