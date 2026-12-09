# Codes and processed data for the study on Excess Deaths during Philippine War on Drugs

## R Codes
1. Sample geocoding of the provinces 
2. Sample creation of weekly time series
3. Selection of knots for post period and degrees of freedom for seasonality per province based on lowest qAIC *(cannot be run without weekly time series data)*
4. Classical ITS modeling using quasi-Poisson regression and calculation of excess deaths *(cannot be run without weekly time series data)*
5. Sample portions of Figure 1 & 2
7. Sample portion of Figure 4

## Data 
1. Weekly aggregated ACLED War on Drugs fatalities (acled_weekly_2026-07-20.csv)
2. Geocodes of Philippine provinces (geocode_prov.csv)
3. Weekly deaths per province *(can be requested for review)*
4. qAIC function (qaicbic.R)
5. Sample portion of mortality records (raw_2016_deaths_jun-aug.csv)
6. Significantly elevated mortality weeks (signif_weeks_fira-acled.csv)
7. Sample metadata of mortality records (vsr_2016_death_metadata(dictionary).xlsx)
8. Model outputs for all ages and under 18 year olds (modeloutputs_allage.rda; modeloutputs_under18.rda)
