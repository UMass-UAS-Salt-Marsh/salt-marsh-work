# Hydrology Modeling for EPA Final Report

Approach

* Data cleanup and elevation adjustment  
* Calculating metrics  
* Regression against elevation and ponding  
* Regression against predicted vegetation classes

## Adjusting elevation based on high tide water surface

We assessed and corrected for errors in deployed water logger elevations by comparing each logger’s predicted water surface elevation (WSE) at the highest, high tides to a consensus WSE across all loggers.  The assumption is that the WSE would be uniform across each site at the highest tides, and therefore that consistent discrepancies are caused by an error in the recorded logger elevation or a miscalibration of the loggers, that can be corrected by adjusting the logger elevations.  

We first used a subset of  XXX? lowest elevation loggers, those that are consistently under water, to identify common high tides.  For each logger high tide was \[identified how\] and if at least 3 of the 5 highest loggers all agreed on the time of the local maximum we considered it a high tide.  For each high tide we used the high tide reading as well as 2 readings before and after for a total of 5 different times observations over a 40 minute period.  We then filtered all of these observations across many high tides to just the subset that reached at least 90% of the elevation of the highest observed high tide.  This eliminated lower high tides where empirically there seemed to be less consistency among the loggers.  

Across this set of high, high tides we then calculated a consensus high tide across all loggers for each date and time.  For each logger we calculated the mean difference from the consensus and the standard deviation in the difference.  Finally, we considered for recalibration only those loggers where the absolute mean difference was at least 1.5 times the standard deviation.  These were loggers that were consistent in their bias across multiple high tides.  

Finally we mapped both the mean difference and the standard deviation and looked for areas where real differences in high tide height might explain the observed pattern. These were areas where multiple nearby loggers predicted a lower water surface elevation and it felt subjectively possible that the area could be lower due to being high in the tideshed or behind a tidal restriction.  These loggers were excluded from the elevation calibration to avoid erasing real differences.     
For the loggers that met the 1.5 absolute mean difference / standard deviation threshold and were not excluded due to plausible real biases we adjusted the elevation by the mean difference to correct for the apparent bias.

During this process we also rejected entirely some loggers either because of field notes that indicated issues e.g. “port clogged with mud” or because analysis of the logger’s data raised issues that suggested the logger wasn’t functioning properly (e.g. substantial negative depths after calibrating the data to the barometric pressure logger).  

## Calculating Metrics

We calculated 6 metrics for all the retained loggers across 5 sites using the XXXX R package.  They are as follows:

\[Insert metric description table here\]

### Comparison with Vegetation Classification

We compared the 4 retained metrics against the 3 vegetation classes predicted by U-Net modeling: XXX, XXX, and XXX.   Before conducting regression analysis we dropped XXXX and XXX metric.   We dropped XXX80th percentileXXXX because many loggers were not submerged at least 80% of the time and thus were  assigned a zero, leveling out real differences among the loggers inundation patterns and making this metric not very informative. We also dropped XXX because it was correlated with XXXX  (R XXX) and we dropped the metric that was based on absolute elevation which we felt was less relevant to vegetation than inundation measured relative to the surface \- what vegetation experiences.

With the remaining four metrics we used linear regression across all five sites to predict each metric value from the vegetation class, while including site as a fixed effect to account for differences among sites.  We used a  XXXX adjustment to account for multiple tests, and for each metric where there was a significant relationship we tested for significant differences among vegetation classes using XXXX.  

For three metrics:  XXX, XXX, and XXX we found significant differences. For two of these all three vegetation classes differed significantly while for one, XXXX, the only significant difference was between the low and high marsh classes.  

\[Table of LM results\]

\[figure\]   
(Four part figure showing sina plots \- without site colors \- for the retained metrics.)

\[supplemental figure\]   
75 percentile showing sites medians and point colors
