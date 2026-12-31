# topmodelR <img src="man/figures/logo.svg" align="right" height="139" alt="topmodelR logo" />

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

## Introduction:
This R package is an R version of the semi-distributed/distributed rainfall-runoff hydrological model TOPMODEL (both classic and dynamic version) that can simulated discharge over time in response to different drivers. Originally written in FORTRAN, this version translated into R (using C++ to help compute some steps for speed) allows water fluxes to be computed including: infiltration-excess overland flow, saturation overland flow, infiltration, exfiltration, subsurface flow, evapotranspiration, and channel routing across a given catchment. 
TOPMODEL was developed initially by [Beven and Kirby (1979O)](https://www.tandfonline.com/doi/abs/10.1080/02626667909491834) and for a recent summary see [Beven et al (2021)](https://hess.copernicus.org/articles/25/527/2021/).

Several R based TOPMODEL packages exist including [dynatop](https://waternumbers.github.io/dynatop/) and [topmodel in R package](https://github.com/ICHydro/topmodel), however for further developing TOPMODEL for specific work aims creating this package here and intergrating other key geospatial packages such as `terra`. 

This is my first attempt at creating an R package, so might be a bit patchy but any feedback/questions would be great! 


## Installation
Coming soon once more functions are added!!! 




