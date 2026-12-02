---
title: "CBM_defaults"
subtitle: "v.1.0.0.9000"
date: "Last updated: 2026-12-02"
output:
  html_document:
    keep_md: yes
editor_options:
  chunk_output_type: console
---

# CBM_defaults

:::{.rmdimportant}
This documentation is a work in progress. Potential discrepancies and omissions may exist for the time being. If you find any regarding this module, contact us [here]("https://github.com/PredictiveEcology/CBM_defaults/issues").
:::

### Authors

- Céline Boisvenue <celine.boisvenue@nrcan-rncan.gc.ca> [aut, cre]
- Camille Giuliano <camsgiu@gmail.com> [ctb]
- Susan Murray <murray.e.susan@gmail.com> [ctb]

## Overview

[CBM_defaults](https://github.com/PredictiveEcology/CBM_defaults.git) reads in default parameters for the managed forest of Canada. In *SpaDES-speak*, it has one event (`init`). On its own, this module provides R-based access to all defaults **CBM** parameters for the managed forests of Canada (run [Usage] section below to run this module independently). As part of [spadesCBM](https://github.com/PredictiveEcology/spadesCBM.git), it provides simulations with default parameter values for the managed forests of Canada, akin to the Archive Index in the CBM-CFS3 documentation. Most parameters are read in from an SQLite database, with some defaults modified from CBM-CFS3 to accommodate a more flexible representation of vegetation dynamics enabled by the `libcbm` Python functions used. Defaults for the managed forests of Canada include disturbance data such as different disturbance types and their IDs, spinup parameters, pool names, fire return intervals for each [ecozone](https://predictiveecology.github.io/spadesCBM/lexicon.html) and more. The outputs of this module are used by [CBM_core](https://github.com/PredictiveEcology/CBM_core.git) in [spadesCBM](https://github.com/PredictiveEcology/spadesCBM.git) simulations.

## Background

This example uses default parameters that were created for use in CBM-CFS3 as described in @kurz2009. Few of these parameters have source references. The ones who do are outline in the [Operational-scale Carbon Budget Model of the Canadian Forest Sector (CBM-CFS3) version 1.2: user’s guide](https://osdp-psdo.canada.ca/dp/en/search/metadata/NRCAN-CFS-1-7570539d-a457-43ef-9215-584ad612f409). [CBM_defaults](https://github.com/PredictiveEcology/CBM_defaults.git) brings the parameters to an R-environment, for easy user-access and modifications.

## Inputs

<table class="table" style="color: black; margin-left: auto; margin-right: auto;">
<caption>List of module input objects and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Name </th>
   <th style="text-align:left;"> Class </th>
   <th style="text-align:left;"> Description </th>
   <th style="text-align:left;"> Source </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> libcbm_resources </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> Path to libcbm resources directory </td>
   <td style="text-align:left;">
<a href="https://raw.githubusercontent.com/cat-cfs/libcbm_py/main/libcbm/resources"> link </a>
</td>
  </tr>
</tbody>
</table>

### Parameters

<table class="table" style="color: black; margin-left: auto; margin-right: auto;">
<caption>List of module parameters and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Name </th>
   <th style="text-align:left;"> Class </th>
   <th style="text-align:left;"> Default </th>
   <th style="text-align:left;"> Range </th>
   <th style="text-align:left;"> Description </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> cbm_defaults_db_version </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> 1.2.9300.391 </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;"> DBM defaults SQLite database version </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .useCache </td>
   <td style="text-align:left;"> logical </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;"> NA </td>
  </tr>
</tbody>
</table>

## Module functioning

- The SQLite database, and a selection of the `cbm_exn` resource files are downloaded and stored into the user's Inputs folder from GitHub using the `reproducible::prepInputs` function, a useful tool in the [SpaDES](https://SpaDES.PredictiveEcology.org) toolkit.
- Parameters necessary for [spadesCBM](https://github.com/PredictiveEcology/spadesCBM.git) simulations are extracted from the downloaded files. Each of these are saved as objects in the [simList](https://predictiveecology.github.io/spadesCBM/lexicon.html) (see list of output objects above).
- The `disturbanceMatrix` and `cTransfers` objects help identify which carbon transfers matches the provided disturbances as it matches the transfer matrix IDs and the proportions transferred to disturbance names.
- Parameters necessary for the `spinup` event in the [CBM_core](https://github.com/PredictiveEcology/CBM_core.git) modules are assembled in the `spinupSQL` object.
- `pooldef` gives the names of each [carbon pool](https://predictiveecology.github.io/spadesCBM/index.html#pools) that exists in CBM.
- [`species.csv`](https://github.com/cat-cfs/libcbm_py/blob/main/libcbm/resources/cbm_exn/species.csv) is read in as the `CBMspecies` object. 
- `cbmAdmin` identifies all ecozones and spatial unit IDs combinations possible for each province and territory.

## Outputs

<table class="table" style="color: black; margin-left: auto; margin-right: auto;">
<caption>List of module output objects and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Name </th>
   <th style="text-align:left;"> Class </th>
   <th style="text-align:left;"> Description </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> cbm_defaults_db </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> Path to CBM defaults SQLite database in the project outputs directory </td>
  </tr>
  <tr>
   <td style="text-align:left;"> cbm_exn_dir </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> Path to CBM-EXN parameters directory in the project outputs directory </td>
  </tr>
  <tr>
   <td style="text-align:left;"> CBMspecies </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Species table with names and associated species id </td>
  </tr>
  <tr>
   <td style="text-align:left;"> disturbanceMatrix </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Disturbance table with disturbance names associated with disturbance_matrix_id, disturbance_type_id </td>
  </tr>
  <tr>
   <td style="text-align:left;"> cTransfers </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Carbon transfer values table with associated disturbance names and IDs </td>
  </tr>
  <tr>
   <td style="text-align:left;"> spinupSQL </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Table containing many necesary spinup parameters used in CBM_core </td>
  </tr>
</tbody>
</table>

## Usage
This module can run independently by running the global script below. Run independently, it provides transparent access to default parameters for all managed forests of Canada for [spadesCBM](https://github.com/PredictiveEcology/spadesCBM.git) simulations. 


``` r
# project path and package install
projectPath <- "~/CBM_defaults"
repos <- c("predictiveecology.r-universe.dev", getOption("repos"))
if ((packageVersion("SpaDES.project") < "0.1.1" || packageVersion("Require") < "1.0.1.9002") |>
    tryCatch(error = function(x) TRUE))
  install.packages(c("SpaDES.project", "Require"), repos = repos)

# setup
out <- SpaDES.project::setupProject(
  paths = list(projectPath = projectPath),
  
  options = options(
    repos = c(repos = repos),
    reproducible.destinationPath = "inputs"
  ),
  modules =  c("PredictiveEcology/CBM_defaults@main"),
  require = c("SpaDES.core"),
)

# run
outDefaults <- SpaDES.core::simInitAndSpades2(out)
```

## Links to other modules

- [CBM_dataPrep](https://github.com/PredictiveEcology/CBM_dataPrep)
- [CBM_dataPrep_SK](https://github.com/PredictiveEcology/CBM_dataPrep_SK.git)
- [CBM_vol2biomass](https://github.com/PredictiveEcology/CBM_vol2biomass)
- [CBM_core](https://github.com/PredictiveEcology/CBM_core)
