
# Initialisation of IFN for medfateland

## What the workflow does?

+ Creates `sf` objects for package **medfateland** for each province and forest inventory survey (IFN2, IFN3 and IFN4).
+ Tests the resulting objects using one year simulation of `spwb()` and `growth()` with `Granier` and `Sureau`.
+ Tests the resulting forest objects for biomass and volume calculations using allometries.
>>>>>>> b6cd9b20977f974ca3208209f836f8836ca0ded5

## Where it can be run?
+ The workflow was developed for Miquel's **laptop**, but can be run at **EMF server**, as long as sources `emf_dataset_path` and `spain_climate_path` are updated in `_targets.R`.

## Data dependencies

| Data source       | Data location    | Previous pipeline |
|-------------------|------------------|-------------------|
| Harmonized Spanish National Forest Inventory (NFI) |`[emf_dataset_path]/ForestInventories/IFN_forestables/`| *emf_ifn_forestables* |
| Exact IFN coordinates |       `[emf_dataset_path]/ForestInventories/IFN_coordinates/`          | |
| PNOA MDT 25 m     |            `[emf_dataset_path]/Topography/Spain/PNOA_MDT25_PROVINCES_ETRS89/`    | |
| SoilGrids 2.0     |  `[emf_dataset_path]/Soils/Global/SoilGrids/`  | |
| Soil depth data from Shangguan et al. (2017) | `[emf_dataset_path]/Soils/Global/SoilDepth_Shangguan2017/` | |
| Historical climate data for testing | `[spain_climate_path]/Historic/calibrated/` | |


## EMF R packages dependencies

|  R package  |   Functionality provided  |
|-------------|------------------|
| **medfate** | Simulation control parameters |
| **medfateland** | Landscape initialisation routines, simulation routines for testing |
| **traits4models** | Dataset `SpParamsES` |
| **IFNallometry** | Biomass and volume allometries for testing |

## Outputs

+ `sf` objects ready for **medfateland** simulations for each province and IFN, including or not a correction of rock fragment content.

