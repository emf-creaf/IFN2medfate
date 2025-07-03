
# Initialisation of IFN for medfateland

## What the workflow does?

+ Creates `sf` objects for package **medfateland** for each province and forest inventory survey (IFN2, IFN3 and IFN4).
+ Tests the resulting objects using one day simulation

## Data dependencies

| Data source       | Location         |
|-------------------|------------------|
| Harmonized Spanish National Forest Inventory (NFI)  (by **forestables**) |`EMF_datasets/ForestInventories/IFN_forestables/`|
| Exact IFN coordinates |       `EMF_datasets/ForestInventories/IFN/Products/Coordinates/`          |
| PNOA MDT 25 m     |            `EMF_datasets/Topography/Products/Spain/`    |
| SoilGrids 2.0     |  `EMF_datasets/Soils/Sources/Global/SoilGrids/`  | 
| Soil depth data from Shangguan et al. (2017) | `EMF_datasets/Soils/Sources/Global/SoilDepth_Shangguan2017/` |


## EMF R packages dependencies

|  R package  |   Functionality  |
|-------------|------------------|
| **medfate** | Simulation control |
| **medfateland** | Landscape initialisation routines, simulation routines for testing |
| **traits4models** | SpParamsES |

## Outputs

+ `sf` objects ready for **medfateland** simulations for each province and IFN, including or not a correction of rock fragment content.
