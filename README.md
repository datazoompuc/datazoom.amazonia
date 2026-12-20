
<a href="https://github.com/datazoompuc/datazoom.amazonia"><img src="https://raw.githubusercontent.com/datazoompuc/datazoom.amazonia/master/logo.png" align="left" width="100" hspace="10" vspace="6"></a>

<!-- README.md is generated from README.Rmd. Please edit that file -->

# datazoom.amazonia

<!-- badges: start -->

[![CRAN
version](https://www.r-pkg.org/badges/version/datazoom.amazonia?color=orange)](https://cran.r-project.org/package=datazoom.amazonia?style=flat)
[![R build
status](https://github.com/datazoompuc/datazoom.amazonia/workflows/R-CMD-check/badge.svg)](https://github.com/datazoompuc/datazoom.amazonia/actions?style=flat)
[![CRAN
downloads](https://cranlogs.r-pkg.org/badges/grand-total/datazoom.amazonia?color=blue)](https://cran.r-project.org/package=datazoom.amazonia?style=flat)
[![CRAN
downloads](https://cranlogs.r-pkg.org/badges/datazoom.amazonia?color=lightgrey)](https://cran.r-project.org/package=datazoom.amazonia?style=flat)
![Languages](https://img.shields.io/github/languages/count/datazoompuc/datazoom.amazonia?style=flat)
![Commits](https://img.shields.io/github/commit-activity/y/datazoompuc/datazoom.amazonia?style=flat)
![Open
Issues](https://img.shields.io/github/issues-raw/datazoompuc/datazoom.amazonia?style=flat)
![Closed
Issues](https://img.shields.io/github/issues-closed-raw/datazoompuc/datazoom.amazonia?style=flat)
![Files](https://img.shields.io/github/directory-file-count/datazoompuc/datazoom.amazonia?style=flat)
![Followers](https://img.shields.io/github/followers/datazoompuc?style=flat)
<!-- badges: end -->

The datazoom.amazonia package facilitates access to official Brazilian
Amazon data, including agriculture, deforestation, production. The
package provides functions that download and pre-process selected
datasets.

## Installation

You can install the released version of `datazoom.amazonia` from
[CRAN](https://CRAN.R-project.org/package=datazoom.amazonia) with:

``` r
install.packages("datazoom.amazonia")
```

And the development version from GitHub with:

``` r
# install.packages("remotes")
remotes::install_github("datazoompuc/datazoom.amazonia")
```

**[1 - Environmental data](#environmental-data)**

<table>

<tr>

<td>

|  |  |
|----|----|
| **[PRODES](#prodes)** | *Yearly deforestation* |
| **[DETER](#deter)** | *Alerts on forest cover changes* |
| **[DEGRAD](#degrad)** | *Forest degradation* |
| **[Imazon](#imazon)** | *Monthly deforestation and degradation alerts; threat and pressure on protected areas* |

</td>

<td>

|                                   |                                     |
|-----------------------------------|-------------------------------------|
| **[IBAMA](#ibama)**               | *Environmental fines*               |
| **[MapBiomas](#mapbiomas)**       | *Land cover and land use*           |
| **[TerraClimate](#terraclimate)** | *Climate data*                      |
| **[SEEG](#seeg)**                 | *Greenhouse gas emission estimates* |
| **[CENSOAGRO](#censoagro)**       | *Agriculture activities*            |

</td>

</tr>

</table>

**[2 - Social data](#social-data)**

<table>

<tr>

<td>

|  |  |
|----|----|
| **[IPS](#ips)** | *Amazon Social Progress Index* |
| **[IEMA](#iema)** | *Access to electricity in the Amazon region* |
| **[Population](#population)** | *Population* |

</td>

</tr>

</table>

**[3 - Economic data](#economic-data)**

<table>

<tr>

<td>

|                             |                                 |
|-----------------------------|---------------------------------|
| **[COMEX](#comex)**         | *Brazilian foreign trade*       |
| **[BACI](#baci)**           | *Global foreign trade*          |
| **[PIB-Munic](#pib-munic)** | *Municipal GDP*                 |
| **[CEMPRE](#cempre)**       | *Central register of companies* |
| **[PAM](#pam)**             | *Agricultural production*       |

</td>

<td>

|                         |                           |
|-------------------------|---------------------------|
| **[PEVS](#pevs)**       | *Forestry and extraction* |
| **[PPM](#ppm)**         | *Livestock farming*       |
| **[SIGMINE](#sigmine)** | *Mining*                  |
| **[ANEEL](#aneel)**     | *Energy development*      |
| **[EPE](#epe)**         | *Energy consumption*      |

</td>

</tr>

</table>

**[4 - Other tools](#other-tools)**

<table>

<tr>

<td>

|  |  |
|----|----|
| **[Legal Amazon Municipalities](#legal-amazon-municipalities)** | *Dataset with Brazilian cities and whether they belong to the Legal Amazon* |
| **[The ‘googledrive’ package](#googledrive)** | *Troubleshooting and information for downloads from Google Drive* |
| **[Spatial Overlay Methodology](https://github.com/datazoompuc/datazoom.amazonia/wiki/Spatial-Overlay)** | *How the package relates vector and raster spatial sources to Brazilian municipalities* |

</table>

> **A note on coverage:** the years, versions and collections listed for
> each dataset follow what the data provider currently publishes, so
> they can change as new releases come out. If a `time_period` or `year`
> you request is not accepted, check the provider’s website for the
> latest coverage, or the package’s dataset table at
> [`datasets_link.csv`](https://github.com/datazoompuc/datazoom.amazonia/blob/master/inst/extdata/manifest/v1/datasets_link.csv).

> **A note on caching:** within a single R session, the package keeps
> the files it downloads, so asking for another dataset that comes from
> the same source file (for example, several SEEG sectors, or calling
> `sigmine_active` twice) does not download it again. For some sources
> (large Excel files and the SIGMINE zip), the parsed result of the last
> read is also kept. This cache lives only in the current session, in
> R’s temporary folder, and disappears when you restart R. To turn it
> off, run `options(datazoom.amazonia.cache = FALSE)` before calling the
> function.

# Environmental Data

## PRODES

## Overview

[PRODES](https://www.gov.br/inpe/pt-br) (Projeto de Monitoramento da
Floresta Amazônica Brasileira - Project for Monitoring the Brazilian
Amazon Forest) is Brazil’s primary satellite-based deforestation
monitoring system operated by [INPE](https://www.inpe.br/) (National
Institute for Space Research).

This dataset provides:

- **Amazon deforestation monitoring**: Official deforestation data using
  satellite imagery
- **Multiple landscape classes**: Deforestation, residual deforestation,
  native vegetation, hydrography, non-forest areas, clouds
- **Raster data**: High-resolution spatial data covering entire Legal
  Amazon
- **Municipality aggregates**: Affected areas per municipality for
  non-spatial analysis
- **Cumulative and incremental data**: Total deforestation since 1988
  and year-by-year changes
- **Long time series**: Available from 2007 onwards (cumulative) and
  incrementally by year, currently through 2025
- **Official baseline**: Used by Brazilian government for forest policy
  and enforcement

PRODES is the authoritative source for Amazon deforestation statistics,
used for environmental monitoring, policy evaluation, and international
reporting on Brazilian forest protection.

### Data Source and Methodology

PRODES monitoring: - Uses satellite imagery from multiple sources
(Landsat, CBERS, others) - Automated and manual analysis to detect
clear-cut deforestation - Annual assessment of forest loss - Recently
(2020+) raster data published through
[TerraBrasilis](https://terrabrasilis.dpi.inpe.br/) - Data available as
both raster files and aggregated by municipality

For more information, visit [INPE PRODES
Project](https://www.gov.br/inpe/pt-br) and
[TerraBrasilis](https://terrabrasilis.dpi.inpe.br/).

------------------------------------------------------------------------

## Available Datasets

### **1. deforestation**

Clear-cut deforestation areas (complete forest loss).

- **Coverage**: Entire Legal Amazon region
- **Time period**: 2007-2025
  - 2007: Cumulative deforestation from 1988 to 2007
  - 2008-2025: Annual incremental deforestation (year-specific)
- **Data types**:
  - Raw: Raster/grid data (SpatRaster format)
  - Treated: Municipality-level area aggregates
- **Variables**: Deforested area (hectares) by municipality
- **Use cases**:
  - Track annual deforestation trends
  - Identify deforestation hotspots
  - Cumulative forest loss assessment
  - Municipality-level deforestation analysis

### **2. residual_deforestation**

Deforestation that was not captured in previous surveys (detected
through improved methodology).

- **Coverage**: Legal Amazon
- **Time period**: 2010-2025
- **Data types**: Raster or municipality aggregates
- **Variables**: Additional detected deforestation (hectares)
- **Use cases**:
  - More comprehensive deforestation assessment
  - Correct for historical detection gaps
  - Full accounting of forest loss

### **3. native_vegetation**

Remaining native forest and natural vegetation areas.

- **Coverage**: All vegetation in Legal Amazon
- **Time period**: 2025 (snapshot of current state)
- **Data types**: Raster only
- **Variables**: Forest and vegetation extent
- **Use cases**:
  - Assess remaining forest cover
  - Identify conservation priority areas
  - Vegetation extent mapping

### **4. hydrography**

Water bodies and hydrographic features.

- **Coverage**: All water features in Amazon
- **Time period**: 2025
- **Data types**: Raster only
- **Variables**: Water body extent
- **Use cases**:
  - Environmental impact assessment
  - Hydrology and water resource mapping

### **5. non_forest**

Non-forest areas including savanna, grasslands, and other vegetation
types.

- **Coverage**: Legal Amazon region
- **Time period**: 2025
- **Data types**: Raster only
- **Variables**: Non-forest vegetation extent
- **Use cases**:
  - Distinguish non-forest from forest areas
  - Natural vegetation assessment
  - Land-use classification

### **6. clouds**

Cloud cover in satellite imagery (data quality indicator).

- **Coverage**: Legal Amazon
- **Time period**: 2025
- **Data types**: Raster only
- **Variables**: Cloud-covered areas where analysis is uncertain
- **Use cases**:
  - Assess data quality and coverage
  - Identify areas needing re-analysis
  - Quantify monitoring gaps

------------------------------------------------------------------------

## Important Data Characteristics

### Raw vs. Treated Data

- **Raw data** (`raw_data = TRUE`): Returns SpatRaster objects (raster
  grids) from TerraBrasilis
- **Treated data** (`raw_data = FALSE`): Aggregated to municipality
  level showing total affected area
- **Raster resolution**: Typically ~30-meter pixels
- **Large size**: Raster data is high-resolution and may be large

### Cumulative vs. Incremental Data

| Year      | Type        | Definition                                   |
|-----------|-------------|----------------------------------------------|
| 2007      | Cumulative  | All deforestation from 1988-2007             |
| 2008-2025 | Incremental | Deforestation detected in that specific year |

When analyzing time trends, be aware that 2007 includes 19 years of
accumulated loss.

### Data Organization

- **Raster format**: High-resolution grid with classified pixels
  (deforestation, forest, etc.)
- **Municipality level**: Treated data aggregates raster to municipality
  boundaries
- **Non-spatial**: Municipality aggregates don’t retain spatial location
  (summarized only)

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Selects which landscape classification to download.

``` r
dataset = "deforestation"             # Clear-cut deforestation (main product)
dataset = "residual_deforestation"    # Previously undetected deforestation
dataset = "native_vegetation"         # Remaining forests and vegetation (2025 only)
dataset = "hydrography"               # Water bodies (2025 only)
dataset = "non_forest"                # Savanna and other non-forest (2025 only)
dataset = "clouds"                    # Cloud cover (2025 only)
```

### 2. **raw_data**

Controls data format: raster or municipality aggregates.

- `TRUE`: Returns raw raster data (SpatRaster objects)
- `FALSE`: Returns municipality-level aggregated area data

``` r
raw_data = FALSE  # logical
```

**Important**: Raster data is large; ensure sufficient storage and
memory.

### 3. **time_period**

Specifies which year(s) to download.

**Available by dataset:**

| Dataset                  | Available Years                            |
|--------------------------|--------------------------------------------|
| `deforestation`          | 2007 (cumulative), 2008-2025 (incremental) |
| `residual_deforestation` | 2010-2025                                  |
| `native_vegetation`      | 2025 only                                  |
| `hydrography`            | 2025 only                                  |
| `non_forest`             | 2025 only                                  |
| `clouds`                 | 2025 only                                  |

``` r
time_period = 2020              # single year
time_period = c(2015, 2020)     # multiple years
time_period = 2015:2020         # range of years (for deforestation only)
```

### 4. **language**

Output language.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Examples

### Example 1: Deforestation data for a single year

``` r
# download treated deforestation data for 2025
deforestation <- load_prodes(
  dataset = "deforestation",
  raw_data = FALSE,
  time_period = 2025,
  language = "eng"
)
```

### Example 2: Deforestation data over multiple years

``` r
# download treated deforestation data for 2008 to 2025
deforestation_series <- load_prodes(
  dataset = "deforestation",
  raw_data = FALSE,
  time_period = 2008:2025,
  language = "eng"
)
```

### Example 3: Cumulative forest loss since 1988

``` r
# download 2007 (cumulative 1988-2007) plus all years up to 2025
all_deforestation <- load_prodes(
  dataset = "deforestation",
  raw_data = FALSE,
  time_period = c(2007, 2008:2025),
  language = "eng"
)
```

### Example 4: Residual deforestation

``` r
# download treated residual deforestation data for 2020
residual <- load_prodes(
  dataset = "residual_deforestation",
  raw_data = FALSE,
  time_period = 2020,
  language = "eng"
)
```

## Data Notes

### Raw Raster Data Characteristics

- **Format**: SpatRaster (from terra package)
- **Resolution**: ~30 meter pixels
- **Coverage**: Complete Legal Amazon region
- **Size**: Very large files; may require significant storage/memory
- **Classification**: Pixel values indicate land cover class
  (deforestation, forest, etc.)
- **CRS**: UTM zones or standard projection; verify after loading

### Municipality Aggregates

- **Simplified for analysis**: Loses spatial detail but much smaller
  files
- **Aggregation**: Total deforested area per municipality per year
  (August of previous year to July of indicated year; mapped increments
  differ from INPE’s cloud-adjusted official rate)
- **Ideal for**: Time series, trend analysis, comparative studies
- **Methodology**: Uses `raster_municipal_extract()`
  (`terra::extract(..., weights = TRUE)`) over Legal Amazon
  municipalities; see the [Spatial Overlay
  wiki](https://github.com/datazoompuc/datazoom.amazonia/wiki/Spatial-Overlay)
  for details.

### Data Quality and Accuracy

1.  **Detection accuracy**: ~95% for clear-cut deforestation
2.  **Minimum mapping unit**: Small forest clearances may not be
    detected
3.  **Cloud contamination**: Clouds may prevent detection in some areas
    (see clouds dataset)
4.  **Seasonal effects**: Deforestation easier to detect in dry season

### Limitations

1.  **Clear-cut only**: Degradation and partial logging not captured
    (see DEGRAD for that)
2.  **Legal Amazon only**: Data limited to Legal Amazon definition;
    doesn’t cover all forest regions
3.  **Raster data very large**: May require specialized tools and
    significant computing resources
4.  **Historical changes**: INPE occasionally revises historical
    estimates as methodology improves
5.  **Recent data provisional**: the most recent year’s data may be
    subject to revision as final processing completes

------------------------------------------------------------------------

## DETER

## Overview

[DETER](http://www.obt.inpe.br/OBT/assuntos/programas/amazonia/deter/deter)
(Real-Time Detection System) is a satellite-based monitoring system
operated by [INPE](https://www.inpe.br/) (National Institute of Space
Research) that detects and reports changes in forest cover with near
real-time frequency. This system provides:

- **Forest cover change detection**: Identifies deforestation and forest
  degradation events
- **Near real-time monitoring**: Updates frequently (typically daily or
  weekly)
- **Spatial precision**: Geolocated detection of disturbances with
  geographic coordinates
- **Biome coverage**: Monitors the Legal Amazon, the Cerrado and
  Pantanal biomes, and non-forest areas of the Legal Amazon
- **Event-based data**: Each detection is a separate record with
  location and date
- **Historical records**: Accumulated database of past detection events

DETER is the primary early-warning system for deforestation in the
Amazon, used by Brazilian environmental agencies for enforcement,
research institutions for analysis, and internationally for monitoring
compliance with forest conservation goals.

### Data Source and Methodology

DETER monitoring: - Uses imagery from wide-field optical satellites (the
satellites listed in the raw data are CBERS-4, CBERS-4A and Amazonia-1
and, for the Amazon product only, Resourcesat-2) - Automated and manual
analysis to detect recent disturbances - Generates “alerts” - polyons
representing areas of detected change - Updates available regularly
(frequency varies by satellite availability) - Operated by INPE’s Remote
Sensing Division

For technical details, visit [INPE DETER
System](http://www.obt.inpe.br/OBT/assuntos/programas/amazonia/deter/deter).

------------------------------------------------------------------------

## Available Datasets

### **1. deter_amz (DETER Amazon)**

DETER monitoring data for the Legal Amazon biome.

- **Geographic coverage**: Legal Amazon region (approximately 5 million
  km²)
- **Biome**: Tropical forest
- **Time period**: Alerts from August 2016 onward, with continuing
  updates
- **Spatial unit**: Polyons/spatial geometries with municipality
  identification
- **Variables**: Detection date, deforestation/degradation type, area,
  municipality, state
- **Alert types** (`alert_type`): `DESMATAMENTO_CR`, `DESMATAMENTO_VEG`,
  `DEGRADACAO`, `CICATRIZ_DE_QUEIMADA`, `CORTE_SELETIVO`,
  `CS_DESORDENADO`, `CS_GEOMETRICO` and `MINERACAO`
- **Update frequency**: Regular updates (typically daily or weekly)
- **Use cases**:
  - Monitor recent deforestation hotspots
  - Analyze deforestation trends in specific regions
  - Track enforcement impact on forest cover
  - Early-warning system for forest loss
  - Academic research on deforestation drivers

### **2. deter_cerrado (DETER Cerrado)**

DETER monitoring data for the Cerrado biome.

- **Geographic coverage**: Cerrado region (Brazilian tropical savanna)
- **Biome**: Tropical savanna/grassland
- **Time period**: Alerts from May 2018 onward, with continuing updates
- **Spatial unit**: Polygons/spatial geometries with municipality
  identification
- **Variables**: Detection date, vegetation loss type, area,
  municipality, state
- **Alert types** (`alert_type`): only `DESMATAMENTO_CR` (clear-cut
  deforestation)
- **Update frequency**: Regular updates
- **Use cases**:
  - Monitor Cerrado vegetation loss (increasingly threatened biome)
  - Analyze agricultural expansion in Cerrado region
  - Compare forest and savanna degradation patterns
  - Track conservation effectiveness

### **3. deter_pantanal (DETER Pantanal)**

DETER monitoring data for the Pantanal biome.

- **Geographic coverage**: Pantanal region (the world’s largest tropical
  wetland), in the states of Mato Grosso do Sul and Mato Grosso
- **Biome**: Tropical wetland
- **Time period**: Alerts from August 2023 onward, with continuing
  updates
- **Spatial unit**: Polygons/spatial geometries with municipality
  identification
- **Variables**: Detection date, alert type, area, municipality, state
- **Alert types** (`alert_type`): lowercase Portuguese labels –
  `cicatriz de queimada` (burn scar), `mineracao` (mining),
  `supressao com solo exposto` (suppression with exposed soil) and
  `supressao com vegetacao` (suppression with vegetation)
- **Update frequency**: Regular updates
- **Use cases**:
  - Monitor fire scars and vegetation removal in the Pantanal
  - Track pressure on the wetland alongside the Cerrado and Amazon
    products

### **4. deter_non_forest (DETER Non-Forest, Legal Amazon)**

DETER monitoring data for the non-forest areas of the Legal Amazon,
published by INPE as a product separate from `deter_amz`.

- **Geographic coverage**: Non-forest areas within the Legal Amazon
  states (AC, AM, AP, MA, MT, PA, RO, RR, TO)
- **Biome**: Non-forest areas of the Legal Amazon
- **Time period**: Alerts from August 2023 onward, with continuing
  updates
- **Spatial unit**: Polygons/spatial geometries with municipality
  identification
- **Variables**: Detection date, alert type, area, municipality, state
- **Alert types** (`alert_type`): the same lowercase Portuguese labels
  as `deter_pantanal`
- **Update frequency**: Regular updates
- **Use cases**:
  - Monitor vegetation loss in the Legal Amazon’s non-forest areas
  - Complement the Amazon forest alerts (`deter_amz`) with this separate
    product

**Note on class vocabularies**: the raw source data uses different class
labels across these products – upper-snake-case codes for `deter_amz`
and `deter_cerrado`, lowercase Portuguese labels for `deter_pantanal`
and `deter_non_forest`. `load_deter()` does not normalize them:
`alert_type` keeps whichever vocabulary the source used, so recode it
yourself before stacking datasets from different products.

------------------------------------------------------------------------

## Important Data Characteristics

### Municipality of each alert

Every treated dataset has **one row per alert and municipality**. All
four products are cut at the boundaries of the package’s municipal mesh,
so they share one geography. The area columns are in square metres,
measured on the geometry in IBGE’s equal-area Albers projection:

- `intersection_area_m2`: the area of the alert inside that
  municipality. `area` is the same value as a `units` object.
- `source_area_m2`: the area of the source polygon. It repeats in every
  municipality the polygon reaches, so it is **not additive across
  municipalities**.
- `is_sliver`: `TRUE` for a piece under 1,000 m² or under 0.1% of the
  source polygon. Such a piece usually comes from a polygon edge that
  runs along a municipal boundary without matching it exactly. Keep it
  when adding up area; leave it out when counting alerts per
  municipality.

`alert_id` is the source’s own identifier, so it survives a new
download: the UUID for `deter_pantanal` and `deter_non_forest`, and the
FID for `deter_amz` and `deter_cerrado`, which have no UUID. The FID
looks like `10000_hist` or `9_curr`; it may change when INPE moves an
alert from its current to its historical database. An alert that crosses
a municipal boundary becomes one row per municipality: count alerts with
`alert_id`, not rows. An alert that reaches no municipality is kept
once, with municipality fields and `intersection_area_m2` missing.

The products differ in what they publish:

| Dataset | Source polygon | Municipality declared by the source |
|----|----|----|
| `deter_amz`, `deter_cerrado` | A part of an alert: INPE publishes each alert already cut by its own municipal boundaries, and nothing links the parts of one alert | Yes, kept as `code_muni_source`; `muni_divergent` is `TRUE` where it differs from the mesh |
| `deter_pantanal`, `deter_non_forest` | The whole alert (`source_area_m2` equals the source’s `AREA_KM`) | No: `code_muni_source` and `muni_divergent` are missing |

INPE’s municipal boundaries are not exactly the package’s, which is why
the declared municipality is kept apart and never replaces the one found
with the mesh.

The package’s municipal mesh is IBGE’s 2020 mesh (from `geobr`),
simplified so that neighbouring municipalities keep sharing one boundary
line and do not overlap.

**Important note on CRS metadata**: `load_deter()` projects alerts to
IBGE’s equal-area Albers projection before cutting at municipality
boundaries and measuring areas. For full details on the spatial overlay
methodology, municipal mesh, projection, sliver flags, and area columns,
see the [Spatial Overlay
wiki](https://github.com/datazoompuc/datazoom.amazonia/wiki/Spatial-Overlay).

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Selects which biome’s DETER data to download.

``` r
dataset = "deter_amz"         # Legal Amazon monitoring
dataset = "deter_cerrado"     # Cerrado biome monitoring
dataset = "deter_pantanal"    # Pantanal biome monitoring
dataset = "deter_non_forest"  # Non-forest areas of the Legal Amazon
```

### 2. **raw_data**

Controls whether to download the original data or the processed/enhanced
version.

- `TRUE`: Returns the INPE data as published
- `FALSE`: Returns treated data: one row per alert and municipality,
  standardized area columns and variable names

``` r
raw_data = FALSE  # logical
```

### 3. **language**

Output language for variable names and documentation.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Examples

``` r
# download treated DETER Amazon data
deter_amz <- load_deter(
  dataset = "deter_amz",
  raw_data = FALSE,
  language = "eng"
)

# download treated DETER Cerrado data
deter_cerrado <- load_deter(
  dataset = "deter_cerrado",
  raw_data = FALSE,
  language = "eng"
)

# download treated DETER Pantanal data
deter_pantanal <- load_deter(
  dataset = "deter_pantanal",
  raw_data = FALSE,
  language = "eng"
)

# download treated DETER non-forest (Legal Amazon) data
deter_non_forest <- load_deter(
  dataset = "deter_non_forest",
  raw_data = FALSE,
  language = "eng"
)
```

## Data Notes

### Data Structure

Each alert/row typically contains: - **Spatial geometry**: Polygon
coordinates (SF object) - **Detection date**: When the alert was
issued - **Alert type**: Deforestation, forest degradation, or other
disturbance (the label vocabulary differs between products, see above) -
**Area**: `intersection_area_m2` and `source_area_m2`, in square metres
(see “Municipality of each alert”); `area` repeats
`intersection_area_m2` as a `units` object, `[m^2]` - **Municipality**:
Geographic unit identification - **State**: Brazilian state -
**Metadata**: Satellite source, confidence level (varies by product)

### Important Considerations

1.  **Alert types vary**: “Deforestation” is permanent forest loss;
    “degradation” is forest damage but not clear-cut
2.  **Near real-time data**: Alerts are issued frequently; data is
    continuously updated
3.  **Minimum detection size**: Varies by sensor; typically 25 hectares
    for Amazon, larger for Cerrado
4.  **CRS metadata**: Treated output geometry remains in IBGE’s
    equal-area Albers projection; see the [Spatial Overlay
    wiki](https://github.com/datazoompuc/datazoom.amazonia/wiki/Spatial-Overlay)
    for parameters and methodology.
5.  **Alerts crossing municipality boundaries**: one row per
    municipality reached; `source_area_m2` is never divided between them
6.  **False positives possible**: Satellite detection can occasionally
    misclassify cloud shadows or other features as forest loss

------------------------------------------------------------------------

## DEGRAD

## Overview

The [DEGRAD
project](http://www.obt.inpe.br/OBT/assuntos/programas/amazonia/degrad)
is a research initiative that uses satellite imagery to monitor forest
degradation in the Amazon. Unlike DETER’s near real-time alerts, DEGRAD
provides a more detailed annual analysis of forest degradation patterns.

This dataset captures:

- **Forest degradation monitoring**: Tracks areas where forests are
  being damaged without complete clearing
- **Annual editions**: Data released as yearly reports with accumulated
  observations
- **Spatial polygons**: Detailed geographic boundaries of degradation
  events
- **Municipality linkage**: Enhanced version links degradation areas to
  affected municipalities
- **Historical coverage**: Multiple years of degradation monitoring from
  2007 onwards

DEGRAD data is valuable for understanding forest degradation as a
distinct phenomenon from clear-cut deforestation, important for carbon
accounting, biodiversity protection, and understanding transition stages
toward complete forest loss.

### Data Source and Methodology

DEGRAD monitoring: - Conducted by INPE’s forest monitoring programs -
Uses satellite imagery interpretation to identify forest degradation
signs - Focuses on selective logging, small-scale agriculture, forest
fires, and other degrading activities - Released as annual editions with
comprehensive analysis - Limited documentation available (original INPE
documentation is sparse)

For information, visit [INPE Forest
Monitoring](http://www.obt.inpe.br/OBT/assuntos/programas/amazonia/degrad).

------------------------------------------------------------------------

## Important Data Characteristics

### Data Organization

**Important**: DEGRAD data is organized differently than real-time
systems. Key points:

1.  **Yearly editions**: Data is organized by publication year (e.g.,
    “DEGRAD 2016”), not event year
2.  **Mixed event years**: A DEGRAD edition may contain degradation
    events from different years
    - Example: DEGRAD 2016 edition may include events detected in 2015
      or even earlier
3.  **Documentation limited**: Original INPE documentation is minimal;
    users should be aware of potential inconsistencies

### Spatial Integration

This package enhances the raw DEGRAD data by: - Intersecting DEGRAD
spatial polygons with the package’s Legal Amazon municipal boundaries -
Providing one row for each source polygon and municipality pair with
positive-area overlap - Returning both the complete polygon area and the
area of its piece inside each municipality - Keeping unmatched source
polygons with missing municipality codes

The package’s municipal mesh is IBGE’s 2020 mesh (from `geobr`),
simplified so that neighbouring municipalities keep sharing one boundary
line and do not overlap.

**Area fields**: `source_area_m2` is measured on the complete source
polygon before the municipal cut. It is repeated for every municipality
reached, so values across municipal rows are **not additive**.
`intersection_area_m2` measures the part inside that municipality. The
existing `area` field remains an alias for `intersection_area_m2`.

The source shapefiles do not provide a stable polygon identifier.
`source_feature_id` is generated from the edition year and row position
and is dependable only for the same source-file version and row order. A
polygon and a municipality make exactly one row: when the cut leaves
several separate parts inside a municipality, they stay together as one
multi-part geometry.

**Note on CRS**: `load_degrad()` harmonizes each edition to SIRGAS 2000
and projects to IBGE’s equal-area Albers projection before intersecting
with municipalities and measuring areas in square metres. For full
details on the spatial overlay methodology, municipal mesh, and sliver
flags, see the [Spatial Overlay
wiki](https://github.com/datazoompuc/datazoom.amazonia/wiki/Spatial-Overlay).

------------------------------------------------------------------------

## Available Dataset

### **degrad (Forest Degradation)**

Detailed monitoring of forest degradation across the Legal Amazon.

- **Coverage**: Legal Amazon region with focus on degradation detection
- **Time period**: 2007 onwards (but events within editions may vary)
- **Spatial unit**: Polygons/spatial geometries with municipality
  identification
- **Variables**: Edition year, degradation class, source feature
  identifier, complete source area, municipal intersection area,
  municipality and state codes
- **Data format**: Simple Features (SF) spatial objects with geographic
  boundaries
- **Use cases**:
  - Distinguish degradation from complete deforestation
  - Analyze forest degradation hotspots
  - Understand selective logging extent
  - Carbon stock assessment
  - Forest fire impacts
  - Long-term degradation trends

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Only one dataset is available:

``` r
dataset = "degrad"  # Forest degradation monitoring
```

### 2. **raw_data**

Controls whether to download the original data or the processed/enhanced
version.

- `TRUE`: Returns raw INPE data with minimal processing
- `FALSE`: Returns treated data with English variable names,
  municipality identification from spatial intersection, and
  standardized formatting

``` r
raw_data = FALSE  # logical
```

**Recommendation**: Use `raw_data = FALSE` for most applications to get
municipality-level information. \### 3. **time_period**

Specifies which year(s) of degradation events to download.

- **Available range**: Generally 2007-2016 (check current availability)
- **Format**: Single year, vector of years, or range

**Important**: When you request a year, you get events from that year
regardless of which DEGRAD edition they appear in.

``` r
time_period = 2015              # single year
time_period = c(2010, 2015)     # multiple specific years
time_period = 2010:2015         # range of years
```

### 4. **language**

Output language for variable names and documentation.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Data Structure

The returned data is a Simple Features (SF) spatial object with:

- **Spatial column**: Geometric polygons representing degradation areas
- **year**: Year when degradation was detected/event occurred
- **degradation_type**: Type of degradation (logging, fire, agriculture,
  etc.)
- **source_area_m2**: Area of the complete source polygon, repeated
  across municipalities and not additive
- **intersection_area_m2**: Geometric area of the polygon piece inside
  the municipality; `area` retains this meaning
- **source_feature_id**: Generated grouping key for one source row
  within a specific edition file; not a permanent identifier
- **municipality**: Name of affected municipality
- **state**: Brazilian state
- **edition**: Which DEGRAD edition this event appears in
- **Additional attributes**: Quality metrics, confidence levels (vary by
  edition)

------------------------------------------------------------------------

## Examples

``` r
# download treated forest degradation data from 2010 to 2012
data <- load_degrad(
  dataset = "degrad",
  raw_data = FALSE,
  time_period = 2010:2012,
  language = "eng"
)
```

## Data Notes

### Data Organization Complexity

The annual edition structure (e.g., “DEGRAD 2016”) mixed with variable
event years within those editions means: - When you request year 2015,
you get all detected 2015 events regardless of edition - Some 2015
events may appear in both DEGRAD 2015 and DEGRAD 2016 editions -
Duplication is handled in the data loading process

### Degradation Types

Common degradation types include: - **Selective logging**: Commercial
timber extraction - **Forest fires**: Fire damage to forest areas -
**Agricultural clearing**: Small-scale farming expansion - **Mining**:
Degradation from mining activities - **Other**: Mixed or unclassified
degradation causes

(Exact categories vary by edition; verify with your loaded data)

### Spatial Considerations

1.  **Polygons not points**: Each event is a geometric polygon, not a
    single location point
2.  **Municipality intersection**: Treated data identifies all
    municipalities polygon overlaps
3.  **CRS handling**: `load_degrad()` handles datum harmonization and
    Albers reprojection internally; see the [Spatial Overlay
    wiki](https://github.com/datazoompuc/datazoom.amazonia/wiki/Spatial-Overlay)
    for details.
4.  **Geometry validity**: Some polygons may have validity issues; use
    `st_is_valid()` to check

### Data Limitations

1.  **Limited documentation**: INPE’s original documentation for DEGRAD
    is sparse
2.  **Mixed time periods**: Events from different years appear in same
    edition
3.  **Possible inconsistencies**: Classification and methodology may
    vary across editions
4.  **Detection limits**: Minimum detectable degradation size varies by
    methodology/edition
5.  **Not real-time**: This is annual analysis, not near-real-time
    detection like DETER

------------------------------------------------------------------------

## Imazon

## Overview

[Imazon](https://imazon.org.br/) (Instituto do Homem e Meio Ambiente da
Amazônia - Institute of Man and Environment of the Amazon) is an
independent Brazilian research organization that runs its own
deforestation monitoring. Two of its products are available here:

- **SAD** (*Sistema de Alerta de Desmatamento*, Deforestation Alert
  System) maps, month by month, the forest that was cleared or degraded
  in the Legal Amazon
- **Ameaça e Pressão** (*Threat and Pressure*) ranks, every quarter, the
  Indigenous Lands and conservation units with the most deforestation
  around them (threat) or inside them (pressure)

This function provides:

- **Monthly SAD alerts by municipality**: the area, in square
  kilometers, that SAD detected in each municipality and month
- **Two kinds of SAD alert**: deforestation (clear-cutting) and forest
  degradation (fire and selective logging)
- **SAD coverage**: municipalities of the Legal Amazon, from 2008 on
- **IBGE municipality code**: added by the package to the SAD alerts,
  since Imazon publishes municipalities by name and state only
- **Quarterly threat and pressure rankings of protected areas**: from
  2020 on, by protected area and **not** by municipality (see [Threat
  and pressure by municipality](#threat-and-pressure-by-municipality))

### Data Source

The data come from the files behind Imazon’s own dashboards:
[dashboards.imazongeo.org.br/sad](https://dashboards.imazongeo.org.br/sad/)
for SAD and
[dashboards.imazongeo.org.br/ap](https://dashboards.imazongeo.org.br/ap/)
for Ameaça e Pressão. They are the dashboards’ data feeds, not a
documented API: Imazon can change them without notice, and the package
checks them every week.

For more information, visit [Imazon Official
Website](https://imazon.org.br/).

------------------------------------------------------------------------

## Available Datasets

### **sad_deforestation (Deforestation alerts)**

- **Geographic unit**: Brazilian municipalities
- **Period**: 2008 to the current year (the current year is partial)
- **Variable**: area of forest cleared, in km²

### **sad_degradation (Forest degradation alerts)**

- **Geographic unit**: Brazilian municipalities
- **Period**: 2008 to 2024, and 2026 (Imazon publishes no degradation
  alerts for 2025)
- **Variable**: area of forest degraded by fire or selective logging, in
  km²

### **threat_pressure (Threat and pressure on protected areas)**

- **Geographic unit**: protected areas (Indigenous Lands, federal and
  state conservation units), **not municipalities**
- **Period**: 2020 to the current year. The periods are Imazon’s and are
  not always calendar quarters: 2020 is a single period (August 2019 to
  July 2020), 2021 has three (February-April, August-October and
  November-December), and from 2022 on there are four quarters a year
  (the current year has those published so far)
- **Variable**: the number of 10 km × 10 km cells with deforestation
  (`cells`: a count of cells, **not** an area in km²), for the ten areas
  with the most cells in each ranking

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

There is no default; choose one:

``` r
dataset = "sad_deforestation"  # deforestation alerts
dataset = "sad_degradation"    # forest degradation alerts
dataset = "threat_pressure"    # quarterly threat and pressure rankings of protected areas
```

### 2. **raw_data**

Controls whether to download the original data or the processed/cleaned
version.

- `TRUE`: Returns the rows exactly as Imazon publishes them, for the
  years in `time_period`. SAD: one per month, municipality and satellite
  sensor (columns `ALERTA`, `MES`, `ANO`, `SENSOR`, `ESTADO`,
  `MUNICIPIO` and `AREAKM2`). Threat and pressure: one per period,
  ranking, indicator and position (columns `ano`, `trimestre`,
  `legenda`, `recorte`, `classe`, `posicao`, `celulas`, `nome`,
  `modalidade`, `categoria`, `uso`, `jurisdicao` and `estado`)
- `FALSE`: SAD: one row per municipality and month, the sensors’ areas
  added up, with the IBGE municipality code and standardized variable
  names. Threat and pressure: the same rows, with standardized variable
  names and plain words for Imazon’s codes (blank fields are `NA`)

``` r
raw_data = FALSE  # logical
```

### 3. **time_period**

The years to return, in the format YYYY. Any vector of years, such as
`2010:2012`. By default (`NULL`) every year is returned. For
`threat_pressure`, every period of the years asked for is returned.

``` r
time_period = 2020:2024  # numeric
```

### 4. **language**

Output language for variable names.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Variables (treated data)

### SAD (`sad_deforestation`, `sad_degradation`)

| `language = "eng"`  | `language = "pt"` | Description                     |
|---------------------|-------------------|---------------------------------|
| `year`              | `ano`             | Year                            |
| `month`             | `mes`             | Month (1-12)                    |
| `municipality_code` | `cod_municipio`   | IBGE municipality code          |
| `municipality`      | `municipio`       | Municipality name               |
| `state`             | `uf`              | State (two-letter abbreviation) |
| `area`              | `area`            | Area of the alerts, in km²      |

### Threat and pressure (`threat_pressure`)

| `language = "eng"` | `language = "pt"` | Description |
|----|----|----|
| `year` | `ano` | Year |
| `quarter` | `trimestre` | Imazon’s period number within the year (1 to 4; see Period above) |
| `period` | `periodo` | The months the period covers, as Imazon writes them (for example “janeiro a março”) |
| `ranking` | `ranking` | The ranking: `overall`, `indigenous_land`, `federal_conservation_unit` or `state_conservation_unit` (`geral`, `terra_indigena`, `uc_federal`, `uc_estadual`) |
| `indicator` | `indicador` | `threat` (deforestation outside the area, within 10 km of it) or `pressure` (deforestation inside it) (`ameaca`, `pressao`) |
| `rank` | `posicao` | Position in the ranking (1 to 10) |
| `cells` | `celulas` | Number of 10 km cells with deforestation (a count, not km²) |
| `protected_area` | `area_protegida` | Name of the area, as Imazon writes it (for example “TI Yanomami”) |
| `area_type` | `tipo_area` | Type of the area: `indigenous_land`, `federal_conservation_unit` or `state_conservation_unit` (`terra_indigena`, `uc_federal`, `uc_estadual`) |
| `category` | `categoria` | Category of the area (for example “Floresta Nacional”); `NA` when Imazon leaves it blank, and some names are cut short by Imazon |
| `use` | `uso` | Use of the area (“Uso Sustentável”, “Proteção Integral” or “Terra Indígena”); `NA` when blank |
| `jurisdiction` | `jurisdicao` | “Federal” or “Estadual” |
| `states` | `estados` | The states the area is in, as Imazon writes them (for example “AM/RR”) |

------------------------------------------------------------------------

## Examples

``` r
# download treated Imazon deforestation alerts, by municipality and month
data <- load_imazon(
  dataset = "sad_deforestation",
  raw_data = FALSE,
  time_period = 2020:2024,
  language = "eng"
)

# deforested area per year and state
aggregate(area ~ year + state, data = data, FUN = sum)

# download the quarterly threat and pressure rankings of protected areas
rankings <- load_imazon(
  dataset = "threat_pressure",
  raw_data = FALSE,
  time_period = 2025,
  language = "eng"
)

# the ten Indigenous Lands with the most cells of deforestation within 10 km of them,
# in 2025's first quarter
subset(rankings, quarter == 1 & ranking == "indigenous_land" & indicator == "threat")
```

## Data Notes

### What a row is (SAD)

- A municipality-month with no alert has **no row**: a missing row means
  no alert, not missing data
- When several satellite sensors report in the same municipality and
  month, their areas are different alert polygons, so the treated data
  adds them up
- Rows are ordered by year, month, state and municipality

### What a row is (threat and pressure)

- A row is one area in one ranking of one period: the period (`year`,
  `quarter`), the ranking (`ranking`), the indicator (`indicator`) and
  the position (`rank`) identify it
- Imazon publishes only the **ten areas with the most cells** in each
  ranking (fewer when a ranking has fewer areas). An area that is not in
  a period’s ranking is **not** known to be free of deforestation: an
  absence is not a zero
- The `overall` ranking repeats areas that are also in the other three,
  with the same `cells`: keep one `ranking` when you add `cells` up
- Imazon counts each cell once, for the closest protected area. `cells`
  is a count of 10 km × 10 km cells, not an area in km²: it cannot be
  compared with SAD’s `area`
- Rows are ordered by year, quarter, ranking (`overall` first),
  indicator (`threat` first) and position
- The area’s name is the only key Imazon publishes (there is no FUNAI or
  CNUC code), and `states` can hold several states (“AM/PA/RR”)

### Threat and pressure by municipality

There is **no municipal version** of `threat_pressure`, and the function
does not try to build one. What Imazon publishes is the ranking by
protected area, not the cells behind it: the table of cells (which cell
has deforestation, where, and for which area) is not public, so a count
of cells cannot be assigned to municipalities. Sharing an area’s `cells`
among the municipalities it overlaps, in proportion to the overlap,
would produce numbers that are not Imazon’s and that describe no cell,
so it is not offered.

A municipal version is planned **only if it is requested** (please open
an issue on GitHub saying what you need it for). It depends on two
things:

1.  **Imazon’s full table of cells.** Not only the top ten areas of each
    ranking, but every cell with deforestation in each period, with its
    position, its class (threat or pressure) and the area it was
    assigned to. It would have to come from Imazon, with a documented
    and stable download
2.  **A crossing with the municipal mesh.** Each cell would be crossed
    with the municipalities, and a cell that falls in two of them would
    be reported in both, with its overlap area, not split. For *threat*,
    the cells lie in the 10 km ring outside the area, so the crossing
    would use the cells themselves, not the area’s own outline

Until then, `states` is the only geographic information that comes with
each area.

### IBGE municipality codes (SAD)

`municipality_code` is found by matching Imazon’s municipality name and
state with the package’s `municipalities` table (accents, case and
punctuation are ignored). All municipalities of the deforestation alerts
match. A few names in the degradation alerts are listed by Imazon under
another state (for example Machadinho D’Oeste under MT, when it is in
RO); they are not guessed, so their rows are kept with `NA` as the code
and the function warns, saying how much area is affected (0.06% of the
degradation alerts’ area, when checked).

### Important Limitations

1.  **Alerts, not official figures**: SAD is Imazon’s own detection, and
    its numbers differ from those of PRODES (annual) and DETER (daily
    alerts), both by INPE
2.  **Partial current year**: the latest months are the ones Imazon has
    published so far
3.  **Degradation gap**: the degradation alerts have no 2025
4.  **Unofficial interface**: the files are the dashboards’ data feeds;
    if Imazon changes them, the function may need updating
5.  **Municipal level only (SAD)**: the alert polygons themselves are
    not available through this function
6.  **Top ten only (threat and pressure)**: the rankings are truncated
    by Imazon, and are by protected area, not by municipality (see
    above)
7.  **Irregular periods (threat and pressure)**: 2020 is a single period
    and 2021’s three periods are not calendar quarters; `period` says
    which months each covers

### Replaces `imazon_shp`

Until version 1.2.0 `load_imazon()` returned `"imazon_shp"`, a 0 to 3
classification of the municipalities by deforestation pressure (2020),
read from a file on a personal Google Drive. Imazon does not publish
that classification, so it was removed; SAD is a different kind of data
(monthly areas, not a pressure class).

### Using with Other Datasets

This dataset works well in combination with: - **PRODES** and **DETER**:
Compare Imazon’s alerts with INPE’s deforestation figures - **DEGRAD**:
Compare degradation alerts with INPE’s degradation mapping - **CEMPRE**:
Analyze relationship between employment and deforestation - **COMEX**:
Examine trade patterns in high-deforestation vs low-deforestation areas

------------------------------------------------------------------------

## IBAMA

## Overview

The Brazilian Institute of Environment and Renewable Natural Resources
(Instituto Brasileiro do Meio Ambiente e dos Recursos Naturais
Renováveis - IBAMA) dataset documents environmental enforcement actions,
including embargoes of productive assets and fines issued for
environmental violations. This dataset provides individual-level records
of environmental infractions from 2005 onwards, representing the
enforcement activity of Brazil’s primary federal environmental agency.

The data covers environmental violations across multiple sectors
including deforestation, illegal mining, wildlife trafficking, illegal
fishing, and other environmental crimes.

## Data Coverage

The IBAMA dataset includes:

- **Time Period**: Individual enforcement records from 2005 to present
- **Geographic Coverage**: All Brazilian states and the Legal Amazon
  region
- **Infraction Types**: Environmental violations across forestry,
  biodiversity, and natural resource management
- **Actions**: Embargoed areas, distributed fines, and collected fines
- **Individual-Level Detail**: Each record represents a specific
  infraction event

## Dataset Description

### Available Datasets

The function provides access to three distinct datasets tracking
different stages of environmental enforcement:

1.  **Embargoed Areas** (`"embargoed_areas"`)
    - Areas of land subject to federal environmental embargo
    - Productively assets frozen due to illegal activities (typically
      deforestation)
    - Includes area size, location, and embargo date
    - Reads IBAMA’s open-data CSV (`termo_de_embargo.csv`) and matches
      municipalities in 3 tiers (`municipal_overlay()` -\>
      point-in-polygon -\> `COD_MUNICIPIO`), recording `muni_method`
      (`metodo_municipio`), `code_muni_source`, and `muni_divergent`.
      For details, see the [Spatial Overlay
      wiki](https://github.com/datazoompuc/datazoom.amazonia/wiki/Spatial-Overlay).
    - Returned as an `sf` object: the embargoed polygons are in the
      `geometry` column (SIRGAS 2000). About half of the terms have no
      polygon in IBAMA’s data; they are kept with an empty geometry, and
      `data[!sf::st_is_empty(data), ]` keeps the ones that have one
    - Useful for measuring enforcement scope and geographic patterns
2.  **Distributed Fines** (`"distributed_fines"`)
    - Environmental fines issued by IBAMA for violations
    - Fines not yet paid by individuals or corporations
    - Include violation type, fine amount, and entity responsible
    - Track enforcement intensity and violation frequency
3.  **Collected Fines** (`"collected_fines"`)
    - Environmental fines that have been paid
    - Represents actual revenue recovery from environmental violations
    - Subset of distributed fines with payment confirmation
    - Indicates compliance and enforcement effectiveness

### Key Variables

1.  **Infraction Information**: Type of violation, legal basis, date of
    infraction
2.  **Location**: State, municipality, coordinates (when available)
3.  **Enforcement Action**: Type of action (embargo, fine), date of
    action
4.  **Financial Data**: Fine amount, payment status, payment date
5.  **Entity Information**: Individual or corporate identifier, sector
6.  **Embargo Details**: Embargoed area size, land type, geographic
    descriptors

------------------------------------------------------------------------

## Data Aggregation

The function returns either: - **Raw Data**: Individual infraction
records (original format) - **Aggregated Data**: Summary statistics for
each time-location period, including: - Total number of infractions -
Infractions sent to prosecution - Infractions with ongoing legal
proceedings - Embargoed area totals - Fine totals and collection rates

------------------------------------------------------------------------

## Function Parameters

**Options:**

1.  **dataset**: Three possible choices
    - `"embargoed_areas"`: Embargoed productive areas
    - `"distributed_fines"`: Issued fines (paid or unpaid)
    - `"collected_fines"`: Fines that have been paid
2.  **raw_data**:
    - `TRUE`: Individual-level records as originally recorded
    - `FALSE`: Treated/aggregated version of the data
3.  **states**:
    - Specifies which states to return (default: `"all"`)
    - Single state example: `"AC"` (Acre)
    - Multiple states example: `c("AC", "AM", "AP")` (Acre, Amazonas,
      Amapá)
    - The fines are published by IBAMA as one national file, which is
      downloaded whole (about 25 to 30 MB, once per R session) even when
      a single state is asked for
    - Does not apply to embargoed_areas dataset
4.  **language**:
    - `"pt"`: Portuguese language labels and names
    - `"eng"`: English language

------------------------------------------------------------------------

------------------------------------------------------------------------

## Examples

``` r
# download treated embargoed areas data in english
data <- load_ibama(
  dataset = "embargoed_areas",
  raw_data = FALSE,
  language = "eng"
)

# download treated collected fines data from Bahia
data <- load_ibama(
  dataset = "collected_fines",
  raw_data = FALSE,
  states = "BA",
  language = "pt"
)
```

## MapBiomas

## Overview

The MapBiomas project provides comprehensive satellite-based data on
land cover and land use changes across Brazil. The project uses machine
learning algorithms applied to Landsat satellite imagery to classify and
track changes in biomes, land cover types, and economic activities over
time. This dataset is essential for understanding deforestation,
agricultural expansion, conservation outcomes, and landscape dynamics in
the Amazon and other biomes.

MapBiomas represents one of the most detailed and scientifically
rigorous sources of remote sensing data on Brazilian land cover, with
coverage spanning from 1985 to present and annual updates.

## Data Coverage

The MapBiomas dataset includes:

- **Time Period**: Annual data from 1985 onwards; the exact final year
  varies by dataset and even by `geo_level` within the same dataset
  (most run through 2024, a few still stop at 2023 or earlier) – see
  **Measurement Units and Notes** below for how to check the year range
  for a specific `(dataset, geo_level)` pair before assuming it matches
  another
- **Geographic Coverage**: All Brazilian biomes (Amazon, Cerrado,
  Atlantic Forest, Caatinga, Pampa, Pantanal)
- **Spatial Resolution**: 30 meters (Landsat resolution)
- **Temporal Frequency**: Annual maps with seasonal detail
- **Update Schedule**: New data typically released annually with recent
  years added progressively
- **Aggregation Levels**: Municipalities, indigenous lands, states,
  biomes, and protected areas

## Available Datasets

### 1. Land Cover (`"mapbiomas_cover"`)

Annual maps of land cover types including: - **Forest Types**: Native
forest, forest formation, forest plantation - **Non-Forest Vegetation**:
Grassland/pasture, shrub vegetation, herbaceous - **Agricultural Land**:
Temporary crops (annual/seasonal), perennial crops (sugarcane, coffee,
cocoa) - **Urban Areas**: Urban/built-up land and infrastructure -
**Water Bodies**: Rivers, lakes, reservoirs, aquaculture -
**Non-vegetated**: Mining, bare soil, rock outcrops - **Other
Categories**: Cloud coverage, nodata

**Key Applications**: Deforestation monitoring, agricultural expansion,
urbanization patterns, forest conservation

### 2. Land Cover Transitions (`"mapbiomas_transition"`)

**Note**: `geo_level = "municipality"` is temporarily unavailable – the
municipality file (Collection 9) is no longer served by MapBiomas, and
no newer collection publishes municipality-level transitions.
`geo_level = "biome"` (Collection 10) still works.

Year-to-year changes in land cover including: - **Deforestation**:
Conversion from forest to other uses - **Reforestation**: Conversion to
forest types - **Agricultural Transitions**: Changes between crop types
or from other uses to agriculture - **Degradation**: Forest to
degraded/shrub vegetation - **Regeneration**: Abandoned areas returning
to vegetation

**Key Applications**: Deforestation tracking, regeneration assessment,
agricultural dynamics, conservation effectiveness

### 3. Deforestation (`"mapbiomas_deforestation_regeneration"`)

Specific focus on forest loss: - **Deforestation**: Permanent loss of
forest cover - **Degradation Signals**: Forest areas showing stress
indicators - **Cumulative Deforestation**: Total forest loss since
baseline

**Note**: despite the name, this dataset covers deforestation only.
Regeneration is a separate dataset, `"mapbiomas_secondary_vegetation"`
(below).

**Key Applications**: Amazon monitoring, conservation evaluation,
climate impact studies

### 4. Secondary Vegetation (`"mapbiomas_secondary_vegetation"`)

Forest regrowth and natural recovery on previously deforested land: -
**Forest Regeneration**: Secondary forest regrowth and natural
recovery - **Regeneration Extent**: Total area of returning vegetation

**Key Applications**: Regeneration assessment, conservation evaluation,
climate impact studies

### 5. Mining Activities (`"mapbiomas_mining"`)

Areas used for mining operations: - **Active Mining**: Currently
operational extraction sites - **Abandoned Mining**: Previous mining
areas, potentially available for rehabilitation - **Mining Extent**:
Total area impacted by mining activities - **Mining Types**: Surface
mining, artisanal mining, infrastructure

**Key Applications**: Environmental impact assessment, land degradation,
restoration planning, environmental compliance

### 6. Irrigation (`"mapbiomas_irrigation"`)

**Note**: Temporarily unavailable – no irrigation statistics file exists
on MapBiomas’s Dataverse archive at any collection. `docs_url` is left
pointing at MapBiomas’s documentation for whoever investigates a
replacement.

Provides: - **Irrigated Areas**: Extent of irrigation in agricultural
systems - **Irrigation Type**: Drip, center-pivot, flood irrigation -
**Crop Types Under Irrigation**: Which crops receive irrigation

### 7. Water Bodies (`"mapbiomas_water"`)

`"municipality"` and `"biome"` work. **`"state"` is unavailable**: no
MapBiomas collection publishes a state-level water sheet upstream.

- **Surface Water Extent**: Permanent and seasonal water bodies, by
  municipality or biome
- **Seasonal Variation**: Not broken out at annual granularity in the
  current source

### 8. Wildfire Burn Scars (`"mapbiomas_fire"`)

Areas affected by wildfires: - **Burn Scars**: Areas burned in recent
fires - **Fire Extent**: Total area impacted per year - **Fire
Frequency**: Repeated burning in same areas (indicating high fire
risk) - **Fire Season**: Temporal pattern of fires

**Key Applications**: Fire monitoring, ecosystem vulnerability, climate
impacts, fire management

------------------------------------------------------------------------

## Function Parameters

**Options:**

1.  **dataset**: Eight possible choices (irrigation temporarily
    unavailable)
    - `"mapbiomas_cover"`: Land cover types
    - `"mapbiomas_transition"`: Changes in land cover (`"municipality"`
      temporarily unavailable; biome works)
    - `"mapbiomas_deforestation_regeneration"`: Deforestation only (see
      note above – regeneration is a separate dataset)
    - `"mapbiomas_secondary_vegetation"`: Forest regeneration/regrowth
    - `"mapbiomas_mining"`: Mining areas
    - `"mapbiomas_irrigation"`: Irrigated areas (temporarily
      unavailable)
    - `"mapbiomas_water"`: Water bodies (`"state"` unavailable;
      municipality/biome work)
    - `"mapbiomas_fire"`: Wildfire burn scars
2.  **raw_data**:
    - `TRUE`: Data in original format from MapBiomas
    - `FALSE`: Cleaned and standardized version (recommended for
      analysis)
3.  **geo_level**: Varies by dataset
    - For `"mapbiomas_cover"`: `"municipality"` or `"indigenous_land"`
    - For `"mapbiomas_transition"`: `"biome"` only (`"municipality"`
      temporarily unavailable)
    - For `"mapbiomas_deforestation_regeneration"`: `"municipality"`
      only
    - For `"mapbiomas_secondary_vegetation"`: `"municipality"` only
    - For `"mapbiomas_mining"`: `"indigenous_land"` or `"municipality"`
    - For `"mapbiomas_irrigation"`: `"state"` or `"biome"` (both
      temporarily unavailable)
    - For `"mapbiomas_water"`: `"municipality"` or `"biome"` (`"state"`
      currently unavailable)
    - For `"mapbiomas_fire"`: `"state"` only
4.  **language**:
    - `"pt"`: Portuguese language labels
    - `"eng"`: English language

------------------------------------------------------------------------

## Measurement Units and Notes

- **All Areas**: Measured in hectares (ha)
- **1 hectare**: Approximately 2.47 acres
- **Validation**: MapBiomas uses field validation and visual
  interpretation to ensure accuracy
- **Updates**: Historical data may be revised with new collections and
  improved algorithms
- **Collections differ across datasets, and even across `geo_level`s of
  the same dataset.** MapBiomas does not release every dataset on the
  same collection at the same time, and this package sometimes
  deliberately pins one `geo_level` behind its siblings when a newer
  collection is missing a sheet it needs (e.g. `"mapbiomas_mining"`’s
  `"indigenous_land"` row is one collection behind its `"municipality"`
  row – verified live; MapBiomas dropped that sheet from the newer
  file). Don’t assume one row’s collection or year range applies to
  another row of the same dataset.

------------------------------------------------------------------------

------------------------------------------------------------------------

## Examples

``` r
# download treated MapBiomas land cover data by municipality
data <- load_mapbiomas(
  dataset = "mapbiomas_cover",
  raw_data = FALSE,
  geo_level = "municipality",
  language = "eng"
)

# download treated data on mining on indigenous lands
data <- load_mapbiomas(
  dataset = "mapbiomas_mining",
  raw_data = FALSE,
  geo_level = "indigenous_land",
  language = "eng"
)

# download treated wildfire burn scar data by state
data <- load_mapbiomas(
  dataset = "mapbiomas_fire",
  raw_data = FALSE,
  geo_level = "state",
  language = "eng"
)
```

## TerraClimate

## Overview

TerraClimate is a global climate and climatic water balance dataset
developed by the [Climatology Lab](https://www.climatologylab.org/) at
University of California, Merced. This package provides access to
TerraClimate data for Brazil and the Amazon region.

This dataset provides:

- **High-resolution climate data**: Monthly climate variables at ~4km
  resolution globally
- **Comprehensive variables**: Temperature, precipitation, wind,
  radiation, soil moisture, drought indices
- **Water balance data**: Evapotranspiration, runoff, water deficit
  calculations
- **Temporal coverage**: Monthly data from 1958 to present (continuously
  updated)
- **Global coverage**: Available worldwide, subset here for Brazil
- **Satellite-derived data**: Combines satellite observations with
  ground station networks
- **Research quality**: Peer-reviewed, widely used in climate and
  ecological research

TerraClimate is essential for understanding climate variability, water
availability, drought risk, agricultural potential, and climate change
impacts across Brazil and the Amazon.

### Data Source and Methodology

TerraClimate data is compiled by: - University of California Climatology
Lab - Integration of satellite and ground-based observations - Validated
against station networks - Downscaled to ~4km global resolution -
Monthly temporal resolution with daily and subdaily estimates available

For more information, visit [TerraClimate
Project](https://www.climatologylab.org/terraclimate.html).

------------------------------------------------------------------------

## Available Climate Variables

TerraClimate provides 13 main climate and water balance variables:

| Dataset | Code | Description | Units |
|----|----|----|----|
| max_temperature | tmax | Maximum 2-m Temperature | °C |
| min_temperature | tmin | Minimum 2-m Temperature | °C |
| wind_speed | ws | Wind Speed at 10-m | m/s |
| vapor_pressure_deficit | vpd | Vapor Pressure Deficit | kPa |
| vapor_pressure | vap | 2-m Vapor Pressure | kPa |
| snow_water_equivalent | swe | Snow Water Equivalent at End of Month | mm |
| shortwave_radiation_flux | srad | Downward Shortwave Radiation Flux | W/m² |
| soil_moisture | soil | Soil Moisture at End of Month | mm |
| runoff | q | Runoff | mm |
| precipitation | ppt | Accumulated Precipitation | mm |
| potential_evaporation | pet | Reference Evapotranspiration | mm |
| climatic_water_deficit | def | Climatic Water Deficit | mm |
| water_evaporation | aet | Actual Evapotranspiration | mm |
| palmer_drought_severity_index | PDSI | Palmer Drought Severity Index | unitless |

------------------------------------------------------------------------

## Data Format and Coverage

### Spatial Resolution

- **Resolution**: Approximately 4 km (0.04° at equator)
- **Coverage**: Global; subset available for Brazil and Legal Amazon
  (bounding box derived from the municipal mesh)
- **Municipal aggregation**: Uses
  `raster_municipal_extract(..., fun = "mean", weights = TRUE)` to
  return a municipality × month `tibble` (`raw_data = TRUE` returns
  cell-level `cell_id` and `cell_share`). For details, see the [Spatial
  Overlay
  wiki](https://github.com/datazoompuc/datazoom.amazonia/wiki/Spatial-Overlay).
- **Coordinates**: WGS84 latitude/longitude

### Temporal Resolution

- **Frequency**: Monthly
- **Time span**: 1958 to present (continuously updated)
- **Data lag**: Recent months added as they become available (typically
  2-3 months delay)

### Data Type

- **Format**: NetCDF files (raster/grid data)
- **Size**: Large for multi-year, multi-variable downloads
- **Access**: Downloaded from THREDDS server

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Selects which climate variable to download.

``` r
# Temperature and radiation
dataset = "max_temperature"         # tmax
dataset = "min_temperature"         # tmin
dataset = "shortwave_radiation_flux" # srad

# Water and moisture
dataset = "precipitation"           # ppt
dataset = "potential_evaporation"   # pet
dataset = "water_evaporation"       # aet (actual evapotranspiration)
dataset = "soil_moisture"           # soil
dataset = "runoff"                  # q

# Atmospheric variables
dataset = "wind_speed"              # ws
dataset = "vapor_pressure"          # vap
dataset = "vapor_pressure_deficit"  # vpd

# Drought and composite indices
dataset = "climatic_water_deficit"  # def
dataset = "palmer_drought_severity_index" # PDSI
dataset = "snow_water_equivalent"   # swe
```

### 2. **raw_data**

Controls data format returned.

- `TRUE`: Returns raw raster data (NetCDF, SpatRaster format)
- `FALSE`: Returns aggregated data (specific format depends on
  configuration)

``` r
raw_data = FALSE  # logical
```

### 3. **time_period**

Specifies which year(s) to download.

**Available range**: 1958 to present (most recent months have 2-3 month
lag)

``` r
time_period = 2020              # single year
time_period = c(2010, 2020)     # specific years
time_period = 2010:2020         # range of years
```

### 4. **legal_amazon_only**

Restricts geographic coverage to Legal Amazon region.

- `TRUE`: Downloads only data for Legal Amazon region (much smaller
  files)
- `FALSE`: Downloads data for all Brazil (larger files)

``` r
legal_amazon_only = TRUE  # logical
```

**Recommendation**: Use `TRUE` to significantly reduce download size for
Amazon-focused research.

### 5. **language**

Output language for variable names and documentation.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Important Download Considerations

**Data Size**: TerraClimate raster data is substantial. Consider:

- **File size**: Multi-year downloads can be very large (hundreds of MB
  to GBs)
- **Internet**: High-speed connection recommended; THREDDS downloads can
  be slow
- **Storage**: Ensure sufficient disk space (multiple years of global
  data is large)
- **Time**: Downloads may take considerable time
- **Memory**: Raster processing requires sufficient RAM

**Recommendations**: - Use `legal_amazon_only = TRUE` to reduce size by
~95% - Download single or 2-3 year periods rather than decades at once -
Use high-speed internet connection - Have at least 10-50 GB free disk
space for multi-year downloads

------------------------------------------------------------------------

## Examples

``` r
# download precipitation data for the Legal Amazon (2020)
precip <- load_climate(
  dataset = "precipitation",
  time_period = 2020,
  legal_amazon_only = TRUE,
  language = "eng"
)
# download maximum temperature for multiple years, all of Brazil
max_temp <- load_climate(
  dataset = "max_temperature",
  time_period = 2010:2012,
  language = "eng"
)
```

------------------------------------------------------------------------

## Data Notes

### Variable Definitions

- **Tmax/Tmin**: Monthly average maximum and minimum 2-meter air
  temperatures
- **Precipitation**: Accumulated monthly precipitation
- **Evapotranspiration (AET)**: Actual water loss from soil + plants
  through evaporation/transpiration
- **Potential Evaporation (PET)**: Theoretical maximum
  evapotranspiration if unlimited water
- **Runoff**: Water flowing overland/through soil to streams
- **Soil Moisture**: Water stored in root zone at month end
- **Vapor Pressure Deficit (VPD)**: Difference between saturated and
  actual vapor pressure (indicator of atmospheric dryness)
- **Water Deficit (DEF)**: Accumulated water stress (PET - AET)
- **PDSI**: Standardized drought index (-4 to +4 scale)

### Data Quality

- **Validation**: Validated against independent station networks

- **Uncertainty**: Varies by region; higher in data-sparse areas

- **Interpolation**: Satellite and station data combined and downscaled
  to 4km

- **Reliability**: Generally excellent for temperature and
  precipitation; water balance variables have higher uncertainty

### Important Limitations

1.  **Raster data large**: Multi-year downloads can be hundreds of MB to
    GBs
2.  **4km resolution**: Suitable for regional analysis; may miss local
    variation
3.  **Monthly aggregation**: Daily and sub-daily variation not captured
4.  **Recent data lag**: Most recent 2-3 months not yet available
5.  **Interpolation uncertainty**: Some regions have lower data density
6.  **Snow/ice areas**: Less accurate in high mountains or glaciated
    regions (not major issue for Amazon)

### Recommended Processing

Due to large file size: - **Aggregate early**: Summarize by month/year
quickly to reduce memory use - **Legal Amazon only**: Massive size
reduction if working in Amazon region - **Subset years**: Download only
years of interest rather than decades - **Extract points**: If doing
point-based analysis, extract specific coordinates to simplify data -
**Use cloud computing**: Consider cloud platforms (Google Earth Engine)
for very large analyses

------------------------------------------------------------------------

## SEEG

## Overview

SEEG (Sistema de Estimativa de Emissões e Remoções de Gases de Efeito
Estufa - System of Estimates of Emissions and Removals of Greenhouse
Gases) is Brazil’s most comprehensive greenhouse gas emissions database,
developed by [Observatório do Clima](https://oc.eco.br/) (Climate
Observatory).

This dataset provides:

- **Greenhouse gas emissions**: estimates covering emissions and
  removals across all major sectors
- **Multi-sector coverage**: agriculture, energy, land use change,
  industrial processes, waste
- **Municipality, state, and country levels**: geographic disaggregation
  for regional analysis
- **Time series**: 1970-2024

For more information, visit [SEEG Project](https://www.seeg.org.br/) and
[Observatório do Clima](https://oc.eco.br/).

------------------------------------------------------------------------

## Data Version

The package reads SEEG’s **v13.0** municipal summary workbook
(`seeg.eco.br`). Categories are organized as `Setor de emissão` /
`Categoria emissora` / `Sub-categoria emissora` / `Recorte` /
`Atividade geral`. There is no `time_period` argument – every call
returns the full series.

### Detail not included

A few dimensions are not available in the current data:

- No `gas`/`produto` breakdown – emissions are not split by individual
  gas.
- **seeg_farming**: no species/crop-level detail.
- **seeg_industry**: no input/technology-level detail (partly offset by
  an actual/potential emission split and a finer end-use breakdown).
- **seeg_energy**: no fuel-type breakdown (gasoline, diesel, LPG, etc.).
- **seeg_land**: no **biome** dimension and no origin-to-destination
  **land-cover transition matrix** – only four coarser categorical
  fields.

------------------------------------------------------------------------

## Available Datasets

### **1. seeg (All Sectors Combined)**

Complete greenhouse gas emissions across all sectors in one dataset.
**Only available with `raw_data = TRUE`** – it cannot be requested
treated (`raw_data = FALSE`).

- **Coverage**: all sectors, 1970-2024
- **Geographic levels**: country, state, municipality
- **Format**: the cleaned source sheet – one row per municipality x
  category path, with one numeric column per year (`x1970`…`x2024`)

### **2. seeg_farming (Agricultural and Livestock Emissions)**

Sector: `Agropecuaria`. **Only available with `raw_data = FALSE`.**

### **3. seeg_energy (Energy Sector Emissions)**

Sector: `Energia`. **Only available with `raw_data = FALSE`.** No
fuel-type breakdown (see “Detail not included” above).

### **4. seeg_land (Land Use Change Emissions)**

Sector: `Mudanca de Uso da Terra e Floresta`. **Only available with
`raw_data = FALSE`.** No biome dimension and no land-cover transition
matrix (see “Detail not included” above).

### **5. seeg_industry (Industrial Process Emissions)**

Sector: `Processos Industriais`. **Only available with
`raw_data = FALSE`.**

### **6. seeg_residuals (Waste and Residuals Emissions)**

Sector: `Residuos`. **Only available with `raw_data = FALSE`.**

------------------------------------------------------------------------

## Output Columns (`raw_data = FALSE`)

Every `seeg_*` sector dataset returns long-format data, one row per
category combination and year, with a single `value` (eng) / `Valor`
(pt) column. The columns available depend on `geo_level` and on which
4th categorical dimension that sector carries:

| geo_level | eng columns | pt columns |
|----|----|----|
| municipality | year, city, state, ibge, sector, emission_category, emission_subcategory, **\<4th dim\>**, general_activity, emission_type, value | Ano, municipio, estado, ibge, setor, categoria_emissao, subcategoria_emissao, **\<4th dim\>**, atividade_geral, tipo_emissao, Valor |
| state | (drops city, ibge) | (drops municipio, ibge) |
| country | (also drops state) | (also drops estado) |

The 4th dimension’s name (and whether it is translated in `pt`) differs
by sector:

| Dataset        | eng name         | pt name      | pt renamed?              |
|----------------|------------------|--------------|--------------------------|
| seeg_residuals | waste_stream     | tipo_residuo | yes                      |
| seeg_farming   | emission_pathway | via_emissao  | yes                      |
| seeg_industry  | emission_scope   | recorte      | **no – stays `recorte`** |
| seeg_energy    | emission_scope   | recorte      | **no – stays `recorte`** |
| seeg_land      | emission_scope   | recorte      | **no – stays `recorte`** |

**`language = "pt"` output is never value-translated** – only
`language = "eng"` runs SEEG’s PT-\>EN value dictionaries
(`SEEG_SECTOR_EN`, `SEEG_EMISSION_TYPE_EN`, and one
category/subcategory/dimension/activity dictionary per sector, in
`R/seeg.R`). A PT call returns the source’s own Portuguese values as-is.

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Selects which emission sector to download.

``` r
dataset = "seeg"              # All sectors (raw_data = TRUE only)
dataset = "seeg_farming"      # Agriculture and livestock (raw_data = FALSE only)
dataset = "seeg_energy"       # Energy sector (raw_data = FALSE only)
dataset = "seeg_land"         # Land use changes (raw_data = FALSE only)
dataset = "seeg_industry"     # Industrial processes (raw_data = FALSE only)
dataset = "seeg_residuals"    # Waste and residuals (raw_data = FALSE only)
```

### 2. **raw_data**

Controls whether to download the original or the treated data. **Each
dataset only works with one value** (see above): `"seeg"` requires
`TRUE`; every `seeg_*` sector requires `FALSE`.

### 3. **geo_level**

Specifies geographic aggregation level.

- `"country"`: national total
- `"state"`: state-level emissions (27 units)
- `"municipality"`: all 5,570+ municipalities

### 4. **language**

Output language for column names and, for `eng` only, translated values.

- `"pt"`: Portuguese column names, source’s own Portuguese values
  (untranslated)
- `"eng"`: English column names and translated values

**Note on timing**: the source workbook is 250MB+; downloads may take
time. A session-scoped download+parse cache (`R/download.R`) avoids
re-downloading it if you load more than one SEEG dataset in the same
session.

------------------------------------------------------------------------

## Examples

### Example 1: All sectors combined (raw data) at the country level

``` r
# note: dataset = "seeg" only works with raw_data = TRUE
all_emissions <- load_seeg(
  dataset = "seeg",
  raw_data = TRUE,
  geo_level = "country",
  language = "eng"
)
```

### Example 2: Agricultural emissions by state

``` r
farming <- load_seeg(
  dataset = "seeg_farming",
  raw_data = FALSE,
  geo_level = "state",
  language = "eng"
)
```

### Example 3: Land use change emissions by state

``` r
land_use <- load_seeg(
  dataset = "seeg_land",
  raw_data = FALSE,
  geo_level = "state",
  language = "eng"
)
```

### Example 4: Energy emissions by municipality

``` r
energy <- load_seeg(
  dataset = "seeg_energy",
  raw_data = FALSE,
  geo_level = "municipality",
  language = "eng"
)
```

### Example 5: Industrial process emissions by state

``` r
industry <- load_seeg(
  dataset = "seeg_industry",
  raw_data = FALSE,
  geo_level = "state",
  language = "eng"
)
```

### Example 6: Waste emissions by state

``` r
residuals <- load_seeg(
  dataset = "seeg_residuals",
  raw_data = FALSE,
  geo_level = "state",
  language = "eng"
)
```

## Limitations

1.  **No year selection**: entire series (1970-2024) is downloaded;
    there is no `time_period` argument.
2.  **File size**: the source workbook is 250MB+; a stable connection is
    recommended.
3.  **Missing detail**: see “Detail not included” above – fuel type,
    species/crop detail, biome, and the land-cover transition matrix are
    not available in the current data.
4.  **`pt` output is untranslated**: only `language = "eng"` runs SEEG’s
    value dictionaries.

------------------------------------------------------------------------

🔴 This function uses the `googledrive` package to download data at the
municipality level. In case of authentication errors, see
[googledrive](#googledrive).

## CENSOAGRO

## Overview

The Census of Agriculture (Censo Agropecuário) is Brazil’s comprehensive
survey of agricultural establishments and activities, conducted by IBGE
(Instituto Brasileiro de Geografia e Estatística). This census collects
detailed information about:

- **Agricultural establishments**: characteristics, size, and management
- **Agricultural producers**: demographics, education, and land
  ownership conditions
- **Production activities**: crops, livestock, and agroindustry
  operations
- **Rural employment and labor**: workforce characteristics and wages
- **Agricultural inputs**: machinery, equipment, and technology adoption

The census provides critical data for agricultural policy, market
research, and understanding the structure of Brazilian agriculture
across regional and temporal dimensions.

### Data Coverage

Data is collected at multiple geographic levels: - **Country level**:
aggregate national statistics - **State level**: disaggregated by
Brazilian states - **Municipality level**: available for select datasets
(currently `"livestock_production"`)

Historical data spans from 1920 onwards, with different time series
available for different datasets based on IBGE’s survey methodology
evolution.

------------------------------------------------------------------------

## Available Datasets

### 1. **agricultural_land_area**

Provides comprehensive data on total agricultural land area and the
number of agricultural properties.

- **Key metrics**: Total land area (hectares), number of properties
- **Time period**: 1920, 1940, 1950, 1960, 1970, 1975, 1980, 1985, 1995,
  2006
- **Geographic levels**: Country, State
- **Use case**: Track long-term trends in farm consolidation and total
  agricultural land expansion

### 2. **agricultural_area_use**

Details how agricultural properties use their land (crop farming,
pasture, forests, etc.).

- **Key metrics**: Area by use category (temporary crops, permanent
  crops, natural pastures, planted pastures, forest for forest
  production, protected natural vegetation, other areas)
- **Time period**: 1970 onwards (1970, 1975, 1980, 1985, 1995, 2006)
- **Geographic levels**: Country, State
- **Use case**: Analyze land use transitions, deforestation patterns,
  and agricultural intensification

### 3. **agricultural_employees_tractors**

Captures information about the agricultural workforce and mechanization
levels.

- **Key metrics**: Number of employees, number of tractors, employed
  persons
- **Time period**: 1970 onwards (1970, 1975, 1980, 1985, 1995, 2006)
- **Geographic levels**: Country, State
- **Use case**: Study agricultural mechanization trends and rural
  employment dynamics

### 4. **agricultural_producer_condition**

Describes the tenure status of agricultural land (ownership, rental,
partnership, etc.).

- **Key metrics**: Number of properties by producer condition (owner,
  tenant, partner, occupant)
- **Time period**: 1920, 1940, 1950, 1960, 1970, 1975, 1980, 1985, 1995,
  2006
- **Geographic levels**: Country, State
- **Use case**: Understand land tenure structures and changes in
  property ownership patterns

### 5. **animal_production**

Details the number of livestock animals farmed by species and type.

- **Key metrics**: Number of animals by species (cattle, pigs, poultry,
  sheep, horses, goats, water buffalo, etc.), number of establishments
- **Time period**: 1970 onwards (1970, 1975, 1980, 1985, 1995, 2006)
- **Geographic levels**: Country, State
- **Use case**: Monitor livestock herd sizes and sectoral changes in
  animal agriculture

### 6. **animal_products**

Quantifies production volumes of animal-based products.

- **Key metrics**: Production quantities (eggs, milk, honey, wool, hide,
  etc.)
- **Time period**: 1920, 1940, 1950, 1960, 1970, 1975, 1980, 1985, 1995,
  2006
- **Geographic levels**: Country, State
- **Use case**: Track historical trends in dairy, poultry, and other
  animal product sectors

### 7. **vegetable_production_area**

Provides detailed crop production data including area planted and volume
produced.

- **Key metrics**: Area planted (hectares), quantity produced
  (kilograms), number of establishments by crop type
- **Time period**: 1920, 1940, 1950, 1960, 1970, 1975, 1980, 1985, 1995,
  2006
- **Geographic levels**: Country, State
- **Use case**: Comprehensive analysis of crop production patterns and
  agricultural productivity

### 8. **vegetable_production_temporary**

Focuses specifically on temporary crops (annual crops that must be
replanted each season).

- **Key metrics**: Area planted, quantity produced for crops like
  soybeans, corn, beans, cassava
- **Time period**: 1970 onwards (1970, 1975, 1980, 1985, 1995, 2006)
- **Geographic levels**: Country, State
- **Use case**: Study annual crop production cycles and seasonal
  variations

### 9. **vegetable_production_permanent**

Focuses on permanent crops (perennial crops that produce for multiple
years).

- **Key metrics**: Area planted, quantity produced for crops like
  coffee, sugarcane, cocoa, oranges
- **Time period**: 1940 onwards (1940, 1950, 1960, 1970, 1975, 1980,
  1985, 1995, 2006)
- **Geographic levels**: Country, State
- **Use case**: Analyze long-cycle crop production and regional
  specialization

### 10. **livestock_production**

Specialized dataset on bovine cattle production and related
establishments.

- **Key metrics**: Number of cattle establishments, herd size, number of
  properties
- **Time period**: 2017 (most recent census year)
- **Geographic levels**: **Municipality only** – unlike every other
  dataset in this vignette, `livestock_production` is not available at
  the country or state level
- **Use case**: Detailed regional analysis of cattle ranching, including
  municipality-level data

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Selects which dataset to download. See dataset descriptions above.

``` r
dataset = "agricultural_land_area"  # character string
```

### 2. **raw_data**

Controls whether to download the original data or the processed/cleaned
version.

- `TRUE`: Returns raw data exactly as published by IBGE
- `FALSE`: Returns treated data with standardized formatting, variable
  names in English, and consistent units

**Default behavior**: Raw data typically requires more cleaning and
interpretation, while treated data is ready for immediate analysis.

``` r
raw_data = FALSE  # logical
```

### 3. **geo_level**

Specifies the geographic aggregation level.

- `"country"`: National aggregate
- `"state"`: Disaggregated by Brazilian state
- `"municipality"`: Available only for `"livestock_production"`, and the
  *only* level that dataset supports – `"country"`/`"state"` are not
  available for `livestock_production`

``` r
geo_level = "state"  # character string
```

### 4. **time_period**

Defines which year(s) to download. Availability varies by dataset:

| Dataset | Available Years |
|----|----|
| `agricultural_land_area` | `1920, 1940, 1950, 1960, 1970, 1975, 1980, 1985, 1995, 2006` |
| `agricultural_area_use` | `1970, 1975, 1980, 1985, 1995, 2006` |
| `agricultural_employees_tractors` | `1970, 1975, 1980, 1985, 1995, 2006` |
| `agricultural_producer_condition` | `1920, 1940, 1950, 1960, 1970, 1975, 1980, 1985, 1995, 2006` |
| `animal_production` | `1970, 1975, 1980, 1985, 1995, 2006` |
| `animal_products` | `1920, 1940, 1950, 1960, 1970, 1975, 1980, 1985, 1995, 2006` |
| `vegetable_production_area` | `1920, 1940, 1950, 1960, 1970, 1975, 1980, 1985, 1995, 2006` |
| `vegetable_production_temporary` | `1970, 1975, 1980, 1985, 1995, 2006` |
| `vegetable_production_permanent` | `1940, 1950, 1960, 1970, 1975, 1980, 1985, 1995, 2006` |
| `livestock_production` | `2017` (municipality only) |

You can request a single year or a range of years:

``` r
time_period = 2006           # single year
time_period = c(1995, 2006)  # multiple specific years
time_period = 1995:2006      # will select years within this range that are available
```

### 5. **language**

Output language for variable names and labels.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Examples

``` r
# download treated land area data at the country level in 2006
data <- load_censoagro(
  dataset = "agricultural_land_area",
  raw_data = FALSE,
  geo_level = "country",
  time_period = 2006,
  language = "eng"
)

# download treated temporary crop data by state in 1995 in portuguese
data <- load_censoagro(
  dataset = "vegetable_production_temporary",
  raw_data = FALSE,
  geo_level = "state",
  time_period = 1995,
  language = "pt"
)

# download municipality-level cattle data (only available for livestock_production)
data <- load_censoagro(
  dataset = "livestock_production",
  raw_data = FALSE,
  geo_level = "municipality",
  time_period = 2017,
  language = "eng"
)
```

## Data Notes

### Raw vs. Treated Data

- **Raw data** (`raw_data = TRUE`): Exactly as published by IBGE, with
  original formatting and Portuguese variable names
- **Treated data** (`raw_data = FALSE`): Cleaned and standardized with
  English variable names, consistent units (hectares for area, kilograms
  for production quantities), and NA values properly handled

### Data Organization

When using treated data, the output is typically in long format with one
row per observation unit, containing: - Geographic identifiers (state,
municipality if applicable) - Year of the census - Product/category
names (crop type, animal species, etc.) - Quantitative measurements
(area, quantity, count) - Number of establishments/properties

### Important Considerations

1.  **Time gaps**: Census data is not collected every year. Years with
    no data simply won’t be available.
2.  **Geographic changes**: Brazil’s state boundaries have changed
    historically; use caution when comparing very old data
3.  **Definition changes**: IBGE’s classification of crops and
    agricultural activities has evolved. Variables may not be directly
    comparable across all decades.
4.  **Municipality data**: Currently only available for
    `livestock_production` in 2017
5.  **Download size**: Historical data requests with multiple years may
    be large; plan accordingly

### Citing the Data

When using this data in research or publications, cite:

> IBGE - Instituto Brasileiro de Geografia e Estatística. Censo
> Agropecuário. Available at:
> <https://sidra.ibge.gov.br/pesquisa/censo-agropecuario>

------------------------------------------------------------------------

# Social Data

## IPS

## Overview

The [Amazon Social Progress Index (IPS)](https://imazon.org.br/) is a
comprehensive indicator framework that measures social and environmental
progress in the Legal Amazon region. This collaborative initiative
combines:

- **Imazon** (Instituto do Homem e Meio Ambiente da Amazônia): Brazilian
  research organization
- **Social Progress Imperative**: International organization focused on
  measuring societal well-being

This dataset captures:

- **Multi-dimensional development indicators**: Spanning 8 domains of
  social and environmental progress
- **Municipality-level data**: All Legal Amazon municipalities assessed
- **Quality of life metrics**: Health, education, sanitation,
  infrastructure
- **Environmental indicators**: Forest cover, deforestation risk,
  sustainability
- **Violence and safety**: Public safety and security metrics
- **Temporal coverage**: Data from 2014, 2018, 2021, 2023
- **Geographic coverage**: 570+ municipalities across Legal Amazon

The IPS provides a holistic view of sustainable development, moving
beyond simple economic measures (GDP) to encompass environmental
sustainability and social well-being.

### Data Source and Methodology

The Social Progress Index: - Based on 50+ individual indicators across
12 domains - Uses data from government agencies, NGOs, and research
institutions - Aggregated into 3 main dimensions and 12 subdimensions -
Indexed to 0-100 scale for comparability - Methodologically rigorous
with transparent weighting

For detailed methodology, visit [Social Progress
Imperative](https://www.socialprogress.org/).

------------------------------------------------------------------------

## Available Dimensions

The IPS framework includes 8 main dataset options:

### **1. all**

Complete Social Progress Index with all dimensions and indicators.

- **Coverage**: Comprehensive assessment across all domains
- **Variables**: All indicators and index scores
- **Use cases**: Holistic development analysis, overall progress
  tracking, multi-dimensional comparisons

### **2. life_quality**

Indicators related to quality of life and well-being.

- **Variables**: Healthcare quality, life expectancy, nutrition, shelter
  quality
- **Use cases**: Health and wellness analysis, living standards
  assessment, healthcare quality evaluation

### **3. sanit_habit**

Sanitation and habitat indicators.

- **Variables**: Access to improved sanitation, water quality, housing
  conditions
- **Use cases**: Infrastructure assessment, water and sanitation access
  analysis, housing quality evaluation

### **4. violence**

Public safety and violence indicators.

- **Variables**: Crime rates, safety perceptions, homicide data
- **Use cases**: Public safety analysis, violence hotspot
  identification, security trends

### **5. educ**

Education and literacy indicators.

- **Variables**: School enrollment, literacy rates, educational
  attainment, quality of education
- **Use cases**: Education access analysis, literacy trends, human
  capital assessment

### **6. communic**

Communication and connectivity indicators.

- **Variables**: Internet access, mobile phone coverage, communication
  infrastructure
- **Use cases**: Digital divide analysis, connectivity assessment, tech
  adoption patterns

### **7. mortality**

Health and mortality indicators.

- **Variables**: Child mortality, maternal mortality, mortality rates by
  cause
- **Use cases**: Health outcomes analysis, maternal/child health
  assessment, disease burden evaluation

### **8. deforest**

Environmental and deforestation indicators.

- **Variables**: Forest cover, deforestation rates, environmental
  sustainability
- **Use cases**: Forest monitoring, environmental assessment,
  climate/conservation analysis

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Selects which dimension(s) to download.

``` r
dataset = "all"         # All dimensions
dataset = "life_quality" # Quality of life metrics
dataset = "sanit_habit"  # Sanitation and habitat
dataset = "violence"     # Public safety and violence
dataset = "educ"         # Education indicators
dataset = "communic"     # Communication and connectivity
dataset = "mortality"    # Health and mortality
dataset = "deforest"     # Environmental and deforestation
```

### 2. **raw_data**

Controls whether to download original or processed data.

- `TRUE`: Returns raw data exactly as published
- `FALSE`: Returns treated data with standardized English variable names
  and formatting

``` r
raw_data = FALSE  # logical
```

### 3. **time_period**

Specifies which assessment year(s) to download.

**Available years**: 2014, 2018, 2021, 2023

``` r
time_period = 2023              # Most recent
time_period = c(2018, 2023)     # Specific years
time_period = c(2014, 2018, 2021, 2023)  # Multiple years
```

### 4. **language**

Output language for variable names and labels.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Examples

``` r
# download raw IPS data from 2014
data <- load_ips(
  dataset = "all",
  raw_data = TRUE,
  time_period = 2014,
  language = "eng"
)

# download treated deforestation IPS data from 2018 in portuguese
data <- load_ips(
  dataset = "deforest",
  raw_data = FALSE,
  time_period = 2018,
  language = "pt"
)
```

## Data Notes

### Index Scales

- **0-100 scale**: All indices standardized to 0-100 for comparison
- **Higher is better**: Across all dimensions except deforestation
  (where higher forest index = better)
- **Comparable across dimensions**: Standardized scale allows
  cross-dimension comparison

### Dimensions and Indicators

Each dimension contains multiple indicators: - **Life quality**: 4-6
indicators - **Sanitation/habitat**: 3-5 indicators  
- **Violence**: 3-4 indicators - **Education**: 3-4 indicators -
**Communication**: 2-3 indicators - **Mortality**: 3-4 indicators -
**Deforestation**: 2-3 indicators

(Exact number varies by year and methodology)

### Temporal Comparisons

When comparing across years (2014, 2018, 2021, 2023): - Methodology may
have evolved between assessments - New indicators may have been added -
Some municipalities may not have data in all years - Use caution
comparing very old (2014) with recent (2023) data

### Missing Data

- Some municipalities may lack data for specific indicators
- Remote or less accessible areas may have less complete data
- Use `na.rm = TRUE` in aggregations to handle missing values

### Geographic Coverage

- Covers 570+ municipalities in the Legal Amazon
- Includes all states with Amazon territory
- Some frontier/protected areas may lack complete data

------------------------------------------------------------------------

## IEMA

## Overview

Data from the Institute of Environment and Water Resources (Instituto de
Energia e Meio Ambiente - IEMA), documenting electric energy access
across the Amazon region. This dataset provides comprehensive
information on populations without access to electric energy throughout
the Legal Amazon in 2018, offering critical insights into energy poverty
and infrastructure gaps in the region.

The IEMA dataset is particularly valuable for understanding energy
access disparities in the Amazon, including remote communities,
indigenous territories, and areas with limited infrastructure
development.

## Data Coverage

The IEMA dataset includes:

- **Time Period**: Cross-sectional data from 2018
- **Geographic Coverage**: Legal Amazon region (9 states and partial
  coverage of others)
- **Unit of Analysis**: Municipalities and/or census areas within the
  Amazon
- **Population Focus**: Population without access to electric energy
  (energy-poor populations)
- **Variables**: Energy access indicators, population counts, and
  geographic identifiers

## Dataset Description

### Key Variables

1.  **Population Without Energy Access**: Number of individuals lacking
    access to electric energy
2.  **Geographic Identifiers**: Municipality, state, and biome
    information
3.  **Settlement Type**: Rural vs. urban classification where available
4.  **Indigenous Territory Data**: Energy access in indigenous lands
    (where applicable)
5.  **Infrastructure Indicators**: Distance to grid, cost of connection,
    barriers to access

### Geographic Coverage

The Legal Amazon encompasses: - **9 Full States**: Amazonas, Roraima,
Acre, Amazonas, Rondônia, Mato Grosso, Amapá, Pará, Maranhão - **Partial
Coverage**: Parts of Maranhão and other states - **Total Area**:
Approximately 5.5 million square kilometers - **Population Focus**:
Amazon-dwelling populations with particular attention to vulnerable
groups

### Energy Access Dimensions

The dataset addresses multiple aspects of energy poverty: - **Access
Type**: Grid connection vs. off-grid solutions - **Reliability**:
Service quality and availability - **Affordability**: Connection costs
and monthly tariffs - **Geographic Barriers**: Remote location and
access challenges - **Population Characteristics**: Indigenous
communities, rural settlements, urban poor

------------------------------------------------------------------------

## Function Parameters

**Options:**

1.  **dataset**: `"iema"`

2.  **raw_data**:

    - `TRUE`: Data in original format from IEMA
    - `FALSE`: Cleaned and standardized version

3.  **language**:

    - `"pt"`: Portuguese language
    - `"eng"`: English language

------------------------------------------------------------------------

## Data Limitations

Since this dataset captures a single year (2018), it represents a
snapshot rather than a time series. The cross-sectional nature means: -
**No Trend Analysis**: Cannot track changes over time without merging
with other sources - **Temporal Stability**: Conditions may have changed
since 2018 - **Recent Updates**: Users may need to contact IEMA for more
recent data

------------------------------------------------------------------------

## Examples

``` r
# download treated IEMA energy access data
data <- load_iema(
  raw_data = FALSE,
  language = "eng"
)
```

🔴 This function uses the `googledrive` package to download data. In
case of authentication errors, see [googledrive](#googledrive).

## Population

## Overview

Population dataset provides Brazil’s official population statistics from
[IBGE](https://www.ibge.gov.br/) (Brazilian Institute of Geography and
Statistics). This dataset includes:

- **Population estimates**: Official projections and estimates for
  non-census years
- **Census data**: Actual population counts from the 2007 population
  count and the 2010 and 2022 censuses
- **Time coverage**: Data from 2001 to 2026, except 2023 (IBGE published
  no estimate for it)
- **Geographic detail**: Available at country, state, and municipality
  levels
- **Regular updates**: Annual estimates published by IBGE
- **Demographic foundation**: Base data for per capita calculations and
  demographic analysis

Population data is fundamental to many analyses, providing denominators
for per capita metrics, understanding urbanization patterns, tracking
demographic trends, and supporting policy and development planning.

### Data Source and Methodology

Population data comes from: - **Count and census years (2007, 2010,
2022)**: Actual population enumeration - **Estimation years (2001-2006,
2008-2009, 2011-2021, 2024-2026)**: IBGE official population projections
based on census data and vital statistics - **Methodology**:
Cohort-component methodology considering births, deaths, migration -
**Updates**: Revised annually as new vital statistics data becomes
available

For more information, visit [IBGE Population
Estimates](https://www.ibge.gov.br/en/statistics/social/population/).

------------------------------------------------------------------------

## Available Dataset

### **population**

Official Brazilian population statistics and estimates.

- **Coverage**: All Brazilian municipalities, states, and national level
- **Time period**: 2001 to 2026 (no 2023)
- **Data types**: Count and census results (2007, 2010, 2022) and
  official estimates (other years)
- **Geographic levels**: Country, State, Municipality
- **Use cases**:
  - Calculate per capita indicators for all metrics
  - Track demographic changes and urbanization
  - Assess population concentration
  - Population-weighted aggregations
  - Demographic planning and projections
  - Support for epidemiological and social statistics

------------------------------------------------------------------------

## Important Data Characteristics

### Census Years vs. Estimate Years

| Year Type | Years | Nature |
|----|----|----|
| Count / census | 2007, 2010, 2022 | Actual population count |
| Estimates | 2001-2006, 2008-2009, 2011-2021, 2024-2026 | Official IBGE projections |

Census years provide actual counts; other years are official
projections. In the treated data the resident population of a count or
census year is the column `population_v93`, and an estimate is
`estimated_population_v9324` (`populacao_residente_v93` and
`populacao_residente_estimada_v9324` with `language = "pt"`), so a
series that crosses both kinds of year has one of the two empty in each
row.

### Population Definition

- **Resident population**: People living in a given area as of the
  reference date
- **Includes**: Brazilian citizens and legal residents
- **Reference date**: July 1 for most estimate years, September 1 for
  2010 census

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Only one dataset is available:

``` r
dataset = "population"  # Population statistics
```

### 2. **raw_data**

Controls whether to download original or processed data.

- `TRUE`: Returns raw IBGE data format
- `FALSE`: Returns treated data with English variable names and
  standardized format

``` r
raw_data = FALSE  # logical
```

### 3. **geo_level**

Specifies geographic aggregation level.

- `"country"`: National total
- `"state"`: State-level population (27 units)
- `"municipality"`: All 5,570+ municipalities

``` r
geo_level = "municipality"  # character string
```

### 4. **time_period**

Specifies which year(s) to download.

**Available years**: 2001-2006, 2007 (count), 2008-2009, 2010 (census),
2011-2021, 2022 (census), 2024-2026 (there is no 2023)

``` r
time_period = 2020              # single year
time_period = c(2010, 2020)     # specific years (includes 2010 census)
time_period = 2010:2020         # range of years
```

### 5. **language**

Output language for variable names.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Examples

### Example 1: Population by state for a single year

``` r
# download treated population data at the state level for 2021
pop_2021 <- load_population(
  dataset = "population",
  raw_data = FALSE,
  geo_level = "state",
  time_period = 2021,
  language = "eng"
)
```

### Example 2: Population by state over time

``` r
# download treated population data at the state level for 2010 to 2021
pop_series <- load_population(
  dataset = "population",
  raw_data = FALSE,
  geo_level = "state",
  time_period = 2010:2021,
  language = "eng"
)
```

### Example 3: Population by municipality

``` r
# download treated population data at the municipality level for 2020
pop_munic <- load_population(
  dataset = "population",
  raw_data = FALSE,
  geo_level = "municipality",
  time_period = 2020,
  language = "eng"
)
```

## Data Notes

### Data Structure

Each record contains: - Geographic identifier (state or municipality
name/code) - Year - Population count

Simple and straightforward structure, useful as base for other
calculations.

### Census vs. Estimate Quality

- **Count and census years (2007, 2010, 2022)**: High quality, actual
  counts
- **Estimate years**: Official IBGE projections based on demographic
  models
- **Estimates are less certain**: Especially for small geographic areas

### Municipal Variations

- **Not all municipalities equally reliable**: Very small municipalities
  may have estimation uncertainty
- **Boundary changes**: Municipalities occasionally merged or divided;
  affects time comparisons
- **Code consistency**: Use IBGE municipal codes (rather than names) for
  accurate merging with other datasets

### Important Limitations

1.  **Estimate years**: Non-census years are projections, not actual
    counts
2.  **Lag in release**: May take time for latest estimates to be
    published
3.  **Revisions**: Estimates revised annually as better vital statistics
    data becomes available
4.  **Boundary changes**: Municipal boundaries changed; affects
    historical comparisons
5.  **Definition**: Includes registered residents; may not match actual
    lived population

------------------------------------------------------------------------

# Economic Data

## COMEX

## Overview

COMEX (Comércio Exterior - Foreign Trade) dataset provides Brazil’s
official international trade statistics extracted from
[Siscomex](https://www.gov.br/produtividade-e-comercio-exterior/pt-br/assuntos/comercio-exterior/estatisticas/),
the Integrated System of Foreign Trade maintained by the Brazilian
government.

This dataset captures:

- **Export data**: Brazilian goods leaving the country, disaggregated by
  municipality and product
- **Import data**: Foreign goods entering Brazil, disaggregated by
  municipality and product  
- **Monthly frequency**: High-frequency trade data for detailed temporal
  analysis
- **Product classification**: Detailed product codes and descriptions
- **Geographic coverage**: Trade flows identified by Brazilian
  municipality
- **Long historical coverage**: Available from 1989 onwards

COMEX is the primary official source for Brazil’s international trade
statistics, widely used for trade policy analysis, business
intelligence, academic research, and economic monitoring.

### Data Source and Coverage

COMEX data comes from: - Official records from Siscomex (Brazil’s
foreign trade system) - Mandatory declarations by exporters and
importers - Updated monthly with current month data - Historical data
from 1989 onwards

**Important note on nomenclature**: From 1989 to 1996, Brazil used a
different system of product nomenclature (NBLC - Nomenclatura Brasileira
de Mercadorias). All conversions to the current nomenclature system are
available and the package handles this transparently.

For more information, visit the [Brazilian Ministry of Productivity,
Employment and Foreign
Trade](https://www.gov.br/produtividade-e-comercio-exterior/).

------------------------------------------------------------------------

## Available Datasets

### **1. export_mun (Exports by Municipality)**

Export data disaggregated at the municipality level.

- **Coverage**: All Brazilian municipalities engaged in international
  trade
- **Frequency**: Monthly
- **Time period**: 1989 onwards
- **Key variables**: Export value (USD), quantity, product code,
  municipality, date
- **Use cases**:
  - Identify which municipalities are export hubs
  - Analyze export diversification by region
  - Track geographic shifts in export capacity
  - Municipal-level trade policy impact assessment

### **2. import_mun (Imports by Municipality)**

Import data disaggregated at the municipality level.

- **Coverage**: All Brazilian municipalities receiving imports
- **Frequency**: Monthly
- **Time period**: 1989 onwards
- **Key variables**: Import value (USD), quantity, product code,
  municipality, date
- **Use cases**:
  - Understand which regions import specific products
  - Analyze import dependency patterns
  - Track geographic consumption patterns
  - Regional supply chain analysis

### **3. export_prod (Exports by Producer)**

Export data organized by producer/exporter and product.

- **Coverage**: All registered exporters in Brazil
- **Frequency**: Monthly
- **Time period**: 1989 onwards
- **Key variables**: Export value (USD), quantity, product code,
  exporter code, date
- **Use cases**:
  - Firm-level export analysis
  - Identify major exporters and their product mix
  - Export concentration analysis
  - Exporter persistence and dynamics

### **4. import_prod (Imports by Producer)**

Import data organized by importer/distributor and product.

- **Coverage**: All registered importers in Brazil
- **Frequency**: Monthly
- **Time period**: 1989 onwards
- **Key variables**: Import value (USD), quantity, product code,
  importer code, date
- **Use cases**:
  - Firm-level import behavior
  - Supply chain relationships
  - Importer concentration analysis
  - International sourcing patterns

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Selects which trade dataset to download.

``` r
dataset = "export_mun"   # exports by municipality
dataset = "import_mun"   # imports by municipality
dataset = "export_prod"  # exports by producer/exporter
dataset = "import_prod"  # imports by producer/importer
```

### 2. **raw_data**

Controls whether to download the original data or the processed/cleaned
version.

- `TRUE`: Returns raw data exactly as published by Siscomex
- `FALSE`: Returns treated data with standardized formatting, English
  variable names, and cleaned values

``` r
raw_data = FALSE  # logical
```

### 3. **time_period**

Specifies which year(s) to download. Available from 1989 onwards.

``` r
time_period = 2020              # single year
time_period = c(2018, 2020)     # specific years
time_period = 2015:2020         # range of years
```

**Note**: Monthly data means each year can be quite large. Consider
downloading specific years or ranges to manage file size.

### 4. **language**

Output language for variable names and documentation.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Examples

``` r
# download treated exports data by municipality from 2020 to 2021
data <- load_br_trade(
  dataset = "export_mun",
  raw_data = FALSE,
  time_period = 2020:2021,
  language = "eng"
)

# download treated imports data by municipality from 2020 to 2021
data <- load_br_trade(
  dataset = "import_mun",
  raw_data = FALSE,
  time_period = 2020:2021,
  language = "eng"
)
```

## Data Notes

### Raw vs. Treated Data

- **Raw data** (`raw_data = TRUE`): Original Siscomex format,
  potentially with inconsistencies and naming conventions from different
  time periods
- **Treated data** (`raw_data = FALSE`): Standardized with English
  variable names, consistent units (USD for values), and cleaned
  formatting

### Product Classification

- **1989-1996**: Uses NBLC (Nomenclatura Brasileira de Mercadorias) -
  conversions are handled transparently
- **1997 onwards**: Uses HS (Harmonized System) classification aligned
  with international standards
- Product codes enable comparison with international trade databases

### Data Characteristics

1.  **Monthly frequency**: Data is reported monthly; aggregation to
    annual or quarterly is straightforward
2.  **Producer vs. Municipality**:
    - Municipality data groups trade by geographic origin/destination
    - Producer data groups by firm/exporter-importer code
    - Use municipality for regional analysis, producer for firm analysis
3.  **Missing data**: Some small trade flows may not be reported
4.  **Currency**: All values in USD

### Nomenclature Conversion

When using data spanning 1989-1996 to 1997 onwards, be aware: - Product
categories may differ between nomenclature systems - Conversions are
available but not always 1:1 - Compare very old with recent data with
caution

## BACI

## Overview

BACI (Base pour l’Analyse du Commerce International) is a comprehensive
database of bilateral trade flows developed by
[CEPII](https://www.cepii.fr/CEPII/en/bdd_modele/bdd_modele_item.asp?id=37)
(Centre d’Études Prospectives et d’Informations Internationales), a
leading French research center on international trade.

This dataset provides:

- **Bilateral trade data**: Export and import flows between country
  pairs
- **Product-level detail**: Over 5,000 distinct products classified by
  the Harmonized System (HS)
- **Global coverage**: More than 200 countries and territories
- **Historical depth**: Data spanning multiple decades of international
  commerce
- **Quality assurance**: Reconciliation of mirror flows (exports
  reported by one country matched with imports reported by trading
  partner)

The BACI dataset is widely used in academic research, policy analysis,
and international trade studies due to its comprehensive coverage and
quality control procedures.

### Data Source and Methodology

BACI is constructed from UN Comtrade data with significant processing: -
Reconciliation of discrepancies between reported imports and exports -
Imputation of missing values using econometric techniques -
Classification using the Harmonized System (HS) nomenclature - All
values converted to USD for comparability

For detailed methodological information, visit the [CEPII BACI
documentation](https://www.cepii.fr/CEPII/en/bdd_modele/bdd_modele_item.asp?id=37).

------------------------------------------------------------------------

## Available Dataset

### **HS92 (Harmonized System 1992)**

The HS92 classification provides trade data organized under the 1992
version of the Harmonized System nomenclature.

- **Coverage**: Bilateral trade flows for 5,000+ products (HS 6-digit
  level)
- **Countries**: 200+ countries and territories
- **Time period**: 1995-2024 (current release version `202601`)
- **Variables**: Trade value (USD), quantity (where available),
  exporter, importer, product code
- **Use cases**:
  - Analyzing trade specialization and comparative advantage
  - Studying trade relationships between countries
  - Product-level trade analysis
  - Research on globalization and supply chains

------------------------------------------------------------------------

## Important Information About Downloads

### Download Size and Time

**Important**: The BACI dataset is very large. All data is packaged in a
single compressed file on the CEPII server. **Even if you only need data
for specific years, the entire dataset must be downloaded first, then
processed locally.**

- **Typical download size**: 500+ MB (compressed)
- **Uncompressed size**: Several GB
- **Download time**: Can take 30-60+ minutes depending on internet
  connection
- **Processing time**: Additional time required after download for
  extraction and filtering

**Recommendation**: Plan your download during off-peak hours or use a
stable, high-speed connection.

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Currently only one dataset is available:

``` r
dataset = "HS92"  # Harmonized System 1992 classification
```

### 2. **raw_data**

Controls whether to download the original data or the processed/cleaned
version.

- `TRUE`: Returns raw CEPII data with original formatting and column
  names
- `FALSE`: Returns treated data with standardized English variable names
  and cleaned formatting

``` r
raw_data = FALSE  # logical
```

### 3. **time_period**

Specifies which year(s) to download. You can request single or multiple
years.

- **Available**: 1995-2024 (current release; widens as CEPII publishes
  new years)
- **Note**: Specifying years helps with filtering but still requires
  downloading the full dataset

``` r
time_period = 2016              # single year
time_period = c(2010, 2015)     # multiple specific years
time_period = 2010:2020         # range (will select available years)
```

### 4. **language**

Output language for variable names and documentation.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

------------------------------------------------------------------------

## Examples

``` r
# download treated trade data for 2016 (HS92 classification)
# Warning: large download, may take a long time
trade_2016 <- load_baci(
  dataset = "HS92",
  raw_data = FALSE,
  time_period = 2016,
  language = "eng"
)
```

## Data Notes

### Raw vs. Treated Data

- **Raw data** (`raw_data = TRUE`): CEPII’s original format with
  variable codes and potentially non-standard naming
- **Treated data** (`raw_data = FALSE`): Standardized with English
  variable names, consistent column formatting, and ready for immediate
  analysis

### Data Structure

Each row typically represents a trade flow with: - **Exporter**: Country
code (ISO 3-letter code) - **Importer**: Country code (ISO 3-letter
code) - **Year**: Calendar year of the trade flow - **Product code**: HS
6-digit classification - **Product name**: Description of the product -
**Value**: Trade value in USD - **Quantity**: Physical quantity (where
available)

### Country and Product Coverage

- Coverage spans 1995-2024 in the current release; some countries have
  gaps in earlier years
- HS 6-digit codes ensure consistency with international standards
- Product classifications may change over time as the HS is updated
- `load_baci()` internally downloads a companion Brazilian COMEX
  product-code dictionary (`NCM_SH.csv`) to translate HS codes to
  product names in Portuguese.

### Quality Notes

- BACI reconciles mirror flows to improve data quality
- Missing values may occur for certain country-product-year combinations
- Some countries report data more frequently/accurately than others
- Small trade flows may have been imputed or estimated

------------------------------------------------------------------------

## PIB-Munic

## Overview

PIBMUNIC (Produto Interno Bruto por Município - Gross Domestic Product
by Municipality) is Brazil’s official municipal-level GDP data produced
by [IBGE](https://www.ibge.gov.br/). This dataset provides:

- **Gross Domestic Product (GDP)**: Total economic output at current
  market prices
- **Value Added**: Gross value added by economic activity
- **Taxes and Subsidies**: Net taxes on products
- **Sectoral breakdown**: GDP disaggregated by economic sectors
  (agriculture, industry, services)
- **Municipal coverage**: All Brazilian municipalities
- **Long time series**: Historical data spanning multiple decades
- **Multi-level aggregation**: Available at country, state, and
  municipality levels

PIBMUNIC is essential for understanding Brazil’s regional economic
structure, identifying economic disparities, analyzing sectoral
specialization, and assessing economic development across
municipalities.

### Data Source and Methodology

PIBMUNIC data is compiled by IBGE using: - Data from CEMPRE (firm
registry) for employment and output - Production and consumption
surveys - Tax and financial records - Trade and services data - National
accounts framework aligned with international standards

For more information, visit [IBGE National
Accounts](https://www.ibge.gov.br/en/statistics/economic/national-accounts/).

------------------------------------------------------------------------

## Available Dataset

### **pibmunic**

Complete municipal GDP statistics with sectoral detail.

- **Coverage**: All 5,570+ Brazilian municipalities
- **Variables**: GDP at current prices, value added by sector, taxes,
  subsidies
- **Sectors included**: Agriculture, industry, services, public
  administration
- **Measurement**: Brazilian Real (R\$) at current prices
- **Time period**: 2002 to 2023 (see “Data Coverage”: 2022 and 2023 have
  fewer variables)
- **Use cases**:
  - Identify richest and poorest municipalities
  - Analyze regional economic disparities
  - Assess sectoral specialization (agriculture vs. industry
    vs. services)
  - Economic growth analysis by municipality
  - Development planning and policy evaluation
  - Correlate with social/environmental indicators

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Only one dataset is available:

``` r
dataset = "pibmunic"  # Municipal GDP data
```

### 2. **raw_data**

Controls whether to download original or processed data.

- `TRUE`: Returns raw IBGE format
- `FALSE`: Returns treated data with English variable names and
  standardized formatting

``` r
raw_data = FALSE  # logical
```

### 3. **geo_level**

Specifies geographic aggregation level.

- `"country"`: National aggregate
- `"state"`: State-level aggregation
- `"municipality"`: Most detailed level with all municipalities

``` r
geo_level = "municipality"  # character string
```

### 4. **time_period**

Specifies which year(s) to download.

``` r
time_period = 2020              # single year
time_period = c(2015, 2020)     # specific years
time_period = 2015:2020         # range of years
```

### 5. **language**

Output language for variable names.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Examples

### Example 1: Municipal GDP for a single year

``` r
# download treated municipal GDP data for 2020
pib_munic <- load_pibmunic(
  dataset = "pibmunic",
  raw_data = FALSE,
  geo_level = "municipality",
  time_period = 2020,
  language = "eng"
)
```

### Example 2: State-level GDP over time

``` r
# download treated state-level GDP data for 2015 to 2020
pib_state <- load_pibmunic(
  dataset = "pibmunic",
  raw_data = FALSE,
  geo_level = "state",
  time_period = 2015:2020,
  language = "eng"
)
```

### Example 3: Country-level GDP in Portuguese

``` r
# download treated country-level GDP data for 2010 to 2020 in Portuguese
pib_br <- load_pibmunic(
  dataset = "pibmunic",
  raw_data = FALSE,
  geo_level = "country",
  time_period = 2010:2020,
  language = "pt"
)
```

## Data Notes

### Variables Structure

Typical variables include: - **gdp**: Gross Domestic Product at current
prices (R\$) - **value_added_agriculture**: Farming and forestry
sector - **value_added_industry**: Manufacturing and construction -
**value_added_services**: Commerce, finance, transport, etc. -
**value_added_public_admin**: Government services - **net_taxes**: Taxes
minus subsidies - Additional detail depends on specific IBGE release

### Current Prices

- All values are in “current prices” (nominal values, not deflated)
- For real (inflation-adjusted) comparisons, you need to apply price
  deflators
- Comparisons across years should account for inflation

### Data Coverage

- **All municipalities**: Includes all 5,570+ Brazilian municipalities
- **Time lag**: Data typically released 2+ years after reference year
- **2022 and 2023 have fewer variables**: as of 2026-10-30, IBGE’s table
  has, for these two years, only GDP at current prices and its shares in
  the GDP of larger areas (Brazil, region, state, meso- and
  micro-region). Taxes and value added, in total and by activity, and
  their shares stop at 2021. With `time_period = 2022:2023` the result
  has only those columns; with a range that also includes earlier years
  the other columns are `NA` for 2022 and 2023
- **Revisions**: IBGE periodically revises historical data

### Important Limitations

1.  **Current prices**: Values not adjusted for inflation
2.  **Time lag**: Recent years may not be available
3.  **Confidentiality**: Some small municipalities may have aggregated
    data
4.  **Methodological changes**: IBGE occasionally updates national
    accounts methodology
5.  **Municipal boundaries**: Changed in 2021; affects historical
    comparisons

------------------------------------------------------------------------

## CEMPRE

## Overview

Employment, salary and firm data from IBGE’s [Cadastro Central de
Empresas (CEMPRE)](https://sidra.ibge.gov.br/pesquisa/cempre/tabelas).
This comprehensive dataset provides information on companies and other
organizations registered with Brazil’s tax authority (Receita Federal),
including employment levels, wage information, and business
establishment data across Brazilian municipalities and sectors.

The CEMPRE dataset is one of the most detailed sources of firm-level
data in Brazil, covering virtually all formal enterprises and
organizations operating in the country.

## Data Coverage

The CEMPRE dataset includes:

- **Time Period**: Annual data from 2006 to 2024 (IBGE publishes it in
  two tables, see the note below)
- **Geographic Coverage**: All Brazilian states, regions, and
  municipalities
- **Sectoral Detail**: Economic activities classified by CNAE
  (Classificação Nacional de Atividades Econômicas)
- **Variables**: Number of establishments, total employment, average
  salary, payroll totals, and other firm characteristics

**A break between 2021 and 2022.** IBGE publishes CEMPRE in two SIDRA
tables with the same structure: table 6449 for 2006 to 2021, which it
has closed, and table 9418 for 2022 onwards. `load_cempre()` reads each
year from the table that has it, but the two do not join up: Brazil’s
number of companies and other organizations goes from 5.75 million in
2021 to 9.43 million in 2022, and the number of people employed from
55.3 to 62.7 million. A comparison across 2021 and 2022 is a comparison
across two different series.

## Dataset Description

### Key Variables

1.  **Establishment Count**: Number of registered establishments
2.  **Employment**: Total number of employees and average employees per
    establishment
3.  **Wages**: Average salary, total payroll, and wage bill information
4.  **Economic Classification**: CNAE codes for sector identification
5.  **Location**: State, region, and municipality identifiers

### Geographic Aggregation Levels

The data is available at three different aggregation levels: - **Country
Level**: Aggregate statistics for all of Brazil - **State Level**: Data
aggregated by state (27 units) - **Municipality Level**: Data
disaggregated to municipality level (5,570+ municipalities)

### Sectoral Detail

Data can be retrieved with sector disaggregation or aggregate form: -
**Sectoral Disaggregation**: Detailed breakdown by CNAE 2.0 (main
divisions and subdivisions) - **Aggregate**: Total across all sectors

------------------------------------------------------------------------

## Function Parameters

**Options:**

1.  **dataset**: `"cempre"`

2.  **raw_data**:

    - `TRUE`: Returns the data in its original format from IBGE
    - `FALSE`: Returns cleaned and standardized data

3.  **geo_level**:

    - `"country"`: National aggregate
    - `"state"`: Aggregated by state
    - `"municipality"`: Disaggregated to municipality level (detailed
      results)

4.  **time_period**: Specifies the years for which data will be
    downloaded (e.g., `2010:2020` for 2010 through 2020)

5.  **language**:

    - `"pt"`: Portuguese language (variable names and labels)
    - `"eng"`: English language

6.  **sectors**:

    - `TRUE`: Data is returned separated and disaggregated by economic
      sector (CNAE)
    - `FALSE`: Data is aggregated across all sectors

------------------------------------------------------------------------

## Examples

``` r
# download raw data at the country level from 2008 to 2010
data <- load_cempre(
  raw_data = TRUE,
  geo_level = "country",
  time_period = 2008:2010,
  language = "eng"
)

# download treated state-level data split by sector in portuguese
data <- load_cempre(
  raw_data = FALSE,
  geo_level = "state",
  time_period = 2008:2010,
  language = "pt",
  sectors = TRUE
)
```

## PAM

[Municipal Agricultural
Production](https://www.ibge.gov.br/en/statistics/economic/agriculture-forestry-and-fishing/16773-municipal-agricultural-production-temporary-and-permanent-crops.html?=&t=o-que-e)
(PAM, in Portuguese) is a nationwide annual survey conducted by IBGE
(Brazilian Institute of Geography and Statistics) which provides
information on agricultural products, such as quantity produced, area
planted and harvested, average quantity of output and monetary value of
such output. The products are divided in permanent and temporary farmed
land, as well as dedicated surveys to the four products that yield
multiple harvests a year (beans, potato, peanut and corn), which all sum
to a total survey of 64 agricultural products (31 of temporary tillage
and 33 of permanent tillage). Output, however, is only included in the
dataset if the planted area occupies over 1 acre or if output exceeds
one tonne.

Permanent farming is characterized by a cycle of long duration, whose
harvests may be done multiple times across the years without the need of
planting seeds again. Temporary farming, on the other hand, consists of
cycles of short and medium duration, which after harvesting require
planting seeds again.

The data also has multiple aggregation levels, such as nationwide, by
region, mesoregion and microregion, as well as state and municipality.

The data available has a yearly frequency and is available from 1974 to
the present, with the exception of the four multiple-harvest products,
which are only available from 2003. More information can be found on
[this
link](https://www.ibge.gov.br/estatisticas/economicas/agricultura-e-pecuaria/9117-producao-agricola-municipal-culturas-temporarias-e-permanentes.html#:~:text=A%20pesquisa%20Produ%C3%A7%C3%A3o%20Agr%C3%ADcola%20Municipal,s%C3%A3o%20da%20cesta%20b%C3%A1sica%20do)
(only in Portuguese).

------------------------------------------------------------------------

**Options:**

1.  **dataset**: See tables below

2.  **raw_data**: there are two options:

    - `TRUE`: if you want the data as it is originally.
    - `FALSE`: if you want the treated version of the data.

3.  **geo_level**: `"country"`, `"region"`, `"state"`, or
    `"municipality"`

4.  **time_period**: picks the years for which the data will be
    downloaded

5.  **language**: you can choose between Portuguese `("pt")` and English
    `("eng")`

------------------------------------------------------------------------

The datasets supported are shown in the tables below, made up of both
the original databases and their narrower subsets. Note that downloading
only specific crops is considerably faster.

<details>

<summary>

Full datasets provided by IBGE:
</summary>

| dataset         |
|:----------------|
| all_crops       |
| temporary_crops |
| permanent_crops |
| corn            |
| potato          |
| peanut          |
| beans           |

</details>

<details>

<summary>

Datasets generated from Temporary Crops:
</summary>

| dataset | Name (pt) | Name (eng) |
|:---|:--:|:--:|
| total_temporary | Total | Total |
| abacaxi | Abacaxi | Pineapple |
| alfafa | Alfafa Fenada | Alfafa Fenada |
| alho | Alho | Garlic |
| algodao_herbaceo | Algodao Herbaceo (em Caroco) | Herbaceous Cotton (in Caroco) |
| amendoim_temporary | Amendoim (em Casca) | Peanuts (in Shell) |
| arroz | Arroz (em Casca) | Rice (in husk) |
| aveia | Aveia (em Grao) | Oats (in grain) |
| batata_doce | Batata Doce | Sweet potato |
| batata_inglesa | Batata Inglesa | English potato |
| cana_de_acucar | Cana de Acucar | Sugar cane |
| cana_para_forragem | Cana para Forragem | Forage cane |
| castor_bean | Mamona (Baga) | Castor bean (Berry) |
| cebola | Cebola | Onion |
| cevada | Cevada (em Grao) | Barley (in Grain) |
| ervilha | Ervilha (em Grao) | Pea (in Grain) |
| fava | Fava (em Grao) | Broad Bean (in Grain) |
| feijao_temporary | Feijao (em Grao) | Beans (in Grain) |
| fumo | Fumo (em Folha) | Smoke (in Sheet) |
| girassol_sementes | Girassol (em Grao) | Sunflower (in Grain) |
| juta_fibra | Juta (Fibra) | Jute (Fiber) |
| linho_sementes | Linho (Semente) | Linen (Seed) |
| malva_fibra | Malva (Fibra) | Malva (Fiber) |
| mandioca | Mandioca | Cassava |
| melancia | Melancia | watermelon |
| melao | Melao | Melon |
| milho_temporary | Milho (em Grao) | corn (in grain) |
| rami_fibra | Rami (Fibra) | Ramie (Fiber) |
| rye | Centeio (em Grao) | Rye (in grain) |
| soja | Soja (em Grao) | Soybean (in grain) |
| sorgo | Sorgo (em Grao) | Sorghum (in Grain) |
| tomate | Tomate | Tomato |
| trigo | Trigo (em Grao) | Wheat in grain) |
| triticale | Triticale (em Grao) | Triticale (in grain) |

</details>

<details>

<summary>

Datasets generated from Permanent Crops:
</summary>

| dataset | Name (pt) | Name (eng) |
|:---|:--:|:--:|
| acai | Acai | Acai |
| annatto_seeds | Urucum (Semente) | Annatto (Seed) |
| apple | Maca | Apple |
| avocado | Abacate | Avocado |
| banana | Banana (Cacho) | Banana (Bunch) |
| black_pepper | Pimenta do Reino | Black pepper |
| cashew | Caju | Cashew |
| cashew_nut | Castanha de Caju | Cashew Nuts |
| cocoa_beans | Cacau (em Amendoa) | Cocoa (in Almonds) |
| coffee_arabica | Cafe (em Grao) Arabica | Cafe (in Grao) Arabica |
| coffee_canephora | Cafe (em Grao) Canephora | Cafe (in Grain) Canephora |
| coffee_total | Cafe (em Grao) Total | Coffee (in Grain) Total |
| coconut | Coco da Baia | Coconut |
| coconut_bunch | Dende (Cacho de Coco) | Coconut Bunch |
| cotton_arboreo | Algodao Arboreo (em Caroco) | Arboreo cotton (in Caroco) |
| fig | Figo | Fig |
| grape | Uva | Grape |
| guarana_seeds | Guarana (Semente) | Guarana (Seed) |
| guava | Goiaba | Guava |
| heart_of_palm | Palmito | Palm heart |
| india_tea | Cha da India (Folha Verde) | India Tea (Leaf) |
| khaki | Caqui | Khaki |
| lemon | Limao | Lemon |
| mango | Manga | Mango |
| papaya | Mamao | Papaya |
| passion_fruit | Maracuja | Passion fruit |
| peach | Pessego | Peach |
| pear | Pera | Pear |
| permanent_total | Total | Total |
| quince | Marmelo | Quince |
| rubber_coagulated_latex | Borracha (Latex Coagulado) | Rubber (Coagulated Latex) |
| rubber_liquid_latex | Borracha (Latex Liquido) | Rubber (Liquid Latex) |
| sisal_or_agave | Sisal ou Agave (Fibra) | Sisal or Agave (Fiber) |
| tangerine | Tangerina | Tangerine |
| tung | Tungue (Fruto Seco) | Tung (Dry Fruit) |
| walnut | Noz (Fruto Seco) | Walnut (Dry Fruit) |
| yerba_mate | Erva Mate (Folha Verde) | Mate Herb (Leaf) |

</details>

**Examples:**

``` r
# download treated data at the state level from 2010 to 2011 for all crops
data <- load_pam(
  dataset = "all_crops",
  raw_data = FALSE,
  geo_level = "state",
  time_period = 2010:2011,
  language = "eng"
)
```

## PEVS

## Overview

PEVS (Produção da Silvicultura e da Extração Vegetal - Silviculture and
Forestry Extraction Production) is a comprehensive annual survey
conducted by [IBGE](https://www.ibge.gov.br/) that collects data on
forestry and related activities in Brazil.

This dataset provides:

- **Native forest extraction**: Data on harvesting of native plant
  resources from natural forests
- **Planted forest production**: Information on timber and other
  products from managed forest plantations
- **Silviculture activities**: Forest management, afforestation, and
  reforestation data
- **Production volumes and values**: Both physical quantities and
  economic values
- **Harvested areas**: Land area from which extraction or harvest
  occurred
- **Forest crop areas**: Total existing areas of forest crops
  (silviculture)
- **Multi-level geographic data**: Available at country, regional,
  state, and municipality levels
- **Long historical coverage**: Annual data from 1986 onwards

PEVS is Brazil’s primary source for forestry production statistics,
important for understanding the timber industry, forest management
practices, and sustainable use of forest resources.

### Data Source and Coverage

PEVS data comes from: - Direct surveys of forestry companies and
producers - Administrative records from forestry operations - Compiled
and validated by IBGE’s agriculture statistics division - Annual release
with data for previous year - Covers both industrial and
subsistence-level forestry activities

For more information, visit [IBGE Agriculture
Statistics](https://www.ibge.gov.br/en/statistics/economic/agriculture-forestry/).

------------------------------------------------------------------------

## Available Datasets

### **1. pevs_forest_crops**

Production data from forest crop plantations (timber and non-timber
products).

- **Coverage**: All Brazilian forest crops and related products
- **Time period**: 1986 to 2025
- **Geographic levels**: Country, Region, State, Municipality
- **Key variables**: Quantity produced, value of production, by product
  type
- **Products included**: Eucalyptus, pine, other timber species,
  charcoal, resins, turpentine, cork
- **Use cases**:
  - Analyze timber production by region and species
  - Track forest product market values
  - Identify regional forestry specialization
  - Assess economic contribution of forest crops
  - Monitor charcoal and other non-timber forest products

### **2. pevs_silviculture**

Data on silviculture activities including afforestation, reforestation,
and forest management.

- **Coverage**: All silviculture operations across Brazil
- **Time period**: 1986 to 2025
- **Geographic levels**: Country, Region, State, Municipality
- **Key variables**: Quantity and value of silviculture products, area
  under management
- **Activities tracked**: Timber production, forest management,
  conservation activities
- **Use cases**:
  - Track silviculture expansion and development
  - Analyze productivity of managed forests
  - Regional specialization in forest management
  - Economic analysis of forest-based industries
  - Environmental and conservation-oriented forestry

### **3. pevs_silviculture_area**

Total existing area used for silviculture operations, disaggregated by
forest species.

- **Coverage**: All silviculture land areas in Brazil
- **Time period**: 2013 to 2025 (limited historical coverage)
- **Geographic levels**: Country, Region, State, Municipality
- **Key variables**: Total area by species (hectares), area by type of
  forest operation
- **Species tracked**: Eucalyptus, pine, acacia, other species
- **Measurement**: Area as of December 31st of each year
- **Use cases**:
  - Monitor forest plantation expansion
  - Track species-specific area trends
  - Land use change analysis
  - Assessment of silviculture infrastructure
  - Regional forest resource assessment
  - Support for long-term forest management planning

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Selects which forestry dataset to download.

``` r
dataset = "pevs_forest_crops"       # Forest crop production (1986-2025)
dataset = "pevs_silviculture"       # Silviculture production (1986-2025)
dataset = "pevs_silviculture_area"  # Silviculture land area (2013-2025)
```

### 2. **raw_data**

Controls whether to download original or processed data.

- `TRUE`: Returns raw IBGE data with original Portuguese variable names
- `FALSE`: Returns treated data with English variable names,
  standardized units, and cleaned formatting

``` r
raw_data = FALSE  # logical
```

### 3. **geo_level**

Specifies the geographic aggregation level.

- `"country"`: National aggregate
- `"region"`: Brazilian geographic regions (North, Northeast,
  Center-West, Southeast, South)
- `"state"`: State-level data (27 units)
- `"municipality"`: Most granular level with 5,570+ municipalities

``` r
geo_level = "state"  # character string
```

### 4. **time_period**

Defines which year(s) to download.

**Important: Dataset-specific availability:**

| Dataset                  | Available Years |
|--------------------------|-----------------|
| `pevs_forest_crops`      | 1986-2025       |
| `pevs_silviculture`      | 1986-2025       |
| `pevs_silviculture_area` | 2013-2025       |

For 2025 IBGE reports products it did not report before (as of
2026-10-31: ten more fruits, nuts and oilseeds in `pevs_forest_crops`,
and, in the two silviculture datasets, the species acacia negra, cedro
australiano, mogno africano and teca, apart from “other species”), so
those years have columns the earlier years do not.

``` r
time_period = 2019              # single year
time_period = c(2010, 2015)     # specific years
time_period = 2010:2019         # range of years
```

### 5. **language**

Output language for variable names.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Examples

### Example 1: Forest crop production by state

``` r
# download treated forest crops data at the state level for 2019
forest_crops <- load_pevs(
  dataset = "pevs_forest_crops",
  raw_data = FALSE,
  geo_level = "state",
  time_period = 2019,
  language = "eng"
)
```

### Example 2: Silviculture area by state over time

``` r
# download treated silviculture area data at the state level for 2013 to 2019
silvi_area <- load_pevs(
  dataset = "pevs_silviculture_area",
  raw_data = FALSE,
  geo_level = "state",
  time_period = 2013:2019,
  language = "eng"
)
```

### Example 3: Silviculture production by region

``` r
# download treated silviculture production data at the region level for 2019
silvi_prod <- load_pevs(
  dataset = "pevs_silviculture",
  raw_data = FALSE,
  geo_level = "region",
  time_period = 2019,
  language = "eng"
)
```

## Data Notes

### Data Structure

Each row typically represents: - A geographic unit (country, region,
state, or municipality) - A specific year - A product type or forest
species - Quantity produced (in appropriate units: cubic meters, tons,
etc.) - Value of production (in currency units)

### Product Categories

Forest crops include: - **Timber species**: Eucalyptus, pine, other
timber - **Non-timber products**: Charcoal, resins, turpentine, cork,
bark - **Other forest products**: Tannin, rosin, pulpwood

Exact categories vary by dataset and year.

### Raw vs. Treated Data

- **Raw data** (`raw_data = TRUE`): IBGE original format, Portuguese
  variable names
- **Treated data** (`raw_data = FALSE`): English names, standardized
  units, cleaned formatting

### Important Limitations

1.  **Data collection changes**: Survey methodology may evolve over time
2.  **Area vs. production**: Area data only available from 2013; earlier
    years have production data only
3.  **Municipality data sparse**: Many small municipalities may have
    zero or no reported data
4.  **Seasonal nature**: Some products are seasonal; annual aggregates
    smooth out variation
5.  **Informal forestry**: May undercount small-scale or informal
    forestry operations

### Units of Measurement

- **Area**: Hectares (ha)
- **Quantity**: Varies by product (cubic meters for timber, tons for
  charcoal, etc.)
- **Value**: Brazilian Real (R\$) at current prices

------------------------------------------------------------------------

## PPM

## Overview

PPM (Pesquisa da Pecuária Municipal - Municipal Livestock Survey) is
Brazil’s comprehensive annual survey of livestock activities conducted
by [IBGE](https://www.ibge.gov.br/). This dataset provides:

- **Livestock inventories**: Number of animals by species (cattle, pigs,
  poultry, sheep, horses, etc.)
- **Animal products**: Production volumes and values of milk, eggs,
  honey, wool, and other animal-origin products
- **Dairy farming**: Specialized data on milked cows, geographic
  distribution, productivity
- **Aquaculture**: Fish farming, shrimp farming, and mollusk farming
  activities
- **Sheep specialization**: Detailed shearing and wool production data
- **Multi-level geographic detail**: Country, region, state, and
  municipality levels
- **Long historical series**: Available from 1974 onwards
- **Economic value**: Both production quantities and market values

PPM is the primary data source for understanding Brazil’s livestock
sector, which is economically significant and globally important for
beef, poultry, and dairy exports.

### Data Source and Methodology

PPM data is compiled from: - Direct surveys of livestock producers -
Agricultural censuses and administrative records - Municipal agriculture
secretariats - Processed and validated by IBGE - Annual release with
data for reference year

For more information, visit [IBGE Livestock
Statistics](https://www.ibge.gov.br/en/statistics/economic/agriculture-forestry/).

------------------------------------------------------------------------

## Available Datasets

### **1. ppm_livestock_inventory**

Total livestock herds disaggregated by animal species.

- **Coverage**: All livestock species across all Brazilian
  municipalities
- **Time period**: 1974 onwards
- **Geographic levels**: Country, Region, State, Municipality
- **Animal species**: Cattle, pigs, chickens, sheep, horses, goats,
  buffalo, others
- **Variables**: Number of animals by species, number of establishments
- **Use cases**:
  - Identify regional livestock specialization
  - Track herd size trends
  - Analyze geographic concentration of livestock
  - Understand animal agriculture structure

### **2. ppm_sheep_farming**

Specialized data on sheep production and wool/fleece harvest.

- **Coverage**: Sheep farming across Brazil
- **Time period**: 1974 onwards
- **Geographic levels**: Country, Region, State, Municipality
- **Variables**: Total sheep, sheared sheep, fleece weight, wool
  production
- **Use cases**:
  - Analyze wool production and sheep farming specialization
  - Track shearing practices and yields
  - Regional wool industry assessment

### **3. ppm_animal_origin_production**

Production of animal-based products (milk, eggs, honey, wool, etc.).

- **Coverage**: All animal product production activities
- **Time period**: 1974 onwards
- **Geographic levels**: Country, Region, State, Municipality
- **Products included**: Cow milk, goat milk, chicken eggs, quail eggs,
  honey, wool, hides, wax
- **Variables**: Quantity produced and value of production
- **Use cases**:
  - Track dairy and egg production
  - Analyze honey and other bee products
  - Economic analysis of animal product sectors

### **4. ppm_cow_farming**

Detailed dairy cow farming data with milking and productivity metrics.

- **Coverage**: Dairy cow operations
- **Time period**: 1974 onwards
- **Geographic levels**: Country, Region, State, Municipality
- **Variables**: Milked cows, milk production volume, productivity
  (liters per cow)
- **Use cases**:
  - Dairy sector analysis
  - Productivity assessment
  - Geographic specialization in dairy
  - Production trend analysis

### **5. ppm_aquaculture**

Aquaculture activities including fish, shrimp, and mollusk farming.

- **Coverage**: All aquaculture operations
- **Time period**: 1974 onwards (though aquaculture data more recent)
- **Geographic levels**: Country, Region, State, Municipality
- **Activities**: Fish farming, shrimp farming, mollusk/oyster farming,
  other aquaculture
- **Variables**: Quantity and value of aquaculture production by type
- **Use cases**:
  - Aquaculture sector analysis
  - Regional aquaculture potential
  - Fish and seafood production trends
  - Emerging aquaculture development

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Selects which livestock/animal production dataset to download.

``` r
dataset = "ppm_livestock_inventory"     # Animal populations by species
dataset = "ppm_sheep_farming"           # Sheep and wool production
dataset = "ppm_animal_origin_production"  # Milk, eggs, honey, wool
dataset = "ppm_cow_farming"             # Dairy cow productivity
dataset = "ppm_aquaculture"             # Fish and aquaculture production
```

### 2. **raw_data**

Controls whether to download original or processed data.

- `TRUE`: Returns raw IBGE format
- `FALSE`: Returns treated data with English variable names and
  standardized units

``` r
raw_data = FALSE  # logical
```

### 3. **geo_level**

Specifies geographic aggregation level.

- `"country"`: National aggregate
- `"region"`: Brazilian geographic regions (5 regions)
- `"state"`: State-level data (27 units)
- `"municipality"`: All 5,570+ municipalities

``` r
geo_level = "state"  # character string
```

### 4. **time_period**

Specifies which year(s) to download.

``` r
time_period = 2020              # single year
time_period = c(2010, 2020)     # specific years
time_period = 2010:2020         # range of years
```

**Note**: All datasets available from 1974 onwards, though aquaculture
more complete from 2000s.

### 5. **language**

Output language for variable names.

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Examples

### Example 1: Livestock inventory by state

``` r
# download treated livestock inventory data at the state level for 2020
livestock <- load_ppm(
  dataset = "ppm_livestock_inventory",
  raw_data = FALSE,
  geo_level = "state",
  time_period = 2020,
  language = "eng"
)
```

### Example 2: Dairy cow farming by state

``` r
# download treated dairy cow data at the state level for 2020
dairy <- load_ppm(
  dataset = "ppm_cow_farming",
  raw_data = FALSE,
  geo_level = "state",
  time_period = 2020,
  language = "eng"
)
```

### Example 3: Animal origin production at the country level

``` r
# download treated animal origin production data at the country level for 2020
animal_products <- load_ppm(
  dataset = "ppm_animal_origin_production",
  raw_data = FALSE,
  geo_level = "country",
  time_period = 2020,
  language = "eng"
)
```

### Example 4: Sheep farming by state

``` r
# download treated sheep farming data at the state level for 2020
sheep <- load_ppm(
  dataset = "ppm_sheep_farming",
  raw_data = FALSE,
  geo_level = "state",
  time_period = 2020,
  language = "eng"
)
```

### Example 5: Aquaculture by state over time

``` r
# download treated aquaculture data at the state level for 2015 to 2020
aquaculture <- load_ppm(
  dataset = "ppm_aquaculture",
  raw_data = FALSE,
  geo_level = "state",
  time_period = 2015:2020,
  language = "eng"
)
```

## Data Notes

### Data Structure

Each record typically contains: - Geographic identifier (state or
municipality) - Year - Animal species or product type - Quantity (number
of animals or production volume) - Value (if applicable) - Number of
establishments

### Units of Measurement

- **Livestock counts**: Number of animals
- **Milk**: Liters
- **Eggs**: Dozens or units (verify in data)
- **Honey**: Kilograms
- **Wool**: Kilograms
- **Aquaculture**: Kilograms or tons

### Raw vs. Treated Data

- **Raw data**: IBGE original format, Portuguese names
- **Treated data**: English variable names, standardized units

### Important Limitations

1.  **Survey-based data**: Subject to sampling and reporting error
2.  **Informal operations**: May undercount small or informal livestock
    operations
3.  **Data lag**: Published with delay; recent years may not be
    available
4.  **Aquaculture newer**: Aquaculture data less complete for very early
    years
5.  **Methodology changes**: Survey methods may evolve; can affect
    comparability

------------------------------------------------------------------------

## SIGMINE

## Overview

SIGMINE (Sistema de Informações Geográficas da Mineração - Mining
Geographic Information System) is Brazil’s official mining registry
maintained by the [National Mining Agency
(ANM)](https://www.gov.br/anm/pt-br), the regulatory body that succeeded
the former National Department of Mineral Production (DNPM).

This dataset provides:

- **Mining processes**: Every mining process registered with the ANM, as
  polygons (some processes have more than one polygon)
- **Process phase**: Where the process stands in the ANM workflow
  (research authorization, mining concession, licensing, among others)
- **Substance and use**: The mineral and the use registered for the
  process
- **Company**: The name registered for the process (active dataset only)
- **Area**: Polygon area, in square meters in the treated data
- **Geographic coverage**: National coverage, including the Legal Amazon
  region

SIGMINE data is critical for understanding Brazil’s mining sector impact
on the environment, economy, and land use, particularly in sensitive
regions like the Amazon.

### Data Source and Information

SIGMINE data comes from: - The open data portal of the ANM
([dadosabertos.anm.gov.br](https://dadosabertos.anm.gov.br/)), as zipped
shapefiles - The function downloads the version available at the time of
the call - Publicly accessible, with no login required

For more information, visit the [National Mining Agency
(ANM)](https://www.gov.br/anm/pt-br) and mining databases.

------------------------------------------------------------------------

## Available Datasets

### **sigmine_active (Active Mining Processes)**

Registry of the mining processes that are active at the ANM, in any
phase.

- **Coverage**: All active processes. This is not limited to mines in
  operation: the largest group is research authorizations (*Autorização
  de Pesquisa*), followed by research and mining requests, licensing,
  and mining concessions.
- **Geographic levels**: National coverage with state and municipality
  identification.
- **Variables**: process, number, year, area, id, phase, last event,
  company, mineral, use, state and process description, plus the polygon
  (see “Data Structure”).
- **Missing values**: Fields registered as “DADO NÃO CADASTRADO” at the
  source (company, mineral, use and state) become `NA` in the treated
  data.

### **sigmine_inactive (Inactive Mining Processes)**

Registry of inactive mining processes across Brazil.

- **Coverage**: Includes all mining processes opened throughout history
  in Brazil that are no longer active.
- **Geographic levels**: National coverage with state and municipality
  identification.
- **Variables**: process, number, year, area, id, process description,
  plus the polygon. The ANM does not publish company, mineral, phase,
  last event or state for inactive processes, so these columns do not
  exist in this dataset.

Possible uses of both datasets:

- Assess mining activity in regions of interest
- Identify mining processes inside conservation areas
- Analyze relationships between mining and deforestation
- Identify overlaps between mining processes and indigenous lands or
  protected areas

------------------------------------------------------------------------

## Function Parameters

### 1. **dataset**

Select the mining registry dataset to download:

- `"sigmine_active"`: Active mining processes
- `"sigmine_inactive"`: Inactive mining processes

``` r
dataset = "sigmine_active"
```

### 2. **raw_data**

Controls whether to download original or processed data.

- `TRUE`: Returns the ANM shapefile as published (an `sf` object). Only
  the column names are cleaned: they stay in Portuguese, and the area
  stays in hectares (`area_ha`). The parameters `geo_level` and
  `language` are ignored.
- `FALSE`: Returns treated data: columns renamed according to
  `language`, area converted from hectares to square meters (`area_m2`)
  and, for `sigmine_active`, “DADO NÃO CADASTRADO” converted to `NA`.

``` r
raw_data = FALSE  # logical
```

### 3. **geo_level**

Geographic level of the treated data (ignored when `raw_data = TRUE`).

- `"state"` (default): One row per polygon, as an `sf` object. There is
  no aggregation and no spatial join; the state is the one reported at
  the source (not available for `sigmine_inactive`).
- `"municipality"`: Each process is intersected with the package’s
  municipal mesh, returning a table with one row per
  process-municipality pair and no geometry. See “How municipality-level
  data is built”.

``` r
geo_level = "state"  # character string
```

### 4. **language**

Output language for variable names (treated data only).

- `"pt"`: Portuguese
- `"eng"`: English

``` r
language = "eng"  # character string
```

------------------------------------------------------------------------

## Data Structure

Treated `sigmine_active`, with `language = "eng"` (the Portuguese name
from the source is in parentheses):

| Variable | Description |
|----|----|
| `process` (`processo`) | Process identifier, as registered by the ANM |
| `number` (`numero`) | Process number |
| `year` (`ano`) | Process year |
| `area_m2` (`area_ha`) | Polygon area in square meters (the source reports hectares) |
| `id` | Identifier in the ANM file |
| `phase` (`fase`) | Phase of the process (e.g. research authorization, mining concession, licensing) |
| `last_event` (`ult_evento`) | Last registered event |
| `company` (`nome`) | Name registered for the process |
| `mineral` (`subs`) | Substance |
| `use` (`uso`) | Registered use |
| `state` (`uf`) | State |
| `process_description` (`ds_processo`) | Process description field from the ANM file |
| `geometry` | Polygon (only at `geo_level = "state"`) |

At the municipality level, `area_m2` is the sum of the source area
values for all polygons of that process. The result also includes
`intersection_area_m2`, the unique area of the process geometry inside
each municipality, and `source_polygon_count`, the number of source
polygons represented by the process row. In Portuguese these added
fields are `area_intersecao_m2` and `numero_poligonais_origem`.

At `geo_level = "municipality"` there is no `geometry`, and the table
adds the municipality, state, and region codes and names
(`municipality_code`, `municipality`, `state_code`, `state`,
`state_name`, `region_code`, `region_name`). Here `state` comes from the
matched municipality. The table has one row per process-municipality
pair.

A process can appear in more than one polygon in the ANM file (in the
October 2026 data, 4,028 of the 261,025 active processes, 1.5%, and
7,447 of the 652,652 inactive ones, 1.1%). At `geo_level = "state"` each
polygon is a row. At `geo_level = "municipality"`, the source area
values across all polygons of a process are summed into `area_m2` and
repeated for each municipality reached. `intersection_area_m2` is a
separate geometric measure: the unique part of the process footprint
inside that municipality. Processes without a positive-area intersection
are retained with missing municipality fields.

Treated `sigmine_inactive`: `process`, `number`, `year`, `area_m2`,
`id`, `process_description` and `geometry`.

------------------------------------------------------------------------

## Examples

### Example 1: Active mining data in portuguese

``` r
# download treated active mining data in portuguese, by state
mining_active <- load_sigmine(
  dataset = "sigmine_active",
  raw_data = FALSE,
  geo_level = "state",
  language = "pt"
)
```

### Example 2: Active mining data in english

``` r
# download treated active mining data in english, by state
mining_eng <- load_sigmine(
  dataset = "sigmine_active",
  raw_data = FALSE,
  geo_level = "state",
  language = "eng"
)
```

### Example 3: Active mining data by municipality

``` r
# one row per process-municipality pair reached by the polygon intersection
mining_munic <- load_sigmine(
  dataset = "sigmine_active",
  raw_data = FALSE,
  geo_level = "municipality",
  language = "eng"
)
```

### Example 4: Inactive mining data

``` r
# inactive (closed) mining processes, by municipality
mining_inactive <- load_sigmine(
  dataset = "sigmine_inactive",
  raw_data = FALSE,
  geo_level = "municipality",
  language = "eng"
)
```

### Example 5: Raw ANM shapefile

``` r
# the shapefile as published by the ANM (columns in portuguese, area in hectares)
mining_raw <- load_sigmine(
  dataset = "sigmine_active",
  raw_data = TRUE
)
```

## Data Notes

### Process phases

The `phase` column of `sigmine_active` follows the ANM workflow. The
most frequent values are research authorization (*Autorização de
Pesquisa*), research request (*Requerimento de Pesquisa*), mining
request (*Requerimento de Lavra*), licensing (*Licenciamento*),
availability (*Disponibilidade*), garimpeiro mining request
(*Requerimento de Lavra Garimpeira*), and mining concession (*Concessão
de Lavra*). A record in this dataset therefore does not mean that a mine
is operating.

### Minerals

The `mineral` column holds the substance as registered by the ANM, as
free text in Portuguese. Use `table(mining_active$mineral)` to see the
values available.

### Data Updates

- The ANM republishes the files periodically
- The function downloads the version available at the time of the call
- Within one R session, a repeated call to the same dataset does not
  download the file again

### Geographic Information

- **Polygons**: Boundaries of the mining processes, in the `geometry`
  column (raw data and `geo_level = "state"`)
- **Several polygons per process**: Some processes appear in more than
  one row, one per polygon, in the raw data and at `geo_level = "state"`
- **Accuracy**: Depends on the quality of the ANM registry

### How municipality-level data is built

SIGMINE is published by the ANM as polygons (some processes have more
than one polygon). For `geo_level = "municipality"`, polygons of the
same process are unioned and crossed against the package’s municipal
mesh, returning **one row per process–municipality pair** (with
`source_area_m2`, `intersection_area_m2`, and `is_sliver`). `area_m2`
sums the ANM source area across the process’s polygons and repeats that
full value on every row (**not additive across municipalities**).

For full details on the spatial overlay methodology, municipal mesh,
equal-area Albers projection, sliver flags, and area columns, see the
[Spatial Overlay
wiki](https://github.com/datazoompuc/datazoom.amazonia/wiki/Spatial-Overlay).

### Important Limitations

1.  **Only registered processes**: Mining without a registered ANM
    process is not included
2.  **Status lags**: The registered phase may lag the real situation of
    the process
3.  **Spatial accuracy**: Boundaries may have uncertain precision
4.  **Definition changes**: Process phases and categories may evolve

------------------------------------------------------------------------

## ANEEL

Loads data from the National Electrical Energy Agency (ANEEL), a
Brazilian independent federal agency linked to the Ministry of Mines and
Energy (MME). ANEEL works to provide favorable conditions for the
Electrical Energy Market to develop with balance and for the benefit of
society.

As for now, there are three different datasets available for download:
Energy Development Budget, Energy Generation, and Energy Enterprises
Distributed.

#### Energy Development Budget

The Energy Development Budget dataset showcases the Energy Development
Account’s (CDE) annual budget expenses. The CDE is designed to promote
the Brazilian energy development and is managed by the Electrical Energy
Commercialization Chamber (CCEE).

In the current implementation, data is available from 2017 to 2024 and
must be downloaded by year. The year argument can be a single year or a
vector of years. The dataset includes the type of expense, its value in
R\$ (Reais), and its share over the total amount of CDE budget expenses
in each year.\*.

\*Note that ‘share_of_total’ values sum to 1 for each year available.

#### Energy Generation

The Energy Generation dataset showcases information about ANEEL’s
Generation Informations System (SIGA). SIGA provides information about
the Brazilian electrical energy generation installed capacity.

The dataset provides information at the individual venture/entity level.
It contains information about the power, source, stage, type of
permission, origin and final fuel with which each venture/entity
operates, as well as other legal, technical and geographical
information.\* Operation start dates contained in the dataset go as far
back as 1908 up to 2021.

The source is ANEEL’s own CKAN Open Data catalogue
(`siga-empreendimentos-geracao.csv`). Power and coordinate columns
(`mda_*`/`num_coord_*`) are automatically converted to numeric values.

\* For more details on each variable, access [ANEEL’s SIGA dataset
page](https://dadosabertos.aneel.gov.br/dataset/siga-sistema-de-informacoes-de-geracao-da-aneel)
and select “Dicionário de dados”.

#### Energy Enterprises

The Energy Enterprises dataset showcases information about distributed
micro and mini generators, covered by the Regulatory Resolution nº
482/2012. The list of projects is classified by variables that make up
their identification, namely: connected distributor, project code,
numerical nucleus of the project code, owner name, production class,
subgroup, name of the owner, number of consumer units that receive
credits, connection date, type of generating unit, source, installed
power, municipality, and federative unit where it is located.

The data is expressed in quantities and installed power in kW
(kilowatt). The quantity corresponds to the number of distributed micro
or mini generators installed in the specified period. The installed
power is defined by the sum of the nominal active electric power of the
generating units.

\* For more details on each variable, access [This
link](https://dadosabertos.aneel.gov.br/dataset/relacao-de-empreendimentos-de-geracao-distribuida)
and select “Dicionário de dados”.

------------------------------------------------------------------------

**Options:**

1.  **dataset**: there are three choices:
    - `"energy_development_budget"`: government spending towards energy
      sources
    - `"energy_generation"`: energy generation by entity/corporation
    - `"energy_enterprises_distributed"`: distributed micro and mini
      generators
2.  **raw_data**: there are two options:
    - `TRUE`: if you want the data as it is originally.
    - `FALSE`: if you want the treated version of the data.
3.  **language**: you can choose between Portuguese `("pt")` and English
    `("eng")`
4.  **year**: only used for “energy_development_budget”. It can be a
    single year or a vector of years from 2017:2024. This argument is
    required for “energy_development_budget” and can be omitted for the
    other datasets.

------------------------------------------------------------------------

**Examples:**

``` r
# download treated data about energy generation
clean_aneel <- load_aneel(
  dataset = "energy_generation",
  raw_data = FALSE
)


# download raw CDE data for one year
budget_aneel_2019 <- load_aneel(
  dataset = "energy_development_budget",
  raw_data = TRUE,
  year = 2019
)

# download raw CDE data for multiple years
budget_aneel_multi <- load_aneel(
  dataset = "energy_development_budget",
  raw_data = TRUE,
  year = c(2020, 2021)
)
```

## EPE

Loads data from the Energy Research Company (EPE), a Brazilian public
company that works closely with the Brazilian Ministry of Mines and
Energy (MME) and other agencies to ensure the sustainable development of
Brazil’s energy infrastructure. EPE’s duty on that mission is to support
MME with quality research and studies in order to aid Brazil’s energy
infrastructure planning.

As for now, there are four different datasets available for download:
Consumer Energy Consumption, Industrial Energy Consumption, the National
Energy Balance, and the State Energy Production Panel. All of them were
obtained from the [EPE
website](https://www.epe.gov.br/sites-pt/publicacoes-dados-abertos/publicacoes/).

#### Consumer Energy Consumption

The Consumer Energy Consumption dataset provides monthly data from 2004
to 2025 about energy consumption and number of consumers. The source
workbook organizes the data by State, Region, or Electric Subsystem, but
this package currently reads only the State and Subsystem levels (see
**geo_level** below); the data is broken down by class of service and
type of consumer.

The available classes are: Residential, Commercial, Industrial, Rural,
and Others. For each observation, the dataset reports the type of
consumer (Captive or Free), total consumption in megawatt-hours (MWh),
and the number of consumers.

When using the Subsystem or Region level, consumer totals are provided
but are not disaggregated for all classes and consumer types.

#### Industrial Energy Consumption

The Industrial Energy Consumption dataset provides monthly data from
2004 to 2025 on energy consumption by industrial sector. Data is
available at the State or Subsystem level. Each observation identifies
the industrial sector responsible for the consumption and the amount
consumed in megawatt-hours (MWh).

#### National Energy Balance

The National Energy Balance is a thorough and extensive research
developed and published by EPE that contains useful data about energy
production, consumption, imports, exports, transformation, and final
use.

The processed dataset provides yearly data from **1970 to 2025**, read
from EPE’s consolidated BEN dashboard table. It covers all Brazilian
energy sources (such as petróleo, gás natural, carvão, eletricidade,
lenha, solar and others) and distinguishes between different types of
energy flow: production, transformation, final consumption, losses, and
adjustments.

The cleaned data is returned in long format, with one row per
combination of year, account, energy source (`fonte`/`source`), and a
`tipo`/`type` column (Fontes de Energia Primária/Secundária/Total).
Account labels are the source’s own wording (for example, “Refinarias de
Petróleo” or “Residencial”). `raw_data = TRUE` returns a single
already-tidy table.

#### State Energy Production Panel

The State Energy Production Panel provides yearly data from **2011 to
2025** on electricity generation by energy source and Brazilian state.
The data is sourced from EPE’s BEN Chapter 8 (Dados Estaduais) and
covers all 27 states, including the Federal District.

Each row corresponds to one state-year combination. The dataset includes
production by source (hydro, wind, solar, nuclear, thermal, sugar cane,
firewood, black liquor, other renewables, steam coal, natural gas, coke
oven gas, fuel oil, diesel, and other non-renewables), total production,
and an indicator of whether the state belongs to the Legal Amazon.

------------------------------------------------------------------------

**Options:**

1.  **dataset**: there are three choices:  
    `"consumer_energy_consumption"`: monthly energy consumption and
    consumers by State, Region or Electric Subsystem  
    `"industrial_energy_consumption"`: monthly industrial energy
    consumption by State or Subsystem  
    `"national_energy_balance"`: yearly energy flow by account and
    energy source  
    `"energy_state_panel"`: yearly energy production by source and state

2.  **raw_data**: there are two options:  
    `TRUE`: if you want the data as it is originally.  
    `FALSE`: if you want the treated version of the data.

3.  **geo_level**: only applies to `"consumer_energy_consumption"` and
    `"industrial_energy_consumption"` datasets. `"state"` `"subsystem"`
    `"region"` is also listed as a supported level by the source, but no
    sheet is currently mapped for it in this package – passing
    `geo_level = "region"` will fail during download rather than at
    parameter validation. Use `"state"` or `"subsystem"`.

4.  **language**: you can choose between Portuguese `("pt")` and English
    `("eng")`

------------------------------------------------------------------------

**Examples:**

``` r
# download treated data about consumer energy consumption at the state level
clean_epe <- load_epe(
  dataset = "consumer_energy_consumption",
  geo_level = "state",
  raw_data = FALSE
)

# download treated data from the National Energy Balance
balance <- load_epe(
  dataset = "national_energy_balance",
  raw_data = FALSE
)

# download treated data on state energy production panel
state_panel <- load_epe(
  dataset = "energy_state_panel",
  raw_data = FALSE,
  language = "eng"
)
```

# Other tools

## Legal Amazon Municipalities

## Overview

The `municipalities` dataset is a foundational reference dataset
included in the datazoom.amazonia package. It contains key information
about all Brazilian municipalities and identifies which are located in
(or overlapping with) the Legal Amazon region.

This dataset includes:

- **Municipality identification**: Official names, codes (IBGE), and
  geographic identifiers
- **Legal Amazon status**: Identifies whether each municipality is in
  the Legal Amazon
- **Geographic information**: State, region, and spatial boundaries
- **Supporting attributes**: Additional useful variables for geographic
  matching and analysis
- **Historical coverage**: Updated to reflect current municipal
  boundaries (2019 onwards)

The municipalities dataset is essential infrastructure for this
package—most package functions that return geographic data match results
to this municipalities reference to enable Legal Amazon filtering and
consistent geographic identification.

### Data Source

The municipalities dataset is compiled from: - **IBGE**: Brazilian
Institute of Geography and Statistics official municipal data - **Legal
Amazon definition**: Based on official Brazilian government definition -
**Spatial boundaries**: IBGE 2019 municipal boundary shapefile -
**Maintained by**: datazoom.amazonia package developers

------------------------------------------------------------------------

## Dataset Structure

The municipalities dataset contains the following information:

### Key Variables

- **code**: IBGE municipal code (unique identifier)
- **name**: Official municipality name
- **state**: Two-letter state abbreviation (e.g., “SP”, “AM”)
- **state_code**: IBGE state code
- **legal_amazon**: TRUE/FALSE indicating Legal Amazon membership
- **region**: Geographic region (North, Northeast, Center-West,
  Southeast, South)
- **geometry**: Spatial polygon (when using full SF object)

### Data Types

- **IBGE codes**: Numeric identifiers used throughout Brazilian
  statistics
- **State abbreviations**: Standard two-letter codes for all 27
  Brazilian states/federal district
- **Region names**: Official Brazilian geographic regions
- **Geographic boundaries**: Available as simple features (SF) objects
  for spatial analysis

------------------------------------------------------------------------

## Accessing the Dataset

### In R Code

``` r
# Load Brazilian municipalities dataset
data <- datazoom.amazonia::municipalities

# Or after loading the package
library(datazoom.amazonia)
data <- municipalities

# View structure
str(municipalities)
head(municipalities)

# Filter for Legal Amazon municipalities only
amazon_municipalities <- municipalities %>%
  filter(legal_amazon == TRUE)
```

### What It Contains

The dataset includes all 5,570+ Brazilian municipalities with: -
Official IBGE identification codes - State and region classification -
Legal Amazon flag for filtering - Spatial geometries for geographic
analysis

------------------------------------------------------------------------

## Common Use Cases

### Use Case 1: Filter Data to Legal Amazon

Many analyses focus specifically on the Legal Amazon region. Use the
municipalities dataset to identify relevant municipalities:

``` r
library(dplyr)
# Load any dataset with municipality information
data <- load_prodes(
  dataset = "deforestation",
  raw_data = FALSE,
  geo_level = "municipality",
  language = "eng"
)

# Filter to Legal Amazon using municipalities reference
amazon_data <- data %>%
  inner_join(
    municipalities %>% 
      filter(legal_amazon == TRUE) %>%
      select(code, name),
    by = c("municipality_code" = "code")
  )
```

### Use Case 2: Partial Amazon Municipalities

**Important**: Some municipalities are only partially within the Legal
Amazon.

For statistics reported at municipality level in this package: -
**Partial Amazon municipalities**: Data is reported for only the
Amazon-included portion - **Identification**: The municipalities dataset
identifies these cases - **Interpretation**: When a municipality is
partially in Amazon, reported statistics reflect the Amazon portion only

``` r
# Identify fully vs. partially included municipalities
full_amazon <- municipalities %>%
  filter(legal_amazon == TRUE & fully_included == TRUE)

partial_amazon <- municipalities %>%
  filter(legal_amazon == TRUE & fully_included == FALSE)

print(paste("Fully in Amazon:", nrow(full_amazon)))
print(paste("Partially in Amazon:", nrow(partial_amazon)))
```

------------------------------------------------------------------------

## Key Characteristics

### Municipal Coverage

- **Total municipalities**: 5,570+ (exact number updated periodically)
- **Geographic coverage**: All Brazilian territory
- **Boundaries**: Based on IBGE 2019 definitions (latest update)
- **Changes**: Municipal boundaries periodically updated (most recent:
  2021)

### Legal Amazon Definition

The Legal Amazon includes: - **States**: All or parts of Acre, Amapá,
Amazonas, Distrito Federal, Goiás, Maranhão, Mato Grosso, Mato Grosso do
Sul, Pará, Rondônia, Roraima, Tocantins - **Municipalities**: 570+
municipalities fully or partially in Legal Amazon - **Definition**:
Based on official Brazilian legislation (Law 8,001/1990)

### Partial Inclusion

Important note on municipality-level data: - **Partial municipalities**:
Some municipalities extend beyond Legal Amazon boundaries - **Data
reporting**: When data is reported at municipality level for partial
municipalities, it reflects **only the Legal Amazon portion** -
**Identification**: This dataset identifies which municipalities are
partial

``` r
# Check for partial municipalities
partial_check <- municipalities %>%
  filter(legal_amazon == TRUE) %>%
  filter(!is.na(amazon_percentage)) %>%
  filter(amazon_percentage < 100)

if (nrow(partial_check) > 0) {
  print("Municipalities partially in Legal Amazon:")
  print(partial_check)
}
```

------------------------------------------------------------------------

## Important Notes

### Boundary Changes

Brazilian municipalities occasionally undergo changes: - **New
municipalities**: Created from existing ones (last major change 2021) -
**Boundary adjustments**: IBGE periodically refines municipal
boundaries - **Historical data**: When comparing very old data with
recent data, be aware municipalities may have been reorganized

### Code Consistency

Always use IBGE municipality codes (not names) when: - Merging multiple
datasets - Doing time-series analysis - Comparing across sources -
Municipality names may change or be ambiguous; codes are unique and
stable

### Spatial Data

The municipalities dataset includes spatial boundaries (when loaded as
SF object): - **Format**: Simple features (SF) polygons - **CRS**: WGS84
(EPSG:4326) - **Use**: Spatial operations, mapping, spatial joins with
other geographic data

------------------------------------------------------------------------

## Accessing Spatial Data

### For Mapping and Spatial Analysis

``` r
library(sf)
library(ggplot2)

# Load municipalities with geometry
municipalities_sf <- municipalities %>%
  st_as_sf()  # If not already SF format

# Map Legal Amazon
amazon_map <- municipalities_sf %>%
  filter(legal_amazon == TRUE)

ggplot(amazon_map) +
  geom_sf(fill = "lightgreen", color = "darkgreen") +
  labs(title = "Legal Amazon Municipalities") +
  theme_minimal()

# Spatial operations example: count municipalities by state
munic_by_state <- municipalities_sf %>%
  group_by(state) %>%
  summarize(
    num_municipalities = n(),
    total_area_km2 = sum(st_area(.), na.rm = TRUE) / 1e6,
    .groups = 'drop'
  )
```

------------------------------------------------------------------------

## Troubleshooting

### Matching Issues

**Problem**: Municipality names don’t match between datasets
**Solution**: Use IBGE municipality codes instead of names for joining
data

**Problem**: Some municipalities missing after filtering **Solution**:
Check for name spelling variations; use code-based matching

### Geographic Analysis

**Problem**: Spatial operations are slow **Solution**: Simplify
geometries (`st_simplify()`) or work with state/region level first

**Problem**: Mapping appears incorrect **Solution**: Verify CRS (should
be WGS84); check for invalid geometries (`st_is_valid()`)

### Data Integration

**Problem**: Aggregating municipality data to regions **Solution**: Use
`left_join()` with municipalities dataset to add region information

**Problem**: Partial municipalities causing data discrepancies
**Solution**: Account for partial Amazon municipalities; some statistics
are reported for Amazon portion only

------------------------------------------------------------------------

## Related Resources

- **IBGE**: <https://www.ibge.gov.br/> (Brazilian statistics authority)
- **Legal Amazon**: Official definition <https://www.gov.br/pt-br>
- **Spatial data**: IBGE municipal boundaries available from various
  sources
- **Within this package**: All geographic functions integrate this
  municipalities reference

## <a name="googledrive"></a> The ‘googledrive’ package

For some of our functions, the original data is stored in Google Drive
and exceeds the file size limit for which direct downloads are possible.
As a result, the `googledrive` package is required to download the data
though the Google Drive API and run the function.

The first time the package is called, it requires you to link your
Google account and grant permissions to be able to download data through
the Google Drive API.

You **must** tick all boxes when the permissions page opens, or else the
following error will occur:

``` r
# Error in `gargle_abort_request_failed()`:
# ! Client error: (403) Forbidden
# Insufficient Permission: Request had insufficient authentication scopes.
# • domain: global
# • reason: insufficientPermissions
# • message: Insufficient Permission: Request had insufficient authentication
#  scopes.
# Run `rlang::last_error()` to see where the error occurred.
```

For further information, click
[here](https://googledrive.tidyverse.org/) to access the official
package page.

## Credits

DataZoom is developed by a team at Pontifícia Universidade Católica do
Rio de Janeiro (PUC-Rio), Department of Economics. Our official website
is at: <https://datazoom.com.br/pt/>.

Data Zoom also maintains
[datazoom.saude](https://github.com/datazoompuc/datazoom.saude) (DATASUS
public health microdata),
[datazoom.social](https://github.com/datazoompuc/datazoom.social) (PNAD
Contínua) and the Stata package
[datazoom_social](https://github.com/datazoompuc/datazoom_social_Stata)
(IBGE household surveys: PNAD, Census, POF, PME and others).

To cite package `datazoom.amazonia` in publications use:

> Data Zoom (2023). Data Zoom: Simplifying Access To Brazilian
> Microdata.  
> <https://datazoom.com.br/en/>

A BibTeX entry for LaTeX users is:

    @Unpublished{DataZoom2023,
        author = {Data Zoom},
        title = {Data Zoom: Simplifying Access To Brazilian Microdata},
        url = {https://datazoom.com.br/en/},
        year = {2023},
    }
