# São Paulo transit and business growth

Research code for **[Rapid transit, labor market, and business growth: The case of São Paulo, Brazil](https://www.sciencedirect.com/science/article/pii/S0739885926001794)**, by Arthur Bazolli, Admir Antonio Betarelli Junior, and Ricardo da Silva Freguglia.

The study examines how rapid transit expansion in São Paulo affects firms, employment, and wages. The workflow combines geocoded employer–employee records, walking-time isochrones, and staggered difference-in-differences estimation at the firm and hexagonal-grid levels.

The published replication materials are available on [Mendeley Data](https://doi.org/10.17632/w9352m7jd4.1). This repository organizes the R scripts in a single `src/` directory; paths may differ from those in the published archive.

## Data availability

Replication from raw data requires authorized access to identified **RAIS** (*Relação Anual de Informações Sociais*) establishment and employment records. These microdata, address-level files, and derived firm and worker panels are excluded from the public code repository. Replacing identifiers alone does not make these datasets suitable for public release: locations and other attributes can still identify establishments or individuals.

Transport-network and other spatial inputs can be obtained from the sources used in the scripts. The directory layout below describes the local working environment; some data and output directories must be populated separately.

## Repository structure

| Path | Purpose |
| --- | --- |
| `src/` | Numbered R scripts and shared `f_*.R` functions. |
| `data-raw/metro/` | Source files for rail lines, stations, opening dates, and related spatial layers. |
| `data-raw/r5r/` | Road-network and routing inputs used to calculate walking-time isochrones. |
| `data/aux/` | Municipality list and auxiliary classifications, including `cnae.xlsx`. |
| `data/shp/` | Processed spatial layers, isochrones, treatment rings, hexagons, and census covariates. |
| `data/rais/` | Restricted masked establishment and worker records and analysis panels. |
| `data/metrics/` | Locally generated model objects. |
| `data/plots/` | Plotting inputs, including the transit-line palette. |
| `output/` | Generated figures and tables; Word tables are written to `output/tables/`. |
| `transit-econ.Rproj` | R project file; scripts use the repository root as their working directory. |

## Workflow

The diagrams summarize the main dependencies. Blue rectangles represent scripts, pink rounded nodes represent data or outputs, and orange nodes represent the address-recovery branch. Shared helper functions are described below.

### 1. Spatial data and the transport network

```mermaid
flowchart TD
    download["111_download-spatial.R"] --> boundaries("Boundaries and municipality list")
    rail_raw("Rail lines, stations, and opening dates") --> tidy["121_tidy-trains.R"]
    tidy --> rail_tidy("Cleaned rail layers")
    rail_tidy --> unify["122_unify-trains.R"]
    unify --> network("Transport network and line palette")
    network --> roads["131_r5r-download.R"]
    roads --> routing("Road network and routing inputs")
    network --> iso["141_r5r-isochrones.R"]
    routing --> iso
    iso --> isochrones("Station walking-time isochrones")

    classDef script fill:#dbeafe,stroke:#2563eb,color:#0f172a;
    classDef data fill:#fce7f3,stroke:#be185d,color:#0f172a;
    class download,tidy,unify,roads,iso script;
    class boundaries,rail_raw,rail_tidy,network,routing,isochrones data;
```

### 2. RAIS records, addresses, and analysis panels

```mermaid
flowchart TD
    rais_raw("Restricted RAIS text files") --> convert["211_rais-to-parquet.R"]
    municipalities("Municipality list") --> convert
    convert --> raw_parquet("Raw establishment and worker Parquet files")
    raw_parquet --> addresses["212_get-addresses.R"]
    municipalities --> addresses
    isochrones("Station isochrones") --> addresses
    addresses --> address_list("Address list and updated municipality list")
    address_list --> geocode["222_geocode-addr.R"]
    geocode --> geocoded("Geocoded addresses")

    recovered("Previously recovered addresses") -.-> recovery["aux_1_recover-addr.R"]
    recovery -.-> geocoded

    geocoded --> catchment["231_set-catchment.R"]
    isochrones --> catchment
    network("Transport network") --> catchment
    catchment --> assigned("Address treatment assignments, rings, and grid")
    assigned --> firms["311_filter-est.R"]
    raw_parquet --> firms
    cnae("CNAE classification") --> firms
    firms --> filtered_firms("Filtered establishments")
    filtered_firms --> workers["321_filter-vinc.R"]
    raw_parquet --> workers
    workers --> filtered_workers("Filtered employment records")
    filtered_firms --> mask["331_mask-rais.R"]
    filtered_workers --> mask
    mask --> masked("Masked firm and worker records")
    masked --> panels["341_panels.R"]
    panels --> panel_data("Firm and hexagon panels")

    classDef script fill:#dbeafe,stroke:#2563eb,color:#0f172a;
    classDef data fill:#fce7f3,stroke:#be185d,color:#0f172a;
    classDef recovery fill:#ffedd5,stroke:#c2410c,color:#0f172a;
    class convert,addresses,geocode,catchment,firms,workers,mask,panels script;
    class rais_raw,municipalities,raw_parquet,isochrones,address_list,geocoded,network,assigned,cnae,filtered_firms,filtered_workers,masked,panel_data data;
    class recovered,recovery recovery;
```

The recovery branch preserves work from earlier geocoding runs. It requires an existing recovered-address file; it is not a separate data source available for download. In the current catchment script, the active input is `addr_recovered.parquet`; select the appropriate geocoded input for your own run.

### 3. Covariates, estimation, and results

```mermaid
flowchart TD
    census_raw("2000 Census data and tract boundaries") --> census["342_census_tracts.R"]
    census --> covariates("Hexagon-level census covariates")
    panels("Firm and hexagon panels") --> rings["343_rings.R"]
    isochrones("Station isochrones") --> rings
    rings --> assignment("Unique hexagon treatment assignments")
    panels --> metrics["511_metrics.R"]
    covariates --> metrics
    assignment --> metrics
    metrics --> models("Main, anticipation, and ring-specification models")
    models --> tables["512_metrics-tables.R"]
    models --> plots["513_metrics-plots.R"]
    tables --> table_output("Word result tables")
    plots --> plot_output("Event-study figures")
    spatial("Transport network, urban footprint, and land use") --> map["411_dataviz-simcity.R"]
    map --> map_output("Transit and land-use map")

    classDef script fill:#dbeafe,stroke:#2563eb,color:#0f172a;
    classDef data fill:#fce7f3,stroke:#be185d,color:#0f172a;
    class census,rings,metrics,tables,plots,map script;
    class census_raw,covariates,panels,isochrones,assignment,models,table_output,plot_output,spatial,map_output data;
```

`341_panels.R` sources `f_panelize_rings.R`; `512_metrics-tables.R` sources `f_summary_aggte.R`; and `513_metrics-plots.R` sources `f_plot_anticipation.R`.

## Reproduction

### 1. Set up R and dependencies

Open `transit-econ.Rproj`, or set the working directory to the repository root. Use R with support for the native pipe (`|>`) and anonymous functions (`\(x)`). Install the packages loaded or called by each script in your R library.

Core dependencies include `arrow`, `dplyr`, `tidyr`, `purrr`, `stringr`, `sf`, `ggplot2`, `r5r`, `did`, `tinytable`, and `modelsummary`. Spatial preparation also uses packages such as `geobr`, `geoarrow`, `h3jsr`, `h3o`, and `censobr`. Two custom packages are available at [baarthur/rrais](https://github.com/baarthur/rrais) and [baarthur/spatialops](https://github.com/baarthur/spatialops).

The routing stages require a Java runtime compatible with the installed version of `r5r`. Configure Java for your own machine. There is no package-version lockfile in this repository.

### 2. Configure local paths

The scripts use two environment variables:

| Variable | Meaning |
| --- | --- |
| `rais_path` | Directory containing the restricted raw RAIS text files. Intermediate Parquet files are written under its `temp/` subdirectory. |
| `thesis_repo` | Absolute path to the repository root. Address-processing scripts append `data-raw/addr/` to this path. The variable retains its original name. |

Set these in your local `.Renviron` file, for example:

```dotenv
rais_path="/path/to/restricted-rais/"
thesis_repo="/path/to/sp-transit-growth/"
```

Include the trailing `/`: the scripts build several paths with `paste0()`. You can open the file with `usethis::edit_r_environ()`. Restart R after changing it, and create the input and output directories required by the stages you intend to run.

Keep `.Renviron`, geocoded address files, restricted microdata, and derived model objects private. In particular, `data-raw/addr/` holds restricted address-processing files even though it is located under `data-raw/`.

### 3. Prepare the raw RAIS filenames

`src/211_rais-to-parquet.R` expects the following naming patterns, where `YYYY` is the reference year:

| Dataset | Filename |
| --- | --- |
| Establishments | `rais_est-YYYY.txt` |
| Employment records, São Paulo | `rais_vinc_sp-YYYY.txt` |
| Second employment file for the same year, when applicable | `rais_vinc_sp-YYYY-2.txt` |

The underscore in `rais_vinc_sp` matches the current script. Place these files in `rais_path` and retain the originals in your restricted storage.

### 4. Run the required stages

Follow the dependencies in the diagrams, inspecting the scripts before execution. The numeric prefixes organize the workflow:

| Prefix | Stage |
| --- | --- |
| `1xx` | Spatial inputs, transit network, and walking-time isochrones. |
| `2xx` | RAIS import, address preparation, geocoding, and treatment assignment. |
| `3xx` | Establishment and worker filtering, identifier masking, panel construction, census covariates, and hexagon assignments. |
| `4xx` | Maps and exploratory visualizations. |
| `5xx` | Econometric models, result tables, and event-study figures. |

Researchers with existing intermediate files can start at the corresponding stage once all required inputs are available. Geocoding and routing can be time-consuming; inspect the geocoding provider, credentials, billing conditions, and chunk sizes before running an address batch.

### Reproduction notes

These research scripts require stage-specific setup and some intermediate-path reconciliation before a complete run. For example, `231_set-catchment.R` writes `addr_rings.RDS`, while `311_filter-est.R` currently reads `addr-rings.RDS`. Align those filenames when preparing your local inputs.

`222_geocode-addr.R` contains the `tidygeocoder` workflow. `222_geocode-addr-geocodebr.R` preserves an unfinished alternative using `geocodebr`; review and complete it before use.

`411_dataviz.R`, `412_dataviz-sankey.R`, `f_dataviz.R`, and `aux_2_rejoin-addr.R` retain exploratory or recovery code that references older intermediate files or machine-specific paths. They are separate from the main estimation workflow shown above.

## Citation

If you use the code, cite the [published article](https://www.sciencedirect.com/science/article/pii/S0739885926001794) and the [replication materials](https://doi.org/10.17632/w9352m7jd4.1).
