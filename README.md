# Mapping mobile money flows across Bangladesh

Visualise connections between Bangladesh’s 64 districts in R. Start with a table of sending and receiving districts, or combine a phone-to-district directory with incoming payments for one receiving wallet.

[বাংলা নির্দেশিকা](README_Bangla.md) · [Excel example](Sample%20Input%20Format.xlsx) · [Map attribution](BOUNDARY_LICENSE.txt)

> [!IMPORTANT]
> All map scripts require `data/district_reference.csv`. The current repository includes the district polygons but is missing this lookup file. Obtain the matching reference table from the original project before running the scripts. A fresh download alone will stop with “Map data not found.”

![Example district map showing 19 sending districts connected to a single destination in Dhaka](Sample%20Output.png)

*The lines connect district reference points. They show the relationship recorded in the input data and do not trace a physical transfer route.*

## Choose a workflow

| Your question | Script | What the map measures |
| --- | --- | --- |
| Which districts are connected? | [2D connections](BD_Destination_Flow_2D.R) | Routes on the map and row counts in the summary |
| How much money moved between districts? | [3D money flows](BD_Destination_Flow_3D.R) | Total BDT per district pair in an interactive HTML map |
| Can I export a static map of BDT totals? | [Static money flows](BD_Destination_Flow_without_Name.R) | BDT sent and received, exported to PNG and PDF |
| Which districts are linked to one receiving wallet? | [District money flow](BD_District_Money_Flow.R) | Distinct mapped phones or incoming BDT by district |

**Check the units before reporting.** The 2D connections script assigns a weight of one to every included row. It ignores the supplied amount when aggregating. Even fields labelled `Amount_BDT`, `Sent_BDT` or `Received_BDT` in this mode represent counts.

## Set up the project

1. Download the full repository and keep the scripts and `data/` folder together. Open [BD_District_Money_Flow.Rproj](BD_District_Money_Flow.Rproj) in RStudio with **R 4.1 or later**.
2. Restore `data/district_reference.csv`. The script expects 64 rows with unique `district_en` values matching the polygon names, plus `district_bn`, `aliases`, `longitude`, `latitude` and `boundary_name`. Separate alternative spellings with `|`. Coordinates must be numeric.
3. Check both data files from the project root.

```r
file.exists(c("data/district_reference.csv", "data/bd_district_polygons.csv.gz"))
```

Both results should be `TRUE`. On the first run, the scripts install missing packages from CRAN, including `readxl`, `dplyr`, `ggplot2` (3.4.0+), `ggrepel`, `openxlsx`, `stringi`, `plotly` and `htmlwidgets`.

## Example 1 · District pairs

Put the headings in the first Excel row. Give each transfer its own row and use English or Bangla district names recognised by the reference table. These figures are illustrative.

| District | Amount | Destination District |
| --- | ---: | --- |
| Sylhet | 12000 | Dhaka |
| Sylhet | 3000 | Dhaka |
| Khulna | 7000 | Dhaka |

For Sylhet to Dhaka, the count is **2 rows** and the value is **BDT 15,000**. The three rows together total **BDT 22,000**. The count workflow only needs the two district columns.

Run the first command for counts. For amounts, run one of the other commands after removing its leading `#`. Select the workbook when prompted. Start a fresh session when switching scripts because they define functions with the same names.

```r
# Static map of connection counts
source("BD_Destination_Flow_2D.R", encoding = "UTF-8")

# Interactive map of amounts
# source("BD_Destination_Flow_3D.R", encoding = "UTF-8")

# Static map of amounts
# source("BD_Destination_Flow_without_Name.R", encoding = "UTF-8")
```

Check **Origin_Destination** against the source totals and **Flow_Review** for excluded rows. If only one destination is recognised, the script can fill blank destinations from it. Verify `Destination_Filled` in **Included_Rows**.

## Example 2 · Incoming payments to one wallet

Prepare a directory with `Phone` and `District` columns. Store phone numbers as text and assign each number to one verified district. For the money map, also prepare an incoming-only workbook with `Phone` and `Amount_BDT` for each payment. Include `Transaction_ID`, `Transaction_Type` and `Direction` when available.

```r
source("BD_District_Money_Flow.R", encoding = "UTF-8")
```

Select the directory workbook, choose incoming amounts or phone counts, and select the receiving district. Supply the second workbook for amounts. Phone counts alone cannot estimate the value of payments.

## Read and share the results

The Console prints the output folder path. By default, the scripts create it beside the first input workbook. Review `District_Flow_Summary.xlsx` and the CSV tables before sharing a map. For wallet analysis, check **Mapping_Review**, **Transaction_Review** and the unmapped BDT in **Run_Information**. The mapped total can be lower than the eligible incoming total.

Keep raw workbooks, phone lists and detailed exports private. A district assignment depends on the supplied directory and cannot establish a person’s location at the time of payment.

### Boundary credits

The [bundled geometry](data/bd_district_polygons.csv.gz) uses Bangladesh Bureau of Statistics and OCHA ROAP boundaries via geoBoundaries gbOpen, Bangladesh ADM2, reference year 2020. The project converts simplified polygons to CSV and standardises district names. See [source and licence details](BOUNDARY_LICENSE.txt) for CC BY 3.0 IGO attribution and [metadata](data/boundary_metadata.json) for provenance.
