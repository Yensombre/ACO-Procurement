# Pharmacy Inventory Optimisation for a UN Field Hospital

Decision-support tools for medicine procurement at the UNISFA Level 2+ hospital (Ghana Medical Contingent, GHANMED 4) in Abyei, built in R and Shiny.
This repository holds the working pipeline behind my MSc dissertation, *Ant Colony Optimisation for Pharmacy Inventory at UNISFA COE Abyei Level 2+ GH Hospital* (2025).

**Problem:** a field hospital with a 6–8 month resupply lead time has to avoid stockouts of vital medicines without letting short-dated stock expire, all within a fixed budget.

**Approach:** turn ten months of consumption records into reorder points (R) and order quantities (Q) for each medicine. Tune those (R, Q) policies to a weighted objective (stockouts, expiry, holding and purchasing cost). Test each policy in a 180-day stochastic simulation. Then turn the result into a monthly, budget-capped order list that pharmacy staff can generate themselves.

![Service level vs expiry value by scenario](service_vs_expiry.png)

## Results

The model covered 246 medicines (Sep 2024 – Jun 2025 consumption). Policies were optimised for the 58 A and B items, which account for most of the spend.

| Scenario | Objective weighting | Simulated service level | Expired stock value (GHS) | Purchasing cost (GHS, 180 days) |
| --- | --- | --- | --- | --- |
| Service priority | Stockouts weighted highest | 99.7% | 326 | 49.6 M |
| Budget control | Balanced, purchasing cost weighted | 99.7% | 305 | 49.0 M |
| Waste control | Expiry weighted highest | 99.7% | 269 | 45.6 M |

The waste-control policy kept the same 99.7% service level while cutting expired stock value by about 18% and purchasing cost by about 8% compared with the service-priority policy.

## What's in the repository

| Path | Purpose |
| --- | --- |
| `main_script/aco_inventory.R` | Core pipeline: demand statistics, base EOQ/ROP, weight-tuned (R, Q) policy, 180-day simulation, scenario sensitivity analysis and the plot above |
| `action/app.R` | Shiny app: upload a stock take and the recommendations to get a proposed order, a budget-capped order and scenario advice |
| `action/ACO_PROCUREMENT_ORDER_GEN.R` | Script version of the order list and budget cap |
| `action/ACO_PROCUREMENT_ACTION.R` | Notes on how the outputs translate into monthly procurement decisions |
| `report/` | Short analyses for the report: which A/B items changed and why, and scenario choice |
| `main_script/ACO_FINAL_RECALCULATED.csv` | Synthetic sample input (30 medicines) so the pipeline runs out of the box |
| `main_script/ACO_SENSITIVITY_SUMMARY.csv` | Aggregate scenario results from the hospital study (the table above) |

## Methods in brief

- **Classification:** ABC (spend) and VEN (vital / essential / non-essential) categories set the priority order.
- **Baseline policy:** economic order quantity plus a reorder point covering lead-time demand at a ~95% service level (z = 1.65, 210-day lead time).
- **Policy tuning:** reorder points rise for vital and highly variable items. Order quantities fall for stock with less than 8, 6 or 3 months of shelf life. The four objective weights (w1 stockout, w2 expiry, w3 holding, w4 purchasing) shift both multipliers.
- **Simulation:** daily demand drawn from each item's observed mean and spread, with lead-time arrivals, expiry write-offs and holding cost tracked over 180 days.
- **Scenarios:** service priority (w = 80/20/5/10), waste control (40/50/5/2) and budget control (50/20/5/10), plus custom weights from the command line.

## How to run

Requires R (≥ 4.3) with `data.table`, `dplyr`, `lubridate`, `optparse`, `ggplot2`, `ggrepel`, `scales`, `viridis`, `shiny` and `DT`.

```r
install.packages(c("data.table", "dplyr", "lubridate", "optparse", "ggplot2",
                   "ggrepel", "scales", "viridis", "shiny", "DT"))
```

```bash
# Optimise and simulate (run from main_script/, which holds ACO_FINAL_RECALCULATED.csv)
cd main_script
Rscript aco_inventory.R --scenario B          # A = service, B = waste, C = budget
Rscript aco_inventory.R --scenario CUSTOM --w1 60 --w2 40 --w3 5 --w4 5

# Launch the procurement helper app
Rscript -e "shiny::runApp('../action')"
```

## Data note

The hospital's item-level consumption and price data are not published. The input file here is a synthetic sample of 30 common medicines with the same columns, generated for demonstration; running the pipeline on it will not reproduce the results above. The results table and chart are aggregates from the original study.

To use the tools for your own facility, replace the sample with your data in the same format: `Medication_ID`, `Medication_Name`, `Month`, `Quantity_Consumed`, `ABC_Category`, `VEN_Category`, `Expiry_Date`, `Unit_Price_GHc` and the derived EOQ/ROP fields.

## Author

**Prince Ezekiel Yensombre Allan**, PharmD, MSc Pharmacometrics (University of Maryland, Baltimore), MSc Data Science (University of East London).
Pharmacist and medical logistics officer, UNISFA (2025–2026) · yensombre@gmail.com
