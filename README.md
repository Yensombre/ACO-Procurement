# ACO Procurement: Pharmacy Inventory Optimisation

An R toolkit that uses Ant Colony Optimization (ACO) to set reorder points (R) and order quantities (Q) for a pharmacy medicine list. It balances four competing costs: stockouts, expiry wastage, holding cost and purchasing cost. A Shiny app then turns the optimised policy and a current stock take into a ready-to-use procurement order list.

> **Data note:** all CSV files in this repository are **test data**, provided to demonstrate the workflow.

## How it works

1. **Demand modelling**: monthly consumption per medicine gives mean/SD demand, annual demand and an EOQ baseline, with ABC (value) and VEN (Vital/Essential/Non-essential) categories.
2. **Optimisation** (`main_script/aco_inventory.R`): ACO searches R/Q policies per medicine, evaluated by Monte Carlo simulation over a 180-day horizon with a 210-day lead time.
3. **Scenarios**: three weightings of the objective function:
   - **A, Service priority**: minimise stockouts
   - **B, Waste control**: minimise expired stock value
   - **C, Budget control**: minimise purchasing cost
   - or `CUSTOM` weights via `--w1 … --w4`
4. **Action** (`action/app.R`): a Shiny app that combines `ACO_RECOMMENDATIONS.csv` with a current stock take to produce full and budget-capped procurement order lists, plus scenario advice from the sensitivity summary.

## Repository layout

```
main_script/   aco_inventory.R + test input/outputs (ACO_FINAL_RECALCULATED.csv, ACO_RECOMMENDATIONS.csv, ...)
action/        app.R (Shiny procurement helper), order-generation scripts, stock-take template
report/        scenario comparison scripts
service_vs_expiry.png   service level vs expiry value by scenario
```

## Running

```r
install.packages(c("data.table","dplyr","lubridate","optparse","ggplot2",
                   "ggrepel","scales","viridis","shiny","DT"))
```

```bash
cd main_script
Rscript aco_inventory.R --scenario A      # or B, C, CUSTOM --w1 80 --w2 20 --w3 5 --w4 10
```

```r
shiny::runApp("action/app.R")   # then upload ACO_RECOMMENDATIONS.csv and CURRENT_STOCK_TAKE.csv
```

## Author

Capt. Prince Ezekiel Yensombre Allan, PharmD, MSc Pharmacometrics.
