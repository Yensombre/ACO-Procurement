
#TIE PROCUREMENT TO SENSITIVITY (WHICH SCENARIO TO PICK AND WHY)

library(data.table)
sens <- fread("ACO_SENSITIVITY_SUMMARY.csv")
sens[, `:=`(
  Stockout_Rate = round(Stockout_Rate*100, 2),
  Expiry_Value  = round(Expiry_Value, 2),
  Holding_Cost  = round(Holding_Cost, 2),
  Purchasing_Cost = round(Purchasing_Cost, 2),
  Obj_Value = round(Obj_Value, 2)
)]
print(sens[order(Obj_Value)])

#If the Commander/CMO says “no stockouts”: pick Service_Priority weights.

#If Donor/UN says “minimize wastage”: pick Waste_Control.

#If Finance says “stay under ₵X this month”: pick Budget_Control or pass custom weights (e.g., --w4=15) and re-run.