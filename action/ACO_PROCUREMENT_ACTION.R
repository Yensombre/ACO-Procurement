

#1) MONTHLY ORDER LIST (THE HOW "TO BUY"SHEET)

# --- Make an order list from ACO_RECOMMENDATIONS + (your) on-hand snapshot ---

library(data.table)
library(lubridate)
library(dplyr)

reco <- fread("ACO_RECOMMENDATIONS.csv")  # has R_rec, Q_rec, ABC/VEN, price
# Bring a current stock take with: Medication_ID, On_Hand, Expiry_Date (if batch known)
stock <- fread("CURRENT_STOCK_TAKE.csv")  # <-- your file (export from tracker)

# Safe parse of Expiry_Date (optional if already Date)
stock[, Expiry_Date := as.Date(Expiry_Date, tryFormats = c("%Y-%m-%d","%d-%m-%Y","%d/%m/%Y"))]

LEAD_TIME_DAYS <- 210
today <- Sys.Date()

ord <- reco %>%
  left_join(stock, by = "Medication_ID") %>%
  mutate(
    On_Hand = coalesce(On_Hand, 0),
    # trigger flag
    Reorder_Flag = On_Hand <= R_rec,
    # expiry-aware cap if we have an expiry on the batch
    DaysToExp = as.numeric(Expiry_Date - today),
    daily_mu  = pmax(1e-8, monthly_mean/30),
    Cap_Expiry = ifelse(!is.na(DaysToExp) & DaysToExp > 0, ceiling(daily_mu * DaysToExp), Q_rec),
    Qty_Proposed = pmax(0, pmin(Q_rec, Cap_Expiry))
  ) %>%
  # Focus ABC-A/B first
  arrange(factor(ABC_Category, levels = c("A","B","C")), desc(VEN_Category=="Vital")) %>%
  select(Medication_ID, Medication_Name, Unit, ABC_Category, VEN_Category,
         On_Hand, R_rec, Q_rec, Qty_Proposed, Unit_Price_GHc)

fwrite(ord, "PROCUREMENT_ORDER_LIST.csv")
