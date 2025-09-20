
#APPLYING A MONTHLY BUDGET CAP

order <- fread("PROCUREMENT_ORDER_LIST.csv") %>%
  mutate(LineCost = Qty_Proposed * Unit_Price_GHc) %>%
  arrange(factor(ABC_Category, levels=c("A","B","C")), desc(VEN_Category=="Vital"))

BUDGET <- 500000  # set your GHS ceiling
order$CumSpend <- cumsum(order$LineCost)
order$Approved_Qty <- ifelse(order$CumSpend <= BUDGET, order$Qty_Proposed, 0)

fwrite(order, "PROCUREMENT_ORDER_LIST_BUDGETED.csv")

#What changes in procurement this month?
  
#Prioritize ABC-A/Vital lines where R_rec is higher → bring forward orders if On_Hand is near R_rec.

#Reduce order quantities for items flagged with short remaining life → Q_rec already adjusted; use Qty_Proposed.

#Skip/replace lines flagged Expiry before lead time.

#Budget shaping: If the total Purchasing_Cost (from metrics or the order list × price) blows through target, re-run with higher w4 or cap Qty_Proposed to your monthly ceiling (e.g., greedy fill by ABC priority).



#(how this shapes procurement)

#When to order: the ACO R_rec is your new trigger line (tuned for long lead times and service risk).

#How much to order: use Q_rec unless expiry pressure is high → the script caps it automatically to Qty_Proposed.

#Who gets priority: ABC-A/B, esp. Vital, with higher R to prevent stockouts.

#How to defend the plan: show ACO_SENSITIVITY_SUMMARY.csv to explain trade-offs (service vs waste vs budget).