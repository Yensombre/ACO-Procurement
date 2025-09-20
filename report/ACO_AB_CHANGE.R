
#WHICH A/B ITEMS CHANGED AND WHY


library(data.table); library(dplyr)
rec <- fread("ACO_RECOMMENDATIONS.csv")

ab <- rec %>% filter(ABC_Category %in% c("A","B")) %>%
  mutate(Delta_R = R_rec - R_base,
         Delta_Q = Q_rec - Q_base)

# Top increases in safety stock (protect service)
head(arrange(ab, desc(Delta_R)) %>%
       select(Medication_ID, Medication_Name, R_base, R_rec, Delta_R), 15)

# Biggest reductions in order qty (expiry pressure)
head(arrange(ab, Delta_Q) %>%
       select(Medication_ID, Medication_Name, Q_base, Q_rec, Delta_Q), 15)

#Interpretation:
  
 # Big +ΔR: ACO boosted safety stock because of high variability and/or Vital status.

#Big −ΔQ: ACO shrunk batch sizes because remaining shelf-life is short → less waste.