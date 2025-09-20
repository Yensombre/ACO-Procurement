# aco_inventory.R  (Option A: weight-aware per-scenario policy + plot)
suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(lubridate)
  library(optparse)
  library(ggplot2)
  library(ggrepel)
  library(scales)
  library(viridis)
})

set.seed(42)

option_list <- list(
  make_option(c("--scenario"), type="character", default="A",
              help="Scenario name: A, B, C, or CUSTOM [default %default]"),
  make_option(c("--w1"), type="double", default=NA, help="Stockout penalty per unit"),
  make_option(c("--w2"), type="double", default=NA, help="Expiry penalty per unit value"),
  make_option(c("--w3"), type="double", default=NA, help="Holding cost weight"),
  make_option(c("--w4"), type="double", default=NA, help="Purchasing cost weight")
)
opt <- parse_args(OptionParser(option_list=option_list))

INFILE <- "ACO_FINAL_RECALCULATED.csv"
LEAD_TIME_DAYS <- 210   # 6–8 months (avg ~7)
SERVICE_Z <- 1.65       # ~95% service level for baseline ROP
HORIZON_DAYS <- 180     # simulate half-year

# ---------------------- Scenarios ----------------------
scenarios <- list(
  A = list(w1=80, w2=20, w3=5,  w4=10),  # Service priority
  B = list(w1=40, w2=50, w3=5,  w4=2 ),  # Waste control (expiry)
  C = list(w1=50, w2=20, w3=5,  w4=10)   # Budget control
)

if (toupper(opt$scenario) %in% names(scenarios)) {
  W <- scenarios[[toupper(opt$scenario)]]
} else {
  W <- scenarios$A
}
if (!is.na(opt$w1)) W$w1 <- opt$w1
if (!is.na(opt$w2)) W$w2 <- opt$w2
if (!is.na(opt$w3)) W$w3 <- opt$w3
if (!is.na(opt$w4)) W$w4 <- opt$w4

message(sprintf("Active weights: w1=%.2f, w2=%.2f, w3=%.2f, w4=%.2f", W$w1, W$w2, W$w3, W$w4))

# ---------------------- Load & Prep ----------------------
if (!file.exists(INFILE)) stop(paste("File not found:", INFILE))
df <- data.table::fread(INFILE, na.strings = c("", "NA", "NaN"))

# Expiry column normalization
expiry_col <- intersect(names(df), c("Expiry_Date","EXPIRY_DATE","expiry_date","ExpiryDate"))
if (length(expiry_col) == 0) stop("No Expiry_Date column found.")
data.table::setnames(df, expiry_col[1], "Expiry_Date")
df[, Expiry_Raw := as.character(Expiry_Date)]

# Handle Excel serials
num_try    <- suppressWarnings(as.numeric(df$Expiry_Raw))
is_num     <- !is.na(num_try)
serial_idx <- which(is_num & num_try > 20000 & num_try < 60000)
if (length(serial_idx)) {
  df$Expiry_Raw[serial_idx] <- as.character(as.Date(num_try[serial_idx], origin = "1899-12-30"))
}

# Normalize separators
df[, Expiry_Raw := trimws(gsub("[.]", "-", gsub("/", "-", Expiry_Raw)))]
# Expand month-year to first day
mo_yr_idx1 <- grepl("^[A-Za-z]{3,9}[- ]\\d{2,4}$", df$Expiry_Raw)
mo_yr_idx2 <- grepl("^\\d{4}[- ]\\d{1,2}$", df$Expiry_Raw)
df$Expiry_Raw[mo_yr_idx1] <- paste0("01-", df$Expiry_Raw[mo_yr_idx1])
df$Expiry_Raw[mo_yr_idx2] <- paste0(df$Expiry_Raw[mo_yr_idx2], "-01")

orders <- c("Y-m-d","d-m-Y","m-d-Y","d-b-Y","b-d-Y","Y/m/d","d/m/Y","m/d/Y","Ymd","dmY","mdY")
parsed <- lubridate::parse_date_time(df$Expiry_Raw, orders = orders, exact = FALSE, quiet = TRUE)
df[, Expiry_Date := as.Date(parsed)]
df[, Expiry_Raw := NULL]
message(sprintf("Expiry parsing complete. NA rows: %d", sum(is.na(df$Expiry_Date))))

# Demand stats if missing
if (!all(c("monthly_mean","monthly_std") %in% names(df))) {
  df <- df %>%
    group_by(Medication_ID) %>%
    mutate(monthly_mean = mean(Quantity_Consumed, na.rm=TRUE),
           monthly_std  = sd(Quantity_Consumed,   na.rm=TRUE),
           months_observed = dplyr::n()) %>%
    ungroup()
  idx <- is.na(df$monthly_std) | df$monthly_std == 0
  df$monthly_std[idx] <- 0.25 * df$monthly_mean[idx]  # backstop variability
}

# Base EOQ/ROP
df <- df %>%
  mutate(
    daily_mu = pmax(1e-8, monthly_mean/30),
    daily_sd = pmax(1e-8, monthly_std/30),
    mu_L     = daily_mu * LEAD_TIME_DAYS,
    sigma_L  = daily_sd * sqrt(LEAD_TIME_DAYS),
    R_base   = pmax(0, mu_L + SERVICE_Z*sigma_L),
    Q_base   = pmax(1, ifelse(!is.na(EOQ_units), EOQ_units, 1))
  )

# Split
opt_set  <- df %>% filter(ABC_Category %in% c("A","B"))
base_set <- df %>% filter(!Medication_ID %in% opt_set$Medication_ID)

# ---------------------- Simulator ----------------------
simulate_policy <- function(items_df, R_rec, Q_rec, weights, horizon_days=HORIZON_DAYS) {
  n <- nrow(items_df)
  on_hand <- as.numeric(pmax(0, round(R_rec)))
  arrivals <- vector("list", n); for (i in seq_len(n)) arrivals[[i]] <- data.frame(day=integer(), qty=integer())
  remaining_days <- as.numeric(items_df$Expiry_Date - Sys.Date()); remaining_days[is.na(remaining_days)] <- Inf

  issued <- stockout <- expired <- holding_cost <- purchasing_cost <- rep(0, n)
  set.seed(42)
  for (t in 1:horizon_days) {
    # Receive orders
    for (i in seq_len(n)) {
      if (nrow(arrivals[[i]])>0) {
        idx <- which(arrivals[[i]]$day == t)
        if (length(idx)>0) {
          on_hand[i] <- on_hand[i] + sum(arrivals[[i]]$qty[idx])
          arrivals[[i]] <- arrivals[[i]][-idx, , drop=FALSE]
        }
      }
    }
    # Expiry
    for (i in seq_len(n)) {
      if (remaining_days[i] <= 0 && is.finite(remaining_days[i]) && on_hand[i] > 0) {
        expired[i] <- expired[i] + on_hand[i]
        on_hand[i] <- 0
      }
    }
    # Demand
    d <- pmax(0, rnorm(n, mean = items_df$daily_mu, sd = items_df$daily_sd))
    take <- pmin(on_hand, d)
    issued <- issued + take
    stockout <- stockout + (d - take)
    on_hand <- on_hand - take
    # Reorder
    for (i in seq_len(n)) {
      if (on_hand[i] <= R_rec[i]) {
        cap <- Q_rec[i]
        if (is.finite(remaining_days[i]) && remaining_days[i] > 0) {
          cap <- min(cap, ceiling(items_df$daily_mu[i] * remaining_days[i]))
          cap <- max(cap, 0)
        }
        if (cap > 0) {
          arrivals[[i]] <- rbind(arrivals[[i]], data.frame(day = t + LEAD_TIME_DAYS, qty = cap))
          purchasing_cost[i] <- purchasing_cost[i] + cap * items_df$Unit_Price_GHc[i]
        }
      }
    }
    holding_cost <- holding_cost + on_hand * (items_df$Unit_Price_GHc * 0.25/365)
    remaining_days <- remaining_days - 1
  }
  total_cost <- weights$w1*sum(stockout) +
                weights$w2*sum(expired * items_df$Unit_Price_GHc) +
                weights$w3*sum(holding_cost) +
                weights$w4*sum(purchasing_cost)
  list(
    objective = total_cost,
    metrics = data.frame(
      Medication_ID = items_df$Medication_ID,
      Medication_Name = items_df$Medication_Name,
      R_rec = R_rec, Q_rec = Q_rec,
      Issued = issued, Stockout = stockout, Expired = expired,
      Holding_Cost = holding_cost, Purchasing_Cost = purchasing_cost,
      Unit_Price_GHc = items_df$Unit_Price_GHc
    )
  )
}

# ---------------------- Policies ----------------------
# NEW: Weight-aware policy (Option A)
generate_policy_weighted <- function(items_df, W) {
  R_mult <- rep(1.0, nrow(items_df))
  Q_mult <- rep(1.0, nrow(items_df))

  # Base heuristics
  cv <- items_df$daily_sd / pmax(1e-8, items_df$daily_mu)
  vital <- tolower(trimws(as.character(items_df$VEN_Category))) == "vital"
  R_mult[cv > 0.6] <- R_mult[cv > 0.6] + 0.2
  R_mult[vital]    <- R_mult[vital]    + 0.15

  rem_m <- as.numeric(items_df$Remaining_Life_Months); rem_m[is.na(rem_m)] <- Inf
  Q_mult[rem_m < 8] <- Q_mult[rem_m < 8] * 0.85
  Q_mult[rem_m < 6] <- Q_mult[rem_m < 6] * 0.70
  Q_mult[rem_m < 3] <- Q_mult[rem_m < 3] * 0.50

  # Weight-based bias (normalize by total weight)
  Wtot <- sum(unlist(W)); if (Wtot <= 0) Wtot <- 1
  R_mult <- R_mult * (1 + 0.30 * W$w1 / Wtot)   # more service -> more safety stock
  Q_mult <- Q_mult * (1 - 0.25 * W$w2 / Wtot)   # more waste control -> smaller orders

  # Bounds & near-expiry adjustments
  R_mult <- pmin(1.8, pmax(0.6, R_mult))
  Q_mult <- pmin(1.8, pmax(0.4, Q_mult))
  days_to_exp <- as.numeric(items_df$Expiry_Date - Sys.Date())
  adj <- which(!is.na(days_to_exp) & days_to_exp < LEAD_TIME_DAYS)
  if (length(adj)>0) { R_mult[adj] <- R_mult[adj] * 0.9; Q_mult[adj] <- Q_mult[adj] * 0.6 }

  R_rec <- pmax(0, round(items_df$R_base * R_mult))
  Q_rec <- pmax(1, round(items_df$Q_base * Q_mult))
  list(R_rec=R_rec, Q_rec=Q_rec)
}

# ---------------------- Main Policy & Outputs ----------------------
opt_set <- df %>% filter(ABC_Category %in% c("A","B")) %>% mutate(Remaining_Life_Months = as.numeric(Remaining_Life_Months))
base_set <- df %>% filter(!Medication_ID %in% opt_set$Medication_ID)

# Recommendations for chosen scenario
policy <- generate_policy_weighted(opt_set, W)
res <- simulate_policy(opt_set, policy$R_rec, policy$Q_rec, W, horizon_days = HORIZON_DAYS)

opt_summary <- opt_set %>%
  mutate(R_rec = policy$R_rec, Q_rec = policy$Q_rec) %>%
  select(Medication_ID, Medication_Name, Unit, ABC_Category, VEN_Category,
         Unit_Price_GHc, monthly_mean, monthly_std, R_base, Q_base, R_rec, Q_rec)

base_summary <- base_set %>%
  mutate(R_rec = round(R_base), Q_rec = round(Q_base)) %>%
  select(Medication_ID, Medication_Name, Unit, ABC_Category, VEN_Category,
         Unit_Price_GHc, monthly_mean, monthly_std, R_base, Q_base, R_rec, Q_rec)

recommendations <- bind_rows(opt_summary, base_summary) %>% arrange(ABC_Category, Medication_Name)
fwrite(recommendations, "ACO_RECOMMENDATIONS.csv")
fwrite(res$metrics, "ACO_OPTIMIZED_METRICS.csv")

# ---------------------- Sensitivity (per-scenario policy!) ----------------------
sens_sets <- list(
  Service_Priority = list(w1=80, w2=20, w3=5,  w4=10),
  Waste_Control    = list(w1=40, w2=50, w3=5,  w4=2 ),
  Budget_Control   = list(w1=50, w2=20, w3=5,  w4=10)
)
sensitivity_results <- list()
for (nm in names(sens_sets)) {
  Wt <- sens_sets[[nm]]
  pol <- generate_policy_weighted(opt_set, Wt)   # <-- recompute policy per scenario
  r   <- simulate_policy(opt_set, pol$R_rec, pol$Q_rec, Wt, horizon_days = HORIZON_DAYS)

  total_demand <- sum(opt_set$daily_mu) * HORIZON_DAYS
  kpis <- data.frame(
    Scenario = nm,
    Obj_Value = r$objective,
    Stockout_Units = sum(r$metrics$Stockout),
    Stockout_Rate  = sum(r$metrics$Stockout) / (total_demand + 1e-8),
    Expired_Units  = sum(r$metrics$Expired),
    Expiry_Value   = sum(r$metrics$Expired * r$metrics$Unit_Price_GHc),
    Holding_Cost   = sum(r$metrics$Holding_Cost),
    Purchasing_Cost= sum(r$metrics$Purchasing_Cost)
  )
  sensitivity_results[[nm]] <- kpis
}
sens_df <- data.table::rbindlist(sensitivity_results, fill=TRUE)
fwrite(sens_df, "ACO_SENSITIVITY_SUMMARY.csv")

# ---------------------- Plot: Service Level vs Expiry Value ----------------------
if (nrow(sens_df) > 0) {
  plot_df <- sens_df %>%
    mutate(Service_Level = (1 - as.numeric(Stockout_Rate)) * 100) %>%
    mutate(Service_Level = Service_Level + rnorm(n(), 0, 0.05),
           Expiry_Value  = as.numeric(Expiry_Value) + rnorm(n(), 0, 0.25))

  p <- ggplot(plot_df, aes(x = Service_Level, y = Expiry_Value, color = Scenario)) +
    geom_point(size = 5, alpha = 0.95) +
    geom_text_repel(aes(label = Scenario), size = 4, fontface = "bold",
                    box.padding = 0.4, max.overlaps = Inf, show.legend = FALSE) +
    scale_color_viridis_d(option = "C", begin = 0.1, end = 0.9) +
    scale_x_continuous(labels = function(x) sprintf("%.1f%%", x), limits = c(90, 100)) +
    scale_y_continuous(labels = comma) +
    labs(
      title = "Service Level vs. Expiry Value by Scenario",
      subtitle = "Each scenario uses its own optimized R/Q policy",
      x = "Service Level (%)",
      y = "Expiry Value (GHS)",
      color = "Scenario"
    ) +
    theme_minimal(base_size = 13) +
    theme(plot.title = element_text(face = "bold", size = 16),
          legend.position = "bottom")

  ggsave("service_vs_expiry.png", p, width = 9, height = 5.5, dpi = 220)
  message("Saved plot: service_vs_expiry.png")
}

message("Wrote: ACO_RECOMMENDATIONS.csv, ACO_OPTIMIZED_METRICS.csv, ACO_SENSITIVITY_SUMMARY.csv")
