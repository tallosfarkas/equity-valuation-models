# ===== Packages =====
library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(purrr)
library(readr)
library(scales)

# ===== File & data load =====
xlsx_path <- "/Users/farkastallos/Library/CloudStorage/OneDrive-WUWien/00_WU/03_Other_Documents/98_CV/ERSTE_CEE_EQ/Analyst_Infopack_Q2_2025_R.xlsx"

sheets     <- excel_sheets(xlsx_path)
sheets_R   <- sheets[grep("R$", sheets)]
data_list  <- lapply(sheets_R, \(sh) read_excel(xlsx_path, sheet = sh))
names(data_list) <- sheets_R

pl_table <- data_list[grep("PL", names(data_list))][[1]]
bs_table <- data_list[grep("BS", names(data_list))][[1]]
cf_table <- data_list[grep("CF", names(data_list))][[1]]

# ===== Helpers =====
parse_num <- function(x){
  y <- str_trim(as.character(x))
  y <- str_replace_all(y, fixed("\u00a0"), " ")
  y <- str_replace_all(y, "[ ,]", "")
  y <- ifelse(y %in% c("-", "", NA), NA_character_, y)
  y <- str_replace(y, "^\\((\\d+)\\)$", "-\\1")
  suppressWarnings(as.numeric(y))
}
make_numeric_cols <- function(df){
  yrs <- names(df)[-1]
  df %>% mutate(across(all_of(yrs), parse_num))
}
pick_year_cols <- function(nm){
  keep <- nm[str_detect(nm, "^\\d{4}\\*?$|^(Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec)\\s+\\d{4}\\*?$")]
  if(length(keep)==0) keep <- nm[str_detect(nm, "\\d{4}")]
  keep
}
to_long <- function(df){
  yrs <- pick_year_cols(names(df)[-1])
  df %>%
    select(item = 1, all_of(yrs)) %>%
    pivot_longer(-item, names_to="col", values_to="value") %>%
    mutate(year = as.integer(str_extract(col, "\\d{4}")),
           item_clean = str_squish(str_to_lower(item)))
}

# ===== Clean core statements =====
pl <- pl_table %>% rename(item = 1) %>% make_numeric_cols()
bs <- bs_table %>% rename(item = 1) %>% make_numeric_cols()
cf <- cf_table %>% rename(item = 1) %>% make_numeric_cols()

yrs_pl <- names(pl)[-1] %>% .[str_detect(., "^\\d{4}\\*?$")]
yrs_bs <- names(bs)[-1] %>% .[str_detect(., "^Dec\\s+\\d{4}\\*?$")]
yrs_cf <- names(cf)[-1] %>% .[str_detect(., "^Dec\\s+\\d{4}\\*?$")]

pl_long <- pl %>% select(item, all_of(yrs_pl)) %>% pivot_longer(-item, names_to="col", values_to="value") %>% mutate(year = as.integer(str_extract(col, "\\d{4}")))
bs_long <- bs %>% select(item, all_of(yrs_bs)) %>% pivot_longer(-item, names_to="col", values_to="value") %>% mutate(year = as.integer(str_extract(col, "\\d{4}")))
cf_long <- cf %>% select(item, all_of(yrs_cf)) %>% pivot_longer(-item, names_to="col", values_to="value") %>% mutate(year = as.integer(str_extract(col, "\\d{4}")))

# ===== Build series =====
ebit_series <- pl_long %>% filter(item == "EBIT (Profit from operations)") %>% group_by(year) %>% summarise(EBIT = sum(value, na.rm=TRUE), .groups="drop")
pbt_series  <- pl_long %>% filter(item == "Profit before income tax")        %>% group_by(year) %>% summarise(PBT  = sum(value, na.rm=TRUE), .groups="drop")
tax_series  <- pl_long %>% filter(item == "Income and deferred tax")         %>% group_by(year) %>% summarise(TaxCIT = sum(value,na.rm=TRUE), .groups="drop")

dep_series  <- cf_long %>% filter(item == "Depreciation and amortisation") %>% group_by(year) %>% summarise(DEP = sum(value, na.rm=TRUE), .groups="drop")
capex_ppe   <- cf_long %>% filter(item == "Payments for property, plant and equipment") %>% group_by(year) %>% summarise(CAPEX_PPE = sum(value, na.rm=TRUE), .groups="drop")
capex_int   <- cf_long %>% filter(item == "Payments for intangible assets") %>% group_by(year) %>% summarise(CAPEX_INT = sum(value, na.rm=TRUE), .groups="drop")
capex_cf    <- capex_ppe %>% full_join(capex_int, by="year") %>% mutate(CAPEX_cf = pmax(0, (abs(CAPEX_PPE) + abs(CAPEX_INT)))) %>% select(year, CAPEX_cf)

ar_series   <- bs_long %>% filter(item == "Trade receivables") %>% group_by(year) %>% summarise(AR   = sum(value, na.rm=TRUE), .groups="drop")
inv_series  <- bs_long %>% filter(item == "Inventories")        %>% group_by(year) %>% summarise(INV  = sum(value, na.rm=TRUE), .groups="drop")
ap_series   <- bs_long %>% filter(item == "Trade payables")     %>% group_by(year) %>% summarise(AP   = sum(value, na.rm=TRUE), .groups="drop")
ppe_series  <- bs_long %>% filter(item == "Property, plant and equipment") %>% group_by(year) %>% summarise(PPE  = sum(value, na.rm=TRUE), .groups="drop")
cash_series <- bs_long %>% filter(item == "Cash and cash equivalents")      %>% group_by(year) %>% summarise(CASH = sum(value, na.rm=TRUE), .groups="drop")

# ===== Model table (NOPAT & FCFF) =====
model_df <- ebit_series %>%
  left_join(dep_series,  by="year") %>%
  left_join(capex_cf,    by="year") %>%
  left_join(ar_series,   by="year") %>%
  left_join(inv_series,  by="year") %>%
  left_join(ap_series,   by="year") %>%
  left_join(ppe_series,  by="year") %>%
  left_join(cash_series, by="year") %>%
  left_join(pbt_series,  by="year") %>%
  left_join(tax_series,  by="year") %>%
  arrange(year) %>%
  mutate(
    WC  = AR + INV - AP,
    dWC = WC - lag(WC),
    dPPE      = PPE - lag(PPE),
    CAPEX_est = dPPE + DEP,
    CAPEX     = coalesce(CAPEX_cf, CAPEX_est),
    ETR_raw = ifelse(is.finite(PBT) & PBT != 0, TaxCIT / PBT, NA_real_),
    ETR     = pmax(0, pmin(0.50, ETR_raw)),
    TAX     = coalesce(ETR, 0.09),
    NOPAT    = EBIT * (1 - TAX),
    Reinvest = (CAPEX - DEP) + dWC,
    FCFF     = NOPAT + DEP - CAPEX - dWC
  )

# ===== DCF (fading ROC/reinvestment) =====
model_df <- model_df %>%
  mutate(
    IC_end = PPE + WC,
    IC_beg = lag(IC_end),
    IC_avg = (IC_end + IC_beg)/2,
    ROC    = NOPAT / pmax(IC_avg, 1),
    ReinvRate = pmax(0, Reinvest / pmax(NOPAT, 1e-9))
  )

hist_window <- model_df %>% filter(year >= 2021 & year <= 2024)
roc_hist   <- mean(hist_window$ROC, na.rm = TRUE)
reinv_hist <- mean(hist_window$ReinvRate, na.rm = TRUE)
nopat_base <- hist_window %>% filter(year == max(year)) %>% pull(NOPAT) %>% .[1]

assum <- list(
  rf       = 0.04,
  erp      = 0.055,
  beta     = 0.90,
  kd_pre   = 0.06,
  tax_marg = 0.09,
  wd       = 0.10,
  we       = 0.90,
  g_stable = 0.025,
  years    = 5,
  roc_st   = 0.12
)

ke   <- assum$rf + assum$beta * assum$erp
kd   <- assum$kd_pre * (1 - assum$tax_marg)
wacc <- assum$we * ke + assum$wd * kd
reinv_st <- min(0.9, max(0, assum$g_stable / assum$roc_st))
yrs <- seq_len(assum$years)
lin_fade <- function(start, end, t, T) start + (end - start) * (t / T)

proj <- tibble(
  t = yrs,
  ROC_t   = sapply(yrs, \(t) lin_fade(roc_hist, assum$roc_st, t, assum$years)),
  Reinv_t = sapply(yrs, \(t) lin_fade(reinv_hist, reinv_st,    t, assum$years))
) %>%
  mutate(
    g_t = pmax(0, ROC_t * pmin(Reinv_t, 0.9)),
    year        = max(model_df$year) + t,
    NOPAT_t     = nopat_base * cumprod(1 + g_t),
    Reinvest_t  = NOPAT_t * pmin(Reinv_t, 0.9),
    FCFF_t      = NOPAT_t - Reinvest_t,
    DF_t        = 1 / (1 + wacc)^t,
    PV_FCFF_t   = FCFF_t * DF_t
  )

fcff_T1 <- (proj$NOPAT_t[assum$years] * (1 + assum$g_stable)) * (1 - reinv_st)
TV_T    <- fcff_T1 / (wacc - assum$g_stable)
PV_TV   <- TV_T / (1 + wacc)^assum$years
firm_value <- sum(proj$PV_FCFF_t, na.rm = TRUE) + PV_TV

debt_series <- bs_long %>% filter(item == "Borrowings") %>% group_by(year) %>% summarise(Debt = sum(value, na.rm = TRUE), .groups = "drop")
cash_series <- bs_long %>% filter(item == "Cash and cash equivalents") %>% group_by(year) %>% summarise(Cash = sum(value, na.rm = TRUE), .groups = "drop")
nd_latest <- debt_series %>% full_join(cash_series, by="year") %>%
  filter(year == max(year, na.rm = TRUE)) %>%
  transmute(NetDebt = pmax(0, Debt) - pmax(0, Cash)) %>% pull(NetDebt) %>% { if(length(.)==0) 0 else . }

equity_value <- firm_value - nd_latest

shares_total <- 186.374860
treasury     <- 3.510050
esot         <- 0.479985
shares_out_basic <- shares_total - treasury
shares_out_float <- shares_out_basic - esot

val_per_share_basic <- equity_value / shares_out_basic
val_per_share_float <- equity_value / shares_out_float

# ===== Country/ERP/WACC variant (capm with CRP) =====
rf   <- 0.068
erp  <- 0.038 + 0.023
crp  <- 0.03
beta <- 0.707
kd_pre <- 0.105

ke_capm <- rf + beta * (erp + crp)
kd_at   <- kd_pre * (1 - 0.09)
wacc2   <- 0.90 * ke_capm + 0.10 * kd_at

fcff_hist <- model_df %>% filter(!is.na(FCFF)) %>% arrange(year)
k <- min(3, nrow(fcff_hist))
fcff0 <- mean(tail(fcff_hist$FCFF, k), na.rm = TRUE)
base_year <- tail(fcff_hist$year, 1)

g1 <- 0.03; gT <- 0.02; n <- 5
fcff_proj <- tibble(t = 1:n, year = base_year + (1:n), FCFF = fcff0 * (1 + g1)^(1:n))
pv_fcff <- sum(fcff_proj$FCFF / (1 + wacc2)^fcff_proj$t)
tv_n    <- fcff_proj$FCFF[n] * (1 + gT) / (wacc2 - gT)
pv_tv   <- tv_n / (1 + wacc2)^n
EV_alt  <- pv_fcff + pv_tv
Eq_alt  <- EV_alt - 0
PerShare_alt <- Eq_alt / shares_out_basic

# ===== SOTP (latest metric per BU) =====
bucket_from_sheet <- function(s){
  s_l <- tolower(s)
  case_when(
    str_detect(s_l, "cns") ~ "CNS",
    str_detect(s_l, "whc|women") ~ "WHC",
    str_detect(s_l, "gm|general") ~ "GM",
    str_detect(s_l, "bio|biotech") ~ "BIO",
    TRUE ~ NA_character_
  )
}
extract_latest_ebitda_or_ebit <- function(long_df){
  ebitda <- long_df %>%
    filter(str_detect(item_clean, "\\bebitda\\b|adjusted ebitda")) %>%
    group_by(year) %>% summarise(EBITDA = sum(value, na.rm = TRUE), .groups="drop") %>%
    filter(is.finite(EBITDA)) %>% arrange(desc(year)) %>% slice(1)
  if(nrow(ebitda)>0) return(tibble(kind="EBITDA", year=ebitda$year, val=ebitda$EBITDA))
  
  pick <- long_df %>%
    filter(str_detect(item_clean, "gross profit|sales.*marketing|general.*admin|research.*develop|clawback|other income.*expense|reversal of financial impairment")) %>%
    group_by(year) %>% summarise(EBIT = sum(value, na.rm=TRUE), .groups="drop") %>%
    filter(is.finite(EBIT)) %>% arrange(desc(year)) %>% slice(1)
  if(nrow(pick)>0) return(tibble(kind="EBIT", year=pick$year, val=pick$EBIT))
  
  ebit <- long_df %>%
    filter(str_detect(item_clean, "^ebit\\b|profit from operations|operating profit")) %>%
    group_by(year) %>% summarise(EBIT = sum(value, na.rm=TRUE), .groups="drop") %>%
    filter(is.finite(EBIT)) %>% arrange(desc(year)) %>% slice(1)
  if(nrow(ebit)>0) return(tibble(kind="EBIT", year=ebit$year, val=ebit$EBIT))
  
  tibble(kind=NA_character_, year=NA_integer_, val=NA_real_)
}

mult_tbl <- tribble(
  ~bucket, ~ev_ebitda, ~ev_ebit,
  "CNS", 7.0, 10.0,
  "WHC", 7.0,  9.0,
  "GM",  6.5,  8.0,
  "BIO", 5.0,  6.0
)

raw_list <- set_names(lapply(c("GM_R","WHC_R","CNS_R","BIO_R"), \(sh) read_excel(xlsx_path, sheet = sh)),
                      c("GM_R","WHC_R","CNS_R","BIO_R"))

sotp_rows <- map_dfr(names(raw_list), function(sh){
  bucket <- bucket_from_sheet(sh)
  df_num <- raw_list[[sh]] %>% rename(item = 1) %>% make_numeric_cols()
  long   <- to_long(df_num)
  latest <- extract_latest_ebitda_or_ebit(long)
  tibble(bucket = bucket, sheet = sh, year = latest$year, kind = latest$kind, metric = latest$val)
})

sotp_val <- sotp_rows %>%
  left_join(mult_tbl, by="bucket") %>%
  mutate(
    EV_seg = case_when(
      kind == "EBITDA" ~ metric * ev_ebitda,
      kind == "EBIT"   ~ metric * ev_ebit,
      TRUE             ~ NA_real_
    ),
    EV_seg = if_else(bucket=="BIO" & (is.na(metric) | metric <= 0), 0, EV_seg)
  )

# Formycon stake
fyb_shares_held <- 1603877
fyb_px_eur <- 22.5
eurhuf     <- 390
formycon_value_huf_m <- fyb_shares_held * fyb_px_eur * eurhuf / 1e6

EV_core  <- sum(sotp_val$EV_seg, na.rm = TRUE)
Equity_m <- EV_core - 0 + formycon_value_huf_m
FV_per_share <- Equity_m / shares_out_basic

# ===== Conservative SOTP (3Y clean EBIT + central costs) =====
clean_bu_ebit_by_year <- function(df_num){
  long <- to_long(df_num)
  long %>%
    filter(str_detect(item_clean, "gross profit|sales.*marketing|general.*admin|research.*develop|clawback")) %>%
    group_by(year) %>%
    summarise(EBIT_clean = sum(value, na.rm = TRUE), .groups="drop")
}

bu_avg <- map_dfr(names(raw_list), function(sh){
  bucket <- bucket_from_sheet(sh)
  df_num <- raw_list[[sh]] %>% rename(item = 1) %>% make_numeric_cols()
  by_y   <- clean_bu_ebit_by_year(df_num)
  avg_3y <- by_y %>% filter(year %in% 2022:2024) %>% summarise(EBIT_3Y = mean(EBIT_clean, na.rm = TRUE)) %>% pull(EBIT_3Y)
  tibble(bucket = bucket, EBIT_3Y = avg_3y)
})

mult_ebit <- tribble(
  ~bucket, ~ev_ebit,
  "CNS", 8.0,
  "WHC", 7.0,
  "GM",  6.0,
  "BIO", 6.0
)

sotp_consv <- bu_avg %>%
  left_join(mult_ebit, by="bucket") %>%
  mutate(
    EBIT_3Y = ifelse(!is.finite(EBIT_3Y), NA, EBIT_3Y),
    EV_seg  = case_when(
      bucket=="BIO" & (is.na(EBIT_3Y) | EBIT_3Y <= 0) ~ 0,
      TRUE ~ EBIT_3Y * ev_ebit
    )
  )

EV_BU <- sum(sotp_consv$EV_seg, na.rm = TRUE)

bu_sum_by_year <- map_dfr(names(raw_list), function(sh){
  bucket <- bucket_from_sheet(sh)
  df_num <- raw_list[[sh]] %>% rename(item = 1) %>% make_numeric_cols()
  by_y   <- clean_bu_ebit_by_year(df_num)
  mutate(by_y, bucket = bucket)
}) %>% group_by(year) %>% summarise(BU_EBIT_sum = sum(EBIT_clean, na.rm=TRUE), .groups="drop")

corp_by_year <- ebit_series %>%
  left_join(bu_sum_by_year, by="year") %>%
  mutate(CorpEBIT = EBIT - BU_EBIT_sum)

corp_avg_3y <- corp_by_year %>% filter(year %in% 2022:2024) %>% summarise(avg = mean(CorpEBIT, na.rm=TRUE)) %>% pull(avg)
corp_multiple <- 8.0
EV_corporate  <- corp_avg_3y * corp_multiple  # preserves sign
EV_corporate  <- -pmax(0, corp_avg_3y) * corp_multiple

EV_total_cons <- EV_BU + EV_corporate
Equity_cons   <- EV_total_cons - 0 + formycon_value_huf_m
PerShare_cons_basic <- Equity_cons / shares_out_basic
PerShare_cons_float <- Equity_cons / shares_out_float

# ===== Print key outputs =====
cat("\n--- DCF (fade) ---\n")
cat(sprintf("ke: %.2f%% | kd (AT): %.2f%% | WACC: %.2f%%\n", 100*ke, 100*kd, 100*wacc))
cat(sprintf("Firm value: %s | Net debt: %s | Equity: %s\n",
            comma(round(firm_value,0)), comma(round(nd_latest,0)), comma(round(equity_value,0))))
cat(sprintf("Value/share (basic): %s HUF | (float): %s HUF\n",
            comma(round(val_per_share_basic,0)), comma(round(val_per_share_float,0))))

cat("\n--- DCF (CAPM+CRP variant) ---\n")
cat(sprintf("ke(CAPM+CRP): %.2f%% | WACC: %.2f%% | Per share: %s HUF\n",
            100*ke_capm, 100*wacc2, comma(round(PerShare_alt,0))))

cat("\n--- SOTP (latest metric) ---\n")
print(
  sotp_val %>%
    transmute(Bucket=bucket, Sheet=sheet, Year=year, MetricType=kind,
              Metric_mHUF=round(metric,0),
              EV_multiple = if_else(MetricType=="EBITDA", ev_ebitda, ev_ebit),
              EV_mHUF = round(EV_seg,0)) %>%
    arrange(Bucket)
)
cat(sprintf("Sum segment EV: %s | Formycon: %s | Equity: %s | Value/share: %s HUF\n",
            comma(round(EV_core,0)), comma(round(formycon_value_huf_m,0)),
            comma(round(Equity_m,0)), comma(round(FV_per_share,0))))

cat("\n--- SOTP (conservative) ---\n")
print(sotp_consv %>% mutate(EV_seg = round(EV_seg,0)))
cat(sprintf("BU EV total: %s | Corporate adj: %s | Formycon: %s\n",
            comma(round(EV_BU,0)), comma(round(EV_corporate,0)), comma(round(formycon_value_huf_m,0))))
cat(sprintf("Equity: %s | Per share (basic): %s HUF | (float): %s HUF\n\n",
            comma(round(Equity_cons,0)), comma(round(PerShare_cons_basic,0)), comma(round(PerShare_cons_float,0))))

