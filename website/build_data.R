##============================================================================##
##  PS4 website: computes every number shown on the site -> docs/data.js       ##
##  Run from the repository root (open PS3_Group7.Rproj, then source this).    ##
##  Uses the same data, samples and specification as replication_group_7.R.   ##
##============================================================================##

library(haven)
library(fixest)
library(jsonlite)
setFixest_notes(FALSE)

fame <- as.data.frame(zap_labels(read_dta("Data/AEJ/main_fame.dta")))
pp <- subset(fame, pp == 1)   # policy sample, FY 1996/97-2001/02
ff <- subset(fame, ff == 1)   # placebo sample, FY 1993/94-1998/99

controls <- "grad2 + unionmem + ptwk + female + factor(sic2) + factor(year) + factor(gorwk)"
did <- function(y, level, inter, post, data, extra = "") {
  f <- as.formula(paste(y, "~", level, "+", inter, "+", post, extra, "+", controls))
  feols(f, data = data, cluster = ~regno)
}
cell <- function(m, v) list(b = unname(coef(m)[v]), se = unname(se(m)[v]))

# Chart A: yearly group means on the estimation sample of Table 2 ------------
reg_vars <- c("ln_avwage", "net_pcm", "ctreat1", "treat1_NMW", "NMW",
              "grad2", "unionmem", "ptwk", "female", "sic2", "year", "gorwk", "regno")
est <- pp[complete.cases(pp[, reg_vars]), ]

yearly <- do.call(rbind, lapply(split(est, list(est$year, est$ctreat1)), function(d) {
  data.frame(year = d$year[1], low = d$ctreat1[1], n = nrow(d),
             lnw = mean(d$ln_avwage), wage = mean(d$avwage),
             margin = mean(d$net_pcm), margin_se = sd(d$net_pcm) / sqrt(nrow(d)))
}))
yearly <- yearly[order(yearly$low, yearly$year), ]
rownames(yearly) <- NULL

# Headline results (Tables 2 and 3, extension) ------------------------------
a_w <- did("ln_avwage", "ctreat1", "treat1_NMW", "NMW", pp)
a_p <- did("net_pcm",   "ctreat1", "treat1_NMW", "NMW", pp)
c_w <- did("ln_avwage", "ptreat", "ptreat_placebo", "placebo", ff)
c_p <- did("net_pcm",   "ptreat", "ptreat_placebo", "placebo", ff)

M_firm <- aggregate(net_pcm ~ regno, data = subset(pp, NMW == 0), FUN = mean)
names(M_firm)[2] <- "M"
ext <- merge(pp, M_firm, by = "regno")
ext$M_NMW <- ext$M * ext$NMW
e_ext <- did("net_pcm", "ctreat1", "treat1_NMW", "NMW", ext, "+ M + M_NMW")

init_margin <- function(g) round(mean(M_firm$M[M_firm$regno %in% ext$regno[ext$ctreat1 == g]]), 4)

headline <- list(
  wage = cell(a_w, "treat1_NMW"), profit = cell(a_p, "treat1_NMW"),
  placebo_wage = cell(c_w, "ptreat_placebo"), placebo_profit = cell(c_p, "ptreat_placebo"),
  corrected = cell(e_ext, "treat1_NMW"), reversion = cell(e_ext, "M_NMW"),
  n_obs = nobs(a_p), n_firms = length(unique(est$regno)),
  n_low = length(unique(est$regno[est$ctreat1 == 1])),
  n_ext_obs = nobs(e_ext), n_ext_firms = length(unique(ext$regno)),
  init_margin_low = init_margin(1), init_margin_other = init_margin(0),
  p_no_behaviour = 0.663, wage_bill_share = 0.27)

# Chart B + table: every cutoff from GBP 10,000 to 16,000 -------------------
fame$avw_gbp <- round(fame$avwage * 1000, 2)

cutoffs <- do.call(rbind, lapply(seq(10000, 16000, by = 100), function(th) {
  low99 <- unique(fame$regno[which(fame$year == 1999 & fame$avw_gbp <= th)])
  low96 <- unique(fame$regno[which(fame$year == 1996 & fame$avw_gbp <= th)])
  pp$T_th <- as.integer(pp$regno %in% low99);  pp$T_post <- pp$T_th * pp$NMW
  ext$T_th <- as.integer(ext$regno %in% low99); ext$T_post <- ext$T_th * ext$NMW
  ff$T_th <- as.integer(ff$regno %in% low96);  ff$T_post <- ff$T_th * ff$placebo
  w  <- did("ln_avwage", "T_th", "T_post", "NMW", pp)
  p  <- did("net_pcm",   "T_th", "T_post", "NMW", pp)
  pl <- did("net_pcm",   "T_th", "T_post", "placebo", ff)
  cr <- did("net_pcm",   "T_th", "T_post", "NMW", ext, "+ M + M_NMW")
  used <- obs(p)
  data.frame(cutoff = th, n_low = length(unique(pp$regno[used][pp$T_th[used] == 1])),
             wage = coef(w)["T_post"],  wage_se = se(w)["T_post"],
             profit = coef(p)["T_post"], profit_se = se(p)["T_post"],
             placebo = coef(pl)["T_post"], placebo_se = se(pl)["T_post"],
             corrected = coef(cr)["T_post"], corrected_se = se(cr)["T_post"])
}))
rownames(cutoffs) <- NULL

at12 <- cutoffs[cutoffs$cutoff == 12000, ]
stopifnot(abs(at12$profit - headline$profit$b) < 1e-9,
          abs(at12$corrected - headline$corrected$b) < 1e-9)

# Written as a script (not .json) so the page also opens straight from disk.
dir.create("docs", showWarnings = FALSE)
json <- toJSON(list(yearly = yearly, headline = headline, cutoffs = cutoffs),
               digits = 6, auto_unbox = TRUE)
writeLines(paste0("window.DATA = ", json, ";"), "docs/data.js")

cat("Wage effect", round(headline$wage$b, 3), "(", round(headline$wage$se, 3), ")\n")
cat("Profit effect", round(headline$profit$b, 3), "(", round(headline$profit$se, 3), ")\n")
cat("Placebo profit", round(headline$placebo_profit$b, 3), "| corrected", round(headline$corrected$b, 3), "\n")
cat("Wrote docs/data.js:", nrow(cutoffs), "cutoffs\n")
