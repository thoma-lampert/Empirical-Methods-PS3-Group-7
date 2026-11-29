##--#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-##
##============================================================================## 
##                    Empirical Methods Problem Sets 3 & 4                    ##
##============================================================================## 
## Date:              November 2026                                           ##
## R Version used:    4.6.2 (2026-10-29)                                      ##
##----------------------------------------------------------------------------##
## Group:             7                                                       ##
## Members:           Avtandilyan Erik (24-744-211)                           ##
##                    Lampert Thoma (20-738-910)                              ##
##                    Vasileiou Marios (24-744-278)                           ##
##                    Wellauer Cédric (20-615-357)                            ##
##----------------------------------------------------------------------------##
## Note:              This code was developed & optomized with the assistance ##
##                    of AI-based tools (Copilot, ChatGPT, Gemini, Claude).   ##
##----------------------------------------------------------------------------##     
##--#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-##

# Preparations, Packages & small fixes ----


#getwd()
#setwd(dir = " ")
#rm(list = ls())

install.packages("haven") # reading STATA datasets in R
install.packages("fixest") # fast estimation of FE regressions and clustered
install.packages("ggplot2") # data visualization

library(haven)
library(fixest)
library(ggplot2)

setFixest_notes(FALSE)

# We install and load the needed packages for the replication.


# Output folders ----


tab_dir <- "Tables"
fig_dir <- "Figures"

make_output_dirs <- function(dirs = c(tab_dir, fig_dir)) {
  for (d in dirs) dir.create(d, recursive = TRUE, showWarnings = FALSE)
}
make_output_dirs()

save_figure <- function(plot, file, width = 6.3, height = 3.6) {
  ggsave(file.path(fig_dir, file), plot, width = width, height = height)
}

# This way we create folders inside the working directory in an organized 
# structure for our tables and figures. 


# Settings for the LaTeX tables ----


sig <- c("***" = 0.01, "**" = 0.05, "*" = 0.10)

labels <- c(ln_avwage     = "$\\ln W$",
            net_pcm       = "$\\Pi/S$",
            ctreat1       = "Low-wage firm",
            NMW           = "Post-NMW",
            treat1_NMW    = "Low-wage firm $\\times$ post-NMW",
            neg_lnw99     = "$-$Pre-NMW $\\ln W$",
            neg_lnw99_NMW = "$-$Pre-NMW $\\ln W$ $\\times$ post-NMW")

# Regression table (fixest models) -> Tables/<file>
save_table <- function(..., file) {
  etable(..., dict = labels, signif.code = sig, digits = "r3", fitstat = ~ n,
         tex = TRUE, file = file.path(tab_dir, file), replace = TRUE)
}

# Descriptive table (mean, SD, min, max) -> Tables/<file>
save_summary <- function(data, vars, var_labels, file) {
  s <- t(sapply(data[, vars], function(x) c(mean(x), sd(x), min(x), max(x))))
  cells <- apply(formatC(s, format = "f", digits = 3), 1, paste, collapse = " & ")
  tex <- c("\\begin{tabular}{lrrrr}", "\\toprule",
           "Variable & Mean & SD & Min & Max \\\\", "\\midrule",
           paste(var_labels, "&", cells, "\\\\"),
           "\\midrule",
           sprintf("Observations & \\multicolumn{4}{r}{%s} \\\\", format(nrow(data), big.mark = ",")),
           "\\bottomrule", "\\end{tabular}")
  writeLines(tex, file.path(tab_dir, file))
}

# We define our settings for the tables to optimally import them into LaTeX. 
# Some adjustments have to be made to get closer to the papers layout such as
# the significance stars and the labels of the variables (we define how the 
# tables are basically). 


# Data ----


fame <- as.data.frame(zap_labels(read_dta("Data/AEJ/main_fame.dta")))

pp <- subset(fame, pp == 1)
ff <- subset(fame, ff == 1)

controls <- "grad2 + unionmem + ptwk + female + factor(sic2) + factor(year) + factor(gorwk)"

did <- function(y, level, inter, post, data) {
  f <- as.formula(paste(y, "~", level, "+", inter, "+", post, "+", controls))
  feols(f, data = data, cluster = ~regno)
}

# We load the main STATA dataset used by the authors and adjust it to make it
# work properly in R. We define the samples either belonging to the policy group 
# or the placebo group, the control variables and build the reusable DiD 
# regression function for the replication.


# Table Variables "Summary Statistics" ----


reg_vars <- c("ln_avwage", "net_pcm", "ctreat1", "treat1_NMW", "NMW",
              "grad2", "unionmem", "ptwk", "female", "sic2", "year", "gorwk", "regno")
est <- pp[complete.cases(pp[, reg_vars]), ]

cat("Observations (firm-years):", nrow(est), "\n")
cat("Firms:", length(unique(est$regno)), "\n")
cat("Treated firms:", length(unique(est$regno[est$ctreat1 == 1])), "\n")
cat("Years:", sort(unique(est$year)), "\n")
cat("Avg. years per firm:", round(nrow(est) / length(unique(est$regno)), 1), "\n")
cat("Industries (sic2):", length(unique(est$sic2)), "\n")
cat("Regions (gorwk):", length(unique(est$gorwk)), "\n")

vars <- c("avwage", "ln_avwage", "net_pcm", "ctreat1", "treat1_NMW", "NMW",
          "grad2", "unionmem", "ptwk", "female")
round(t(sapply(est[, vars], function(x) c(mean = mean(x), min = min(x), max = max(x)))), 3)

save_summary(est, vars,
             c("Average wage (\\pounds1,000)", "Log average wage", "Profit margin $\\Pi/S$",
               "Low-wage firm (treatment group)", "Low-wage firm $\\times$ post-NMW",
               "Post-NMW period", "Share of graduates", "Union membership rate",
               "Part-time employment rate", "Female employment rate"),
             file = "summary_stats.tex")

# We restrict the policy sample to complete cases across all baseline regression
# variables to construct the exact estimation sample for Table 2. We print key 
# panel dimensions and sample statistics to the console, and export the 
# formatted summary statistics table to LaTeX.


# Table 1 in the Paper & Table 1 in Regression Form  ----


t1_w <- feols(ln_avwage ~ ctreat1 + treat1_NMW + NMW, data = pp, cluster = ~regno)
t1_p <- feols(net_pcm   ~ ctreat1 + treat1_NMW + NMW, data = pp, cluster = ~regno)
cat("\nTable 1, DiD (paper: 0.111 (0.029) and -0.027 (0.014))\n")
print(round(coeftable(t1_w)["treat1_NMW", 1:2], 3))
print(round(coeftable(t1_p)["treat1_NMW", 1:2], 3))

etable(t1_w, t1_p, dict = labels, signif.code = sig, digits = "r3", fitstat = ~ n,
       tex = TRUE, file = file.path(tab_dir, "table1reg.tex"), replace = TRUE)

stars <- function(p) ifelse(p < 0.01, "^{***}", ifelse(p < 0.05, "^{**}", ifelse(p < 0.10, "^{*}", "")))

t1_layout <- function(m) {
  b <- unname(coef(m)[c("(Intercept)", "ctreat1", "NMW", "treat1_NMW")])
  list(pre1 = b[1] + b[2], post1 = b[1] + b[2] + b[3] + b[4],
       pre0 = b[1],        post0 = b[1] + b[3],
       did  = b[4], se = unname(se(m)["treat1_NMW"]), p = unname(pvalue(m)["treat1_NMW"]))
}

t1_panel <- function(title, x) {
  f <- function(v) sprintf("$%.3f$", v)
  c(sprintf("\\multicolumn{4}{@{}l}{\\textit{%s}} \\\\", title),
    sprintf("Low-wage firm, $T=1$ & %s & %s & %s \\\\", f(x$pre1), f(x$post1), f(x$post1 - x$pre1)),
    sprintf("Not low-wage firm, $T=0$ & %s & %s & %s \\\\", f(x$pre0), f(x$post0), f(x$post0 - x$pre0)),
    sprintf("Difference-in-differences & & & $%.3f%s$ \\\\", x$did, stars(x$p)),
    sprintf(" & & & (%.3f) \\\\", x$se))
}

tex1 <- c("\\begin{tabular}{@{}lccc@{}}", "\\toprule",
          " & Pre-NMW & Post-NMW & Difference \\\\",
          " & (1) & (2) & (3) \\\\", "\\midrule",
          t1_panel("Panel A. $\\ln W$", t1_layout(t1_w)),
          "\\addlinespace",
          t1_panel("Panel B. $\\Pi/S$", t1_layout(t1_p)),
          "\\bottomrule", "\\end{tabular}")
writeLines(tex1, file.path(tab_dir, "table1.tex"))

# We estimate the baseline unadjusted DiD regressions for log average wages and
# net profit margins on the policy sample, clustering standard errors at the
# firm level. We export the results both as a standard regression table and 
# reconstructed in the paper's 2x2 pre/post group-means layout (Table 1).


# Table 2 in the Paper ----


pp$neg_lnw99     <- -pp$c_avwage99
pp$neg_lnw99_NMW <- -pp$avwage99_NMW

a_w <- did("ln_avwage", "ctreat1",   "treat1_NMW",    "NMW", pp)
a_p <- did("net_pcm",   "ctreat1",   "treat1_NMW",    "NMW", pp)
b_w <- did("ln_avwage", "neg_lnw99", "neg_lnw99_NMW", "NMW", pp)
b_p <- did("net_pcm",   "neg_lnw99", "neg_lnw99_NMW", "NMW", pp)

nbr_test <- function(level, inter, data, theta = 0.27) {
  f <- as.formula(paste("cbind(ln_avwage, net_pcm) ~", level, "+", inter, "+ NMW +", controls))
  m <- lm(f, data = data)
  ok <- !is.na(coef(m)[, 1])
  X <- model.matrix(m)[, ok]
  XtX_inv <- solve(crossprod(X))
  Sigma <- crossprod(residuals(m)) / m$df.residual
  est <- coef(m)[inter, "net_pcm"] + theta * coef(m)[inter, "ln_avwage"]
  v <- (Sigma["net_pcm", "net_pcm"] + theta^2 * Sigma["ln_avwage", "ln_avwage"] +
          2 * theta * Sigma["net_pcm", "ln_avwage"]) * XtX_inv[inter, inter]
  pf(est^2 / v, 1, m$df.residual, lower.tail = FALSE)
}
p_A <- nbr_test("ctreat1",   "treat1_NMW",    pp)
p_B <- nbr_test("neg_lnw99", "neg_lnw99_NMW", pp)
cat("Test of no behavioral response: p =", round(p_A, 3), "(paper 0.663) and", round(p_B, 3), "(paper 0.144)\n")

star_sym <- function(p) ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", "")))

t2_cell <- function(m, v) sprintf("$%.3f$\\rlap{$^{%s}$}", coef(m)[v], star_sym(pvalue(m)[v]))

t2_panel <- function(title, rowname, mw, mp, v, p) {
  c(sprintf("\\multicolumn{3}{@{}l}{\\textit{%s}} \\\\", title),
    sprintf("%s & %s & %s \\\\", rowname, t2_cell(mw, v), t2_cell(mp, v)),
    sprintf(" & (%.3f) & (%.3f) \\\\", se(mw)[v], se(mp)[v]),
    sprintf("Test of no behavioral response & \\multicolumn{2}{c}{$p$-value $=$ %.3f} \\\\", p))
}

tex2 <- c("\\begin{tabular}{@{}lcc@{}}", "\\toprule",
          " & \\multicolumn{2}{c}{Period before and after NMW introduction,} \\\\",
          sprintf(" & \\multicolumn{2}{c}{1997--2002 ($N$ = %s)} \\\\", format(nobs(a_w), big.mark = ",")),
          "\\cmidrule(l){2-3}",
          " & Change in & Change in gross \\\\",
          " & $\\ln$(average wage), $\\Delta\\ln W$ & profit margin, $\\Delta(\\Pi/S)$ \\\\",
          "\\midrule",
          t2_panel("Panel A. Treatment = low-wage firm", "Pre-NMW low-wage firm",
                   a_w, a_p, "treat1_NMW", p_A),
          "\\addlinespace",
          t2_panel("Panel B. Treatment = $-$pre-policy $\\ln(W)$", "$-$Pre-NMW $\\ln(W)$",
                   b_w, b_p, "neg_lnw99_NMW", p_B),
          "\\bottomrule", "\\end{tabular}")
writeLines(tex2, file.path(tab_dir, "table2.tex"))

# We estimate the full DiD specifications including all workforce controls and 
# fixed effects for both binary low-wage treatment (Panel A) and continuous 
# pre-policy log wage intensity (Panel B). We also compute the cross-equation 
# F-test of no behavioral response and export the combined results.


# Table 3 in the Paper ----


ff$neg_lnw96         <- -ff$c_avwage96
ff$neg_lnw96_placebo <- -ff$avwage96_placebo

c_w <- did("ln_avwage", "ptreat",    "ptreat_placebo",    "placebo", ff)
c_p <- did("net_pcm",   "ptreat",    "ptreat_placebo",    "placebo", ff)
d_w <- did("ln_avwage", "neg_lnw96", "neg_lnw96_placebo", "placebo", ff)
d_p <- did("net_pcm",   "neg_lnw96", "neg_lnw96_placebo", "placebo", ff)

t3_panel <- function(title, rowname, mw, mp, v) {
  c(sprintf("\\multicolumn{3}{@{}l}{\\textit{%s}} \\\\", title),
    sprintf("%s & %s & %s \\\\", rowname, t2_cell(mw, v), t2_cell(mp, v)),
    sprintf(" & (%.3f) & (%.3f) \\\\", se(mw)[v], se(mp)[v]))
}

tex3 <- c("\\begin{tabular}{@{}lcc@{}}", "\\toprule",
          " & \\multicolumn{2}{c}{Period before and after ``imaginary NMW''} \\\\",
          sprintf(" & \\multicolumn{2}{c}{introduction, 1993--1999 ($N$ = %s)} \\\\", format(nobs(c_w), big.mark = ",")),
          "\\cmidrule(l){2-3}",
          " & Change in & Change in gross \\\\",
          " & $\\ln$(average wage), $\\Delta\\ln W$ & profit margin, $\\Delta(\\Pi/S)$ \\\\",
          "\\midrule",
          t3_panel("Panel A. Treatment = low-wage firm", "Pre-``imaginary NMW'' low-wage firm",
                   c_w, c_p, "ptreat_placebo"),
          "\\addlinespace",
          t3_panel("Panel B. Treatment = $-$pre-policy $\\ln(W)$", "$-$Pre-``imaginary NMW'' $\\ln(W)$",
                   d_w, d_p, "neg_lnw96_placebo"),
          "\\bottomrule", "\\end{tabular}")
writeLines(tex3, file.path(tab_dir, "table3.tex"))

# We run the placebo DiD regressions on the pre-policy sample (1993-1999) using 
# an imaginary minimum wage introduction, testing both binary low-wage treatment 
# (Panel A) and continuous pre-policy log wage intensity (Panel B), and export 
# the formatted results.


# Figure 2 in the Paper ----


navy   <- "#1A476F"
maroon <- "#90353B"

theme_stata <- theme_classic(base_size = 11) +
  theme(axis.text         = element_text(colour = "black"),
        legend.title      = element_blank(),
        legend.background = element_rect(colour = "black", fill = "white", linewidth = 0.3),
        legend.key.width  = unit(1.5, "cm"),
        legend.position   = "inside")

pct <- 1:99
wage_pct <- function(yr) {
  v <- fame$ln_avwage[which(fame$year == yr & fame$avwage >= 3)]
  quantile(v, probs = pct / 100, type = 2, na.rm = TRUE, names = FALSE)
}

fig2 <- data.frame(
  pct    = rep(pct, 2),
  change = c(wage_pct(1999) - wage_pct(1998), wage_pct(2000) - wage_pct(1999)),
  period = factor(rep(c("1998-1999 change", "1999-2000 change"), each = 99),
                  levels = c("1998-1999 change", "1999-2000 change")))

p2 <- ggplot(subset(fig2, pct <= 75), aes(pct, change, colour = period, linetype = period)) +
  geom_vline(xintercept = c(13, 50), colour = "grey50", linetype = "dashed", linewidth = 0.3) +
  annotate("text", x = 14, y = 0.14, label = "\u00a312,000") +
  annotate("text", x = 53, y = 0.10, label = "\u00a320,000") +
  geom_line(linewidth = 0.6) +
  scale_colour_manual(values = c(navy, maroon)) +
  scale_linetype_manual(values = c("dashed", "solid")) +
  scale_x_continuous(breaks = c(0, 13, 25, 50, 75)) +
  scale_y_continuous(breaks = c(0, 0.05, 0.10, 0.15), labels = c("0", "0.05", "0.1", "0.15")) +
  coord_cartesian(xlim = c(0, 75), ylim = c(-0.02, 0.15)) +
  labs(x = "Percentiles of initial wage distribution", y = "Change in log average wage") +
  theme_stata +
  theme(panel.grid.major.y = element_line(colour = "grey85", linewidth = 0.3),
        legend.position.inside = c(0.82, 0.15))

p2
save_figure(p2, "figure2.pdf", width = 6.3, height = 4)

# We define a STATA inspired ggplot2 theme and compute annual log average wage 
# changes across percentiles of the firm wage distribution before (1998-1999) 
# and after (1999-2000) the minimum wage introduction, plotting and exporting 
# the distribution shifts as Figure 2.


# Figure 3 in the Paper ----


fame$avw_gbp <- round(fame$avwage * 1000, 2)
thresholds <- seq(10000, 16000, by = 100)

fig3 <- do.call(rbind, lapply(thresholds, function(th) {
  treated <- unique(fame$regno[which(fame$year == 1999 & fame$avw_gbp <= th)])
  pp$T_th   <- as.integer(pp$regno %in% treated)
  pp$T_post <- pp$T_th * pp$NMW
  m_pol <- did("net_pcm", "T_th", "T_post", "NMW", pp)
  treated96 <- unique(fame$regno[which(fame$year == 1996 & fame$avw_gbp <= th)])
  ff$T_th   <- as.integer(ff$regno %in% treated96)
  ff$T_post <- ff$T_th * ff$placebo
  m_pla <- did("net_pcm", "T_th", "T_post", "placebo", ff)
  data.frame(threshold  = th,
             b_policy   = unname(coef(m_pol)["T_post"]), se_policy  = unname(se(m_pol)["T_post"]),
             b_placebo  = unname(coef(m_pla)["T_post"]), se_placebo = unname(se(m_pla)["T_post"]))
}))

d3 <- rbind(
  data.frame(threshold = fig3$threshold, b = fig3$b_policy,  series = "Policy on"),
  data.frame(threshold = fig3$threshold, b = fig3$b_placebo, series = "Placebo"))
d3$series <- factor(d3$series, levels = c("Policy on", "Placebo"))

p3 <- ggplot(d3, aes(threshold, b, colour = series, linetype = series)) +
  annotate("text", x = 12000, y = 0.022,  label = "Placebo") +
  annotate("text", x = 12000, y = -0.020, label = "Policy on") +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c(navy, maroon)) +
  scale_linetype_manual(values = c("solid", "dashed")) +
  scale_x_continuous(breaks = seq(10000, 16000, 2000),
                     labels = function(x) format(x, big.mark = ",", trim = TRUE)) +
  scale_y_continuous(breaks = seq(-0.04, 0.04, 0.02),
                     labels = c("-0.04", "-0.02", "0", "0.02", "0.04")) +
  coord_cartesian(ylim = c(-0.042, 0.042)) +
  labs(x = "Threshold", y = "Treatment effect") +
  theme_stata +
  theme(panel.grid.major.y = element_line(colour = "grey85", linewidth = 0.3),
        legend.position.inside = c(0.85, 0.6))

p3
save_figure(p3, "figure3.pdf", width = 6.3, height = 4)

# We iterate over varying pre-policy average wage thresholds from £10,000 to 
# £16,000 to re-estimate the DiD profit margin effect for both the actual policy
# period and the placebo period, plotting and exporting the threshold 
# sensitivity curves as Figure 3.

# Extension ----

M_firm <- aggregate(net_pcm ~ regno, data = subset(pp, NMW == 0), FUN = mean)
names(M_firm)[2] <- "M"

ext <- merge(pp, M_firm, by = "regno")
ext$M_NMW <- ext$M * ext$NMW

cat("\nExtension sample: N =", nrow(ext), "| firms =", length(unique(ext$regno)),
    "| dropped firms without pre-NMW year =",
    length(unique(pp$regno)) - length(unique(ext$regno)), "\n")
cat("Average initial margin: treatment group =",
    round(mean(M_firm$M[M_firm$regno %in% ext$regno[ext$ctreat1 == 1]]), 3),
    "| comparison group =",
    round(mean(M_firm$M[M_firm$regno %in% ext$regno[ext$ctreat1 == 0]]), 3), "\n")

e_orig <- did("net_pcm", "ctreat1", "treat1_NMW", "NMW", ext)
e_ext  <- feols(as.formula(paste("net_pcm ~ ctreat1 + treat1_NMW + NMW + M + M_NMW +", controls)),
                data = ext, cluster = ~regno)

labels <- c(labels,
            M     = "Initial margin $M$",
            M_NMW = "$M$ $\\times$ post-NMW")

cat("\nExtension results (profit margin):\n")
print(etable(a_p, e_orig, e_ext, keep = c("%treat1_NMW", "%^M"), dict = labels,
             signif.code = sig, digits = "r3", fitstat = ~ n))

etable(a_p, e_orig, e_ext, keep = c("%treat1_NMW", "%^M"), dict = labels,
       signif.code = sig, digits = "r3", fitstat = ~ n,
       tex = TRUE, file = file.path(tab_dir, "table4_extension.tex"), replace = TRUE)

# We test whether the profit effect is driven by mean reversion. Low-wage firms
# start with much higher profit margins, so part of their decline after 1999
# could have happened anyway. We add each firm's pre-NMW average margin (M) and
# its interaction with the post-NMW dummy to the main DiD regression. The
# coefficient on M x post-NMW captures mean reversion; the coefficient on
# low-wage firm x post-NMW is then the NMW effect net of mean reversion.
# Column (2) re-estimates the original model on the same sample for comparison.