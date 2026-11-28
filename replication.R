###############################################################################
##  Replication code for
##  Faizi, Waris Ahmad. 2026. "From Perk to Norm: The Diffusion of Remote Work
##  and the Divergence of Its Satisfaction and Pay." Social Currents.
##  https://doi.org/10.1177/23294965261509512
##
##  Data: GSS cumulative file 1972-2024 (gss7224_r2.sas7bdat), from
##  https://gss.norc.org/get-the-data, placed in the data/ folder.
##  Run from the repository folder: source("replication.R")
##  Tables go to output/tables and figures to output/figures, numbered as in
##  the paper and the supplement.
###############################################################################

rm(list = ls())

## ---- 0. Packages and folders ----------------------------------------------
pkgs <- c("haven", "dplyr", "tidyr", "survey", "MASS", "brant",
          "ggplot2", "scales", "lavaan", "semTools")
missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing_pkgs)) install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
invisible(lapply(pkgs, library, character.only = TRUE))

options(survey.lonely.psu = "adjust")
dir.create("output/tables",  recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
TBL <- "output/tables"; FIG <- "output/figures"

data_file <- "data/gss7224_r2.sas7bdat"
if (!file.exists(data_file)) data_file <- "../GSS_sas_r2_1972-2024/gss7224_r2.sas7bdat"
if (!file.exists(data_file)) stop("GSS file not found. Put gss7224_r2.sas7bdat in the data/ folder (see the header of this script).")

star <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .10, "+", ""))))
save_tab <- function(df, name) write.csv(df, file.path(TBL, paste0(name, ".csv")), row.names = FALSE)
save_fig <- function(p, name, w, h) ggsave(file.path(FIG, paste0(name, ".png")), p, width = w, height = h, dpi = 300)
section <- function(txt) cat("\n\n==== ", txt, " ====\n", sep = "")

## ---- 1. Read the GSS and build the regression sample -----------------------
raw <- read_sas(data_file)

qwl_waves <- c(2002, 2006, 2010, 2014, 2018, 2022)

d <- raw %>%
  filter(YEAR %in% qwl_waves, WRKHOME %in% 1:6) %>%
  transmute(
    YEAR,
    wt     = ifelse(YEAR >= 2021, WTSSPS, WTSSALL),
    vstrat = VSTRAT, vpsu = VPSU,

    ## remote-work intensity: WRKHOME runs 1 (never) to 6 (mainly at home)
    remote_raw = WRKHOME,
    remote_c   = WRKHOME - 1,
    remote3 = factor(dplyr::case_when(
        WRKHOME == 1          ~ "None",
        WRKHOME %in% c(2,3,4) ~ "Occasional",
        WRKHOME %in% c(5,6)   ~ "Regular"),
        levels = c("None","Occasional","Regular")),
    remote6    = factor(WRKHOME, levels = 1:6),
    any_remote = ifelse(WRKHOME > 1, 1L, 0L),
    regrem     = ifelse(WRKHOME >= 5, 1L, 0L),

    ## 2022 wave versus the five pre-pandemic waves
    period = factor(ifelse(YEAR == 2022, "Post", "Pre"), levels = c("Pre","Post")),
    post   = ifelse(YEAR == 2022, 1L, 0L),

    ## reason for working at home (asked of home workers only)
    why_home = factor(dplyr::case_when(
        WHYWKHME == 1 ~ "Wants to",
        WHYWKHME == 2 ~ "Has to keep up",
        WHYWKHME == 3 ~ "Home business",
        WHYWKHME == 4 ~ "Other"),
        levels = c("Wants to","Has to keep up","Home business","Other")),

    ## outcomes, recoded so that higher means better
    jobsat = factor(dplyr::recode(SATJOB, `1`=4,`2`=3,`3`=2,`4`=1), ordered = TRUE),
    finsat = factor(dplyr::recode(SATFIN, `1`=3,`2`=2,`3`=1),       ordered = TRUE),
    happy  = factor(dplyr::recode(HAPPY,  `1`=3,`2`=2,`3`=1),       ordered = TRUE),
    health = factor(dplyr::recode(HEALTH, `1`=4,`2`=3,`3`=2,`4`=1), ordered = TRUE),

    ## controls
    female   = ifelse(SEX == 2, 1, ifelse(SEX == 1, 0, NA)),
    nonwhite = ifelse(RACE == 1, 0, ifelse(RACE %in% c(2,3), 1, NA)),
    educ     = ifelse(EDUC >= 0 & EDUC <= 20, EDUC, NA),
    college  = ifelse(educ >= 16, 1, 0),
    age      = ifelse(AGE >= 18 & AGE <= 89, AGE, NA), age10 = age/10,
    married  = ifelse(MARITAL == 1, 1, ifelse(!is.na(MARITAL), 0, NA)),
    realinc  = ifelse(REALINC > 0, REALINC, NA), loginc = log(realinc),
    class_   = factor(ifelse(CLASS %in% 1:4, CLASS, NA),
                      levels = 1:4, labels = c("Lower","Working","Middle","Upper")),
    region   = factor(REGION),
    prestige = ifelse(PRESTG10 >= 0 & PRESTG10 <= 100, PRESTG10, NA),
    hrs      = ifelse(HRS1 >= 0 & HRS1 <= 89, HRS1, NA),
    childs   = ifelse(CHILDS >= 0 & CHILDS <= 8, CHILDS, NA),
    parttime = ifelse(hrs < 35, 1, ifelse(hrs >= 35, 0, NA)),
    selfemp  = ifelse(WRKSLF == 1, 1, ifelse(WRKSLF == 2, 0, NA)),
    govt_raw = dplyr::coalesce(
         ifelse(WRKGOVT  %in% c(1,2), WRKGOVT,  NA_real_),
         ifelse(WRKGOVT1 %in% c(1,2), WRKGOVT1, NA_real_),
         ifelse(WRKGOVT2 %in% c(1,2), WRKGOVT2, NA_real_)),
    govt     = ifelse(govt_raw == 1, 1, ifelse(govt_raw == 2, 0, NA)),
    mustwork = ifelse(MUSTWORK == 1, 1, ifelse(MUSTWORK == 2, 0, NA)),

    ## variables for the robustness and mechanism analyses (2002 was fully in person)
    inperson = ifelse(is.na(MODE) | MODE == 1, 1L, 0L),
    logearn  = ifelse(!is.na(CONRINC) & CONRINC > 0, log(CONRINC), NA),
    parent   = ifelse(!is.na(childs) & childs > 0, 1L, ifelse(childs == 0, 0L, NA)),
    occ10    = ifelse(OCC10 > 0, OCC10, NA),
    indus10  = ifelse(INDUS10 > 0, INDUS10, NA),
    occgrp = factor(dplyr::case_when(
        occ10 >= 10   & occ10 <= 3540 ~ "Mgmt/Prof",
        occ10 >= 3600 & occ10 <= 4650 ~ "Service",
        occ10 >= 4700 & occ10 <= 5940 ~ "Sales/Office",
        occ10 >= 6000 & occ10 <= 7630 ~ "NatRes/Constr/Maint",
        occ10 >= 7700 & occ10 <= 9750 ~ "Production/Transport",
        TRUE ~ NA_character_))
  )
d$prestige_z <- as.numeric(scale(d$prestige))
d$yearf <- factor(d$YEAR)

core_ctrls <- c("female","nonwhite","educ","age10","married","loginc","class_",
                "region","prestige_z","childs","parttime","selfemp","govt","mustwork")
ctrl_rhs <- "female + nonwhite + educ + age10 + married + loginc + class_ +
             region + prestige_z + childs + parttime + selfemp + govt + mustwork"
ctrl_noinc <- gsub("loginc \\+ ", "", ctrl_rhs)

mk_sample <- function(dv)
  d %>% filter(!is.na(.data[[dv]]), !is.na(remote_c), !is.na(period), !is.na(wt),
               if_all(all_of(core_ctrls), ~ !is.na(.)))
mk_des <- function(dat) svydesign(ids = ~vpsu, strata = ~interaction(YEAR, vstrat),
                                  weights = ~wt, data = dat, nest = TRUE)

d_job <- mk_sample("jobsat"); d_fin <- mk_sample("finsat")
d_hap <- mk_sample("happy");  d_hea <- mk_sample("health")
des_job <- mk_des(d_job); des_fin <- mk_des(d_fin)
des_hap <- mk_des(d_hap); des_hea <- mk_des(d_hea)

section("Analytic samples")
cat("Job satisfaction:", nrow(d_job), " Financial satisfaction:", nrow(d_fin),
    " Happiness:", nrow(d_hap), " Self-rated health:", nrow(d_hea), "\n")

or_row <- function(model, term, label){
  b <- coef(model)[term]; se <- sqrt(diag(vcov(model)))[term]
  data.frame(analysis = label, term = term, OR = round(exp(b), 3),
             lo = round(exp(b - 1.96*se), 3), hi = round(exp(b + 1.96*se), 3),
             p = signif(2*pnorm(-abs(b/se)), 3), row.names = NULL)
}
b_row <- function(model, term, label){
  b <- coef(model)[term]; se <- sqrt(diag(vcov(model)))[term]
  data.frame(analysis = label, term = term, b = round(b, 4),
             lo = round(b - 1.96*se, 4), hi = round(b + 1.96*se, 4),
             p = signif(2*pnorm(-abs(b/se)), 3), row.names = NULL)
}

## ---- 2. Table 1: weighted descriptive statistics ---------------------------
section("Table 1")
remp <- coef(svymean(~remote3, des_job)) * 100
binv <- sapply(c("female","nonwhite","married","college","parttime","selfemp","govt","mustwork"),
               function(v) as.numeric(coef(svymean(reformulate(v), des_job))[1]) * 100)
postp <- as.numeric(coef(svymean(~post, des_job))[1]) * 100
very  <- as.numeric(coef(svymean(~I(jobsat == 4), des_job))[1]) * 100
clsp  <- coef(svymean(~class_, des_job, na.rm = TRUE)) * 100
cmn   <- sapply(c("age","educ","loginc","prestige","childs","hrs"),
                function(v) as.numeric(coef(svymean(reformulate(v), des_job, na.rm = TRUE))[1]))
csd   <- sapply(c("age","educ","loginc","prestige","childs","hrs"),
                function(v) sqrt(as.numeric(coef(svyvar(reformulate(v), des_job, na.rm = TRUE)))))
t1 <- data.frame(
  Variable = c("Remote-work intensity","  Never works at home (%)","  Occasional (%)","  Regular (%)",
               "2022 wave (%)","Very satisfied with job (%)",
               "Female (%)","Non-White (%)","Married (%)","College degree or higher (%)",
               "Part-time (%)","Self-employed (%)","Government employee (%)","Must work to make ends meet (%)",
               "Subjective social class","  Lower class (%)","  Working class (%)","  Middle class (%)","  Upper class (%)",
               "Age (years)","Education (years)","Log family income","Occupational prestige score",
               "Number of children","Weekly work hours"),
  Mean_or_pct = c("", sprintf("%.1f",remp[1]), sprintf("%.1f",remp[2]), sprintf("%.1f",remp[3]),
         sprintf("%.1f",postp), sprintf("%.1f",very),
         sprintf("%.1f",binv["female"]), sprintf("%.1f",binv["nonwhite"]), sprintf("%.1f",binv["married"]),
         sprintf("%.1f",binv["college"]), sprintf("%.1f",binv["parttime"]), sprintf("%.1f",binv["selfemp"]),
         sprintf("%.1f",binv["govt"]), sprintf("%.1f",binv["mustwork"]),
         "", sprintf("%.1f",clsp[1]), sprintf("%.1f",clsp[2]), sprintf("%.1f",clsp[3]), sprintf("%.1f",clsp[4]),
         sprintf("%.1f",cmn["age"]), sprintf("%.1f",cmn["educ"]), sprintf("%.2f",cmn["loginc"]),
         sprintf("%.1f",cmn["prestige"]), sprintf("%.2f",cmn["childs"]), sprintf("%.1f",cmn["hrs"])),
  SD = c(rep("",19),
         sprintf("%.1f",csd["age"]), sprintf("%.1f",csd["educ"]), sprintf("%.2f",csd["loginc"]),
         sprintf("%.1f",csd["prestige"]), sprintf("%.2f",csd["childs"]), sprintf("%.1f",csd["hrs"])),
  stringsAsFactors = FALSE)
print(t1, row.names = FALSE); cat("N =", nrow(d_job), "\n")
save_tab(t1, "Table1")

## ---- 3. Table 2: proportional-odds models with the remote by 2022 interaction
section("Table 2")
mJx <- svyolr(as.formula(paste("jobsat ~ remote_c * post +", ctrl_rhs)), design = des_job)
mFx <- svyolr(as.formula(paste("finsat ~ remote_c * post +", ctrl_rhs)), design = des_fin)
mHx <- svyolr(as.formula(paste("happy  ~ remote_c * post +", ctrl_rhs)), design = des_hap)
mSx <- svyolr(as.formula(paste("health ~ remote_c * post +", ctrl_rhs)), design = des_hea)

t2_terms <- c(remote_c = "Remote-work intensity (per step)", post = "2022 wave (vs. pre-2022)",
              `remote_c:post` = "Remote-work intensity x 2022 wave",
              selfemp = "Self-employed (vs. private)", govt = "Government (vs. private)",
              prestige_z = "Occupational prestige (per SD)", female = "Female", nonwhite = "Non-White",
              educ = "Education (years)", age10 = "Age (per 10 years)", married = "Married",
              loginc = "Log family income", childs = "Number of children", parttime = "Part-time",
              mustwork = "Must work to make ends meet")
or_cell <- function(m, term){
  b <- coef(m)[term]; se <- sqrt(diag(vcov(m)))[term]; p <- 2*pnorm(-abs(b/se))
  sprintf("%.3f%s (%.3f)", exp(b), star(p), exp(b)*se)
}
t2 <- data.frame(Variable = unname(t2_terms),
  `Job satisfaction`       = sapply(names(t2_terms), or_cell, m = mJx),
  `Financial satisfaction` = sapply(names(t2_terms), or_cell, m = mFx),
  Happiness                = sapply(names(t2_terms), or_cell, m = mHx),
  `Self-rated health`      = sapply(names(t2_terms), or_cell, m = mSx),
  check.names = FALSE, row.names = NULL)
t2 <- rbind(t2, data.frame(Variable = "N", `Job satisfaction` = nrow(d_job),
  `Financial satisfaction` = nrow(d_fin), Happiness = nrow(d_hap), `Self-rated health` = nrow(d_hea),
  check.names = FALSE))
print(t2, row.names = FALSE)
save_tab(t2, "Table2")

cat("\nInteraction term with 95% confidence interval\n")
print(rbind(or_row(mJx, "remote_c:post", "Job satisfaction"), or_row(mFx, "remote_c:post", "Financial satisfaction"),
            or_row(mHx, "remote_c:post", "Happiness"), or_row(mSx, "remote_c:post", "Self-rated health")))
cat(sprintf("\nJob satisfaction, per-step odds ratio in 2022 (product of the two odds ratios): %.3f\n",
            exp(coef(mJx)["remote_c"]) * exp(coef(mJx)["remote_c:post"])))

## Brant test of the proportional-odds assumption
section("Brant test, job satisfaction")
po_check <- tryCatch({
  pj <- MASS::polr(jobsat ~ remote3 + period + female + nonwhite + educ + age10 +
                   married + loginc + class_ + prestige_z + childs + parttime +
                   selfemp + govt + mustwork,
                   data = d_job, weights = wt, Hess = TRUE)
  brant::brant(pj)
}, error = function(e) message("Brant test skipped: ", e$message))

## ---- 4. Figure 1 and Tables S11 and S12: prevalence by year ----------------
section("Tables S11 and S12")
prev <- svyby(~remote3, ~YEAR, des_job, svymean, na.rm = TRUE)
prevl <- prev %>% tidyr::pivot_longer(starts_with("remote3"), names_to = "cat", values_to = "p") %>%
  filter(!grepl("^se", cat)) %>%
  mutate(cat = factor(gsub("remote3","",cat), levels = c("None","Occasional","Regular")))
tS11 <- round(100 * prop.table(svytable(~ YEAR + remote3, des_job), 1), 1)
tS12 <- round(100 * prop.table(svytable(~ YEAR + remote6, des_job), 1), 1)
print(tS11); print(tS12)
save_tab(as.data.frame.matrix(tS11) %>% tibble::rownames_to_column("Year"), "TableS11")
save_tab(as.data.frame.matrix(tS12) %>% tibble::rownames_to_column("Year"), "TableS12")

pal3 <- c(None = "#999999", Occasional = "#56B4E9", Regular = "#0072B2")
per_pal <- c(Pre = "#0072B2", Post = "#D55E00")
theme_journal <- theme_classic(base_size = 11, base_family = "sans") +
  theme(plot.title    = element_text(size = 12, hjust = 0, margin = margin(b = 4)),
        plot.subtitle = element_text(size = 10, colour = "grey35", hjust = 0, margin = margin(b = 8)),
        axis.title = element_text(size = 11), axis.text = element_text(size = 10, colour = "grey20"),
        legend.position = "top", legend.title = element_text(size = 10), legend.text = element_text(size = 10),
        panel.grid.major.y = element_line(colour = "grey92", linewidth = 0.4),
        strip.text = element_text(size = 11, face = "bold"), strip.background = element_blank())

pF1 <- ggplot(prevl, aes(YEAR, p, fill = cat)) +
  geom_area(alpha = .9, colour = "white", linewidth = .3) +
  scale_fill_manual(values = pal3, name = "Remote-work intensity") +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_x_continuous(breaks = qwl_waves) +
  labs(title = "Remote-work frequency among U.S. workers, 2002 to 2022",
       subtitle = "Weighted share of U.S. workers by how often they work at home",
       x = NULL, y = "Share of workers") + theme_journal
save_fig(pF1, "Figure1", 8.5, 5)

## ---- 5. Figure 2 and Table S6: wave-specific premium, pre-trend, placebo ---
section("Figure 2: wave-specific odds ratios")
wave_prem <- do.call(rbind, lapply(qwl_waves, function(y){
  ds <- mk_des(d_job %>% dplyr::filter(YEAR == y))
  m  <- svyolr(as.formula(paste("jobsat ~ remote_c +", ctrl_rhs)), design = ds)
  b <- coef(m)["remote_c"]; se <- sqrt(diag(vcov(m)))["remote_c"]
  data.frame(YEAR = y, OR = exp(b), lo = exp(b - 1.96*se), hi = exp(b + 1.96*se)) }))
print(wave_prem %>% mutate(across(-YEAR, ~ round(.x, 3))), row.names = FALSE)
pF5 <- ggplot(wave_prem, aes(YEAR, OR)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey55") +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#0072B2", alpha = .15) +
  geom_line(colour = "#0072B2", linewidth = .9) +
  geom_point(colour = "#0072B2", size = 2.6) +
  scale_x_continuous(breaks = qwl_waves) +
  labs(title = "Remote-work job-satisfaction association by survey wave, 2002 to 2022",
       subtitle = "Wave-specific odds ratios per one-step increase in remote-work intensity, with 95% confidence intervals",
       x = NULL, y = "Job-satisfaction odds ratio per step in remote work") + theme_journal
save_fig(pF5, "Figure2", 9, 5)

section("Table S6")
mWave <- svyolr(as.formula(paste("jobsat ~ remote_c*yearf +", ctrl_rhs)), design = des_job)
ix <- grep("^remote_c:yearf", names(coef(mWave)), value = TRUE)
cat("Wave-specific interactions (reference 2002)\n")
print(data.frame(term = ix, OR = round(exp(unname(coef(mWave)[ix])), 3),
      p = signif(2*pnorm(-abs(unname(coef(mWave)[ix])/sqrt(diag(vcov(mWave))[ix]))), 3), row.names = NULL))
pre_ix <- grep("yearf20(06|10|14|18)$", ix, value = TRUE)
b <- coef(mWave)[pre_ix]; V <- vcov(mWave)[pre_ix, pre_ix]
Wpre <- as.numeric(t(b) %*% solve(V) %*% b)
cat(sprintf("Joint Wald test, pre-2022 interactions equal: chi2(%d) = %.2f, p = %.3f\n",
            length(pre_ix), Wpre, pchisq(Wpre, length(pre_ix), lower.tail = FALSE)))
d_pl <- d_job %>% filter(YEAR <= 2018) %>% mutate(post18 = ifelse(YEAR == 2018, 1L, 0L))
mPl <- svyolr(as.formula(paste("jobsat ~ remote_c*post18 +", ctrl_rhs)), design = mk_des(d_pl))
cat("Placebo break at 2018, pre-2022 data only\n")
print(or_row(mPl, "remote_c:post18", "placebo 2018"))
tS6 <- data.frame(Test = c("Joint Wald: pre-2022 wave-specific interactions equal", "Placebo break at 2018"),
                  Statistic = c(sprintf("chi2(%d) = %.2f", length(pre_ix), Wpre),
                                sprintf("OR = %.3f", exp(coef(mPl)["remote_c:post18"]))),
                  p = c(round(pchisq(Wpre, length(pre_ix), lower.tail = FALSE), 3),
                        or_row(mPl, "remote_c:post18", "")$p))
save_tab(tS6, "TableS6")

## ---- 6. Figure 3 and Table S8: satisfaction and income -----------------------
section("Table S8: respondent earnings")
d_inc <- d %>% filter(!is.na(loginc), !is.na(remote_c), !is.na(period), !is.na(wt),
                      if_all(all_of(setdiff(core_ctrls,"loginc")), ~ !is.na(.)))
des_inc <- mk_des(d_inc)
mEconX <- svyglm(as.formula(paste("loginc ~ remote_c * post +", ctrl_noinc)), design = des_inc)
cat("Log family income, remote by 2022 interaction (used in Figure 3)\n")
print(b_row(mEconX, "remote_c:post", "log family income"))

d_earn <- d %>% filter(!is.na(logearn), !is.na(remote_c), !is.na(wt),
                       if_all(all_of(setdiff(core_ctrls, "loginc")), ~ !is.na(.)))
mEarn <- svyglm(as.formula(paste("logearn ~ remote_c*post +", ctrl_noinc)),
                design = mk_des(d_earn), family = gaussian())
tS8 <- b_row(mEarn, "remote_c:post", "log respondent earnings (CONRINC)"); tS8$N <- nrow(d_earn)
print(tS8); save_tab(tS8, "TableS8")

fill_ctrls <- function(nd, ref){
  nd$female<-mean(ref$female); nd$nonwhite<-mean(ref$nonwhite); nd$educ<-mean(ref$educ)
  nd$age10<-mean(ref$age10); nd$married<-mean(ref$married); nd$loginc<-mean(ref$loginc)
  nd$prestige_z<-0; nd$childs<-mean(ref$childs); nd$parttime<-mean(ref$parttime)
  nd$selfemp<-mean(ref$selfemp); nd$govt<-mean(ref$govt); nd$mustwork<-mean(ref$mustwork)
  nd$class_<-factor("Working", levels=levels(ref$class_))
  nd$region<-factor(names(sort(table(ref$region), decreasing=TRUE))[1], levels=levels(ref$region)); nd }
pp_pal <- c("Pre-2022 (2002-2018)"="#0072B2","2022"="#D55E00")

ndg <- fill_ctrls(expand.grid(remote_c=0:5, post=c(0,1)), des_job$variables)
prJ <- predict(mJx, newdata=ndg, type="probs"); ndg$pjob <- prJ[, ncol(prJ)]
ndg$incpred <- as.numeric(predict(mEconX, newdata=ndg, type="response"))
base0 <- tapply(ndg$incpred, ndg$post, function(z) z[1])
ndg$incgap <- ndg$incpred - base0[as.character(ndg$post)]
ndg$Period <- factor(ifelse(ndg$post==1,"2022","Pre-2022 (2002-2018)"), levels=names(pp_pal))
g6 <- rbind(
  data.frame(remote_c=ndg$remote_c, Period=ndg$Period, value=ndg$pjob,
             panel="Predicted probability very satisfied with job"),
  data.frame(remote_c=ndg$remote_c, Period=ndg$Period, value=ndg$incgap,
             panel="Predicted log family-income difference vs. never-remote"))
g6$panel <- factor(g6$panel, levels=c("Predicted probability very satisfied with job",
                                      "Predicted log family-income difference vs. never-remote"))
pF6 <- ggplot(g6, aes(remote_c, value, colour=Period)) +
  geom_line(linewidth=.9) + geom_point(size=2.2) + facet_wrap(~panel, scales="free_y") +
  scale_colour_manual(values=pp_pal, name=NULL) + scale_x_continuous(breaks=0:5) +
  labs(title="Predicted job satisfaction and family income by remote-work intensity, pre-2022 vs. 2022",
       subtitle="Model-predicted values by remote-work intensity, pre-2022 vs. 2022 (controls at sample means)",
       x="Remote-work intensity (0 = never to 5 = mainly at home)", y="Predicted value") + theme_journal
save_fig(pF6, "Figure3", 10, 4.6)
cat("\nValues plotted in Figure 3\n"); print(g6 %>% mutate(value = round(value, 4)), row.names = FALSE)

## ---- 7. Figures S1 and S2: categorical and period-specific models ------------
section("Categorical interactions (Table S12 note) and Figure S1")
mJc <- svyolr(as.formula(paste("jobsat ~ remote3*post +", ctrl_rhs)), design = des_job)
mFc <- svyolr(as.formula(paste("finsat ~ remote3*post +", ctrl_rhs)), design = des_fin)
mHc <- svyolr(as.formula(paste("happy  ~ remote3*post +", ctrl_rhs)), design = des_hap)
mSc <- svyolr(as.formula(paste("health ~ remote3*post +", ctrl_rhs)), design = des_hea)
cat_int <- function(m, lab) rbind(or_row(m, "remote3Occasional:post", lab), or_row(m, "remote3Regular:post", lab))
print(rbind(cat_int(mJc,"Job satisfaction"), cat_int(mFc,"Financial satisfaction"),
            cat_int(mHc,"Happiness"), cat_int(mSc,"Self-rated health")))
mJ6 <- svyolr(as.formula(paste("jobsat ~ remote6*post +", ctrl_rhs)), design = des_job)
ix6 <- grep("^remote6.*:post$", names(coef(mJ6)), value = TRUE)
cat("Six-level specification, job satisfaction (reference: never)\n")
print(data.frame(term = ix6, OR = round(exp(coef(mJ6)[ix6]),3),
                 p = signif(2*pnorm(-abs(coef(mJ6)[ix6]/sqrt(diag(vcov(mJ6))[ix6]))),3), row.names = NULL))

pp_grid <- function(model, des, lab){
  ref <- des$variables
  nd <- expand.grid(remote3 = levels(ref$remote3), period = levels(ref$period))
  nd$post <- ifelse(nd$period == "Post", 1L, 0L); nd$remote_c <- 0
  nd <- fill_ctrls(nd, ref)
  pr <- predict(model, newdata = nd, type = "probs")
  nd$p_top <- pr[, ncol(pr)]; nd$outcome <- lab; nd
}
gridall <- rbind(pp_grid(mJc, des_job, "Job satisfaction"), pp_grid(mFc, des_fin, "Financial satisfaction"),
                 pp_grid(mHc, des_hap, "Happiness"),        pp_grid(mSc, des_hea, "Self-rated health"))
gridall$outcome <- factor(gridall$outcome,
  levels = c("Job satisfaction","Financial satisfaction","Happiness","Self-rated health"))
pF2 <- ggplot(gridall, aes(remote3, p_top, colour = period, group = period)) +
  geom_line(linewidth = 0.9) + geom_point(size = 2.2) +
  facet_wrap(~outcome, scales = "free_y", nrow = 1) +
  scale_colour_manual(values = per_pal, labels = c(Pre = "Pre-2022 (2002-2018)", Post = "2022"), name = NULL) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "Well-being by remote-work intensity and period",
       subtitle = "Adjusted probability of the highest well-being category, by remote intensity and period",
       x = "Remote-work intensity", y = "Adjusted predicted probability") + theme_journal
save_fig(pF2, "FigureS1", 11, 4.6)

section("Figure S2: per-step odds ratios by period")
period_or <- function(dv, des){
  m_pre  <- svyolr(as.formula(paste(dv, "~ remote_c +", ctrl_rhs)), design = subset(des, period == "Pre"))
  m_post <- svyolr(as.formula(paste(dv, "~ remote_c +", ctrl_rhs)), design = subset(des, period == "Post"))
  g <- function(m){ b<-unname(coef(m)["remote_c"]); se<-unname(sqrt(diag(vcov(m)))["remote_c"])
                    c(OR=exp(b), lo=exp(b-1.96*se), hi=exp(b+1.96*se), p=2*pnorm(-abs(b/se))) }
  rbind(Pre = g(m_pre), Post = g(m_post))
}
or_by_period <- do.call(rbind, lapply(
  list(c("jobsat","Job satisfaction","des_job"), c("finsat","Financial satisfaction","des_fin"),
       c("happy","Happiness","des_hap"), c("health","Self-rated health","des_hea")),
  function(x){ tab <- period_or(x[1], get(x[3]))
    data.frame(outcome = x[2], period = rownames(tab), tab, row.names = NULL) }))
print(or_by_period %>% mutate(across(c(OR, lo, hi), ~ round(.x, 3)), p = signif(p, 3)), row.names = FALSE)
or_by_period$period <- factor(or_by_period$period, levels = c("Pre","Post"))
or_by_period$outcome <- factor(or_by_period$outcome,
  levels = rev(c("Job satisfaction","Financial satisfaction","Happiness","Self-rated health")))
pF3 <- ggplot(or_by_period, aes(OR, outcome, colour = period)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey55") +
  geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(width = .55), linewidth = .6, fatten = 2.4) +
  scale_colour_manual(values = per_pal, labels = c(Pre="Pre-2022 (2002-2018)", Post="2022"), name = NULL) +
  labs(title = "Per-step odds ratio of remote-work intensity, pre-2022 vs. 2022",
       subtitle = "Odds ratio per one-step increase in remote-work frequency (95% CI)",
       x = "Odds ratio (95% CI)", y = NULL) + theme_journal +
  theme(panel.grid.major.x = element_line(colour="grey92", linewidth=.4), panel.grid.major.y = element_blank())
save_fig(pF3, "FigureS2", 8.5, 4.8)

## ---- 8. Figure S3: reasons for working at home -------------------------------
hw <- d %>% filter(remote_raw > 1, !is.na(why_home), !is.na(wt))
why_comp <- svyby(~why_home, ~period, mk_des(hw), svymean, na.rm = TRUE)
whyl <- why_comp %>% tidyr::pivot_longer(starts_with("why_home"), names_to = "reason", values_to = "p") %>%
  filter(!grepl("^se", reason)) %>%
  mutate(reason = factor(gsub("why_home","",reason), levels = c("Wants to","Has to keep up","Home business","Other")))
pF4 <- ggplot(whyl, aes(period, p, fill = reason)) +
  geom_col(width = .65, colour = "white", linewidth = .3, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(p >= .05, paste0(round(p*100),"%"), "")),
            position = position_stack(vjust = .5, reverse = TRUE), size = 3, colour = "white") +
  scale_fill_manual(values = c("Wants to"="#0072B2","Has to keep up"="#D55E00",
                               "Home business"="#009E73","Other"="#BBBBBB"), name = "Reason works at home") +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_x_discrete(labels = c(Pre = "Pre-2022 (2002-2018)", Post = "2022")) +
  labs(title = "Stated reasons for working at home, pre-2022 vs. 2022",
       subtitle = "Weighted composition of stated reasons among workers who work at home",
       x = NULL, y = "Share of home workers") + theme_journal + theme(panel.grid.major.y = element_blank())
save_fig(pF4, "FigureS3", 7.5, 5)

## ---- 9. Composition of the remote workforce and alternative explanations ------
section("Composition of remote workers, pre-2022 and 2022")
comp_rows <- list()
for (grp in c("any_remote","regrem")){
  for (per in c("Pre","Post")){
    sub <- subset(des_job, period == per & get(grp) == 1)
    comp_rows[[paste(grp,per)]] <- data.frame(
      Group = ifelse(grp=="any_remote","Any remote","Regular remote"), Period = per,
      College = 100*coef(svymean(~college, sub, na.rm=TRUE))[1],
      Prestige_z = coef(svymean(~prestige_z, sub, na.rm=TRUE))[1],
      Education = coef(svymean(~educ, sub, na.rm=TRUE))[1],
      Government = 100*coef(svymean(~govt, sub, na.rm=TRUE))[1],
      Self_employed = 100*coef(svymean(~selfemp, sub, na.rm=TRUE))[1])
  }
}
comp <- do.call(rbind, comp_rows); rownames(comp) <- NULL
print(comp %>% mutate(across(where(is.numeric), ~ round(.x, 2))), row.names = FALSE)
save_tab(comp, "composition_remote_workers")

section("Three-way interactions and education-stratified models, job satisfaction")
mJ3     <- svyolr(as.formula(paste("jobsat ~ remote_c*post*college +", ctrl_rhs)), design = des_job)
mJ3pres <- svyolr(as.formula(paste("jobsat ~ remote_c*post*prestige_z +", ctrl_rhs)), design = des_job)
print(rbind(or_row(mJ3, "remote_c:post:college", "remote by 2022 by college"),
            or_row(mJ3pres, "remote_c:post:prestige_z", "remote by 2022 by prestige")))
strat <- list()
for (cv in c(1,0)){
  ms <- svyolr(as.formula(paste("jobsat ~ remote_c*post +", ctrl_rhs)),
               design = mk_des(d_job %>% filter(college == cv)))
  strat[[length(strat)+1]] <- rbind(or_row(ms, "remote_c", ifelse(cv==1,"college","no college")),
                                    or_row(ms, "remote_c:post", ifelse(cv==1,"college","no college")))
}
print(do.call(rbind, strat))

section("Three-way interactions and education-stratified models, log family income")
mInc3col  <- svyglm(as.formula(paste("loginc ~ remote_c*post*college +", ctrl_noinc)), design = des_inc)
mInc3pres <- svyglm(as.formula(paste("loginc ~ remote_c*post*prestige_z +",
                    gsub("prestige_z \\+ ", "", ctrl_noinc))), design = des_inc)
print(rbind(b_row(mInc3col, "remote_c:post:college", "remote by 2022 by college"),
            b_row(mInc3pres, "remote_c:post:prestige_z", "remote by 2022 by prestige")))
for (cv in c(1,0)){
  mi <- svyglm(as.formula(paste("loginc ~ remote_c*post +", ctrl_noinc)),
               design = mk_des(d_inc %>% filter(college == cv)))
  print(b_row(mi, "remote_c:post", ifelse(cv==1,"college","no college")))
}

## Figure S4: predicted job satisfaction by education group
nd3 <- fill_ctrls(expand.grid(remote_c=0:5, post=c(0,1), college=c(0,1)), des_job$variables)
pr3 <- predict(mJ3, newdata=nd3, type="probs"); nd3$p_top <- pr3[, ncol(pr3)]
nd3$Period <- factor(ifelse(nd3$post==1,"2022","Pre-2022 (2002-2018)"), levels=names(pp_pal))
nd3$Education <- ifelse(nd3$college==1,"College degree or higher","No college degree")
pF7 <- ggplot(nd3, aes(remote_c, p_top, colour=Period)) +
  geom_line(linewidth=.9) + geom_point(size=2.2) + facet_wrap(~Education) +
  scale_colour_manual(values=pp_pal, name=NULL) + scale_x_continuous(breaks=0:5) +
  scale_y_continuous(labels=percent_format(accuracy=1)) +
  labs(title="Predicted job satisfaction by remote-work intensity, period, and education",
       subtitle="Predicted probability of being very satisfied with one's job, by remote-work intensity and period",
       x="Remote-work intensity (0 = never to 5 = mainly at home)", y="Predicted probability very satisfied") + theme_journal
save_fig(pF7, "FigureS4", 9.5, 4.6)

## ---- 10. Table S5: survey mode, employees only, occupation and industry -----
section("Table S5")
mMode <- svyolr(as.formula(paste("jobsat ~ remote_c*post + inperson +", ctrl_rhs)), design = des_job)
d_ip <- d_job %>% filter(inperson == 1)
mIP <- svyolr(as.formula(paste("jobsat ~ remote_c*post +", ctrl_rhs)), design = mk_des(d_ip))
d22 <- d_job %>% filter(YEAR == 2022)
des22 <- svydesign(ids=~vpsu, strata=~vstrat, weights=~wt, data=d22, nest=TRUE)
m22 <- svyolr(as.formula(paste("jobsat ~ remote_c*inperson +", ctrl_rhs)), design = des22)
d_emp <- d_job %>% filter(selfemp == 0)
mEmp <- svyolr(as.formula(paste("jobsat ~ remote_c*post +", ctrl_rhs)), design = mk_des(d_emp))
d_occ <- d_job %>% filter(!is.na(occgrp), !is.na(indus10))
d_occ$indgrp <- factor(cut(d_occ$indus10, breaks = c(0,290,490,690,1290,2090,2690,
                     3290,3990,4590,5790,6390,6780,7790,8290,8470,8690,9290,9590,9890,9999),
                     labels = FALSE))
mOcc <- svyolr(as.formula(paste("jobsat ~ remote_c*post + occgrp + indgrp +", ctrl_rhs)), design = mk_des(d_occ))
tS5 <- rbind(or_row(mJx,  "remote_c:post", "Main model (Table 2)"),
             or_row(mIP,  "remote_c:post", "In-person interviews only"),
             or_row(mEmp, "remote_c:post", "Employees only"),
             or_row(mOcc, "remote_c:post", "Occupation and industry controls added"))
tS5$N <- c(nrow(d_job), nrow(d_ip), nrow(d_emp), nrow(d_occ))
print(tS5); save_tab(tS5, "TableS5")
cat("Supporting checks for survey mode\n")
print(rbind(or_row(mMode, "remote_c:post", "mode indicator added as a control"),
            or_row(m22, "remote_c:inperson", "2022 only, remote by in-person")))

## ---- 11. Table S7: positional tests using occupation groups ----------------
section("Table S7")
prev_tab <- d %>% filter(!is.na(occgrp), !is.na(any_remote), !is.na(wt)) %>%
  group_by(occgrp, YEAR) %>%
  summarise(occ_prev = weighted.mean(any_remote, wt, na.rm = TRUE), .groups = "drop")
cat("Weighted share working at home, by occupation group and year\n")
print(as.data.frame(prev_tab %>% mutate(occ_prev = round(occ_prev, 3))))
d_pos <- d_job %>% filter(!is.na(occgrp)) %>% left_join(prev_tab, by = c("occgrp","YEAR"))
d_pos$occ_prev_c <- d_pos$occ_prev - mean(d_pos$occ_prev, na.rm = TRUE)
des_pos <- mk_des(d_pos)
mPos  <- svyolr(as.formula(paste("jobsat ~ remote_c*occ_prev_c +", ctrl_rhs)), design = des_pos)
mPos2 <- svyolr(as.formula(paste("jobsat ~ remote_c*post + remote_c:occ_prev_c + occ_prev_c +", ctrl_rhs)), design = des_pos)
occ_diff <- prev_tab %>% group_by(occgrp) %>%
  summarise(p_pre = mean(occ_prev[YEAR < 2022]), p_2022 = occ_prev[YEAR == 2022],
            occ_diff = p_2022 - p_pre, .groups = "drop")
print(as.data.frame(occ_diff %>% mutate(across(-occgrp, ~ round(.x, 3)))))
d_dif <- d_job %>% filter(!is.na(occgrp)) %>% left_join(occ_diff, by = "occgrp")
d_dif$occ_diff_z <- as.numeric(scale(d_dif$occ_diff))
mDif <- svyolr(as.formula(paste("jobsat ~ remote_c*post*occ_diff_z +", ctrl_rhs)), design = mk_des(d_dif))
tS7 <- rbind(or_row(mPos, "remote_c:occ_prev_c", "remote by within-occupation prevalence"),
             or_row(mDif, "remote_c:post:occ_diff_z", "remote by 2022 by occupation diffusion"))
print(tS7); save_tab(tS7, "TableS7")
cat("Remote by 2022 after adding the prevalence interaction\n")
print(rbind(or_row(mPos2, "remote_c:post", "remote by 2022"), or_row(mPos2, "remote_c:occ_prev_c", "remote by prevalence")))

## ---- 12. Table S9: gender and parental status -------------------------------
section("Table S9")
mSex <- svyolr(as.formula(paste("jobsat ~ remote_c*post*female +", ctrl_rhs)), design = des_job)
d_par <- d_job %>% filter(!is.na(parent))
mPar <- svyolr(as.formula(paste("jobsat ~ remote_c*post*parent +", ctrl_rhs)), design = mk_des(d_par))
tS9 <- rbind(or_row(mSex, "remote_c:post:female", "Female"), or_row(mPar, "remote_c:post:parent", "Parent"))
print(tS9); save_tab(tS9, "TableS9")

## ---- 13. Structural equation models ---------------------------------------
## 2002 is excluded because its work-attitude, economic and social items are split-ballot
sem_waves <- c(2006, 2010, 2014, 2018, 2022)
rv4 <- function(x) ifelse(x %in% 1:4, 5 - x, NA)
rv3 <- function(x) ifelse(x %in% 1:3, 4 - x, NA)
ds <- raw %>% filter(YEAR %in% sem_waves, WRKHOME %in% 1:6) %>% transmute(
  YEAR,
  wt     = ifelse(YEAR >= 2021, WTSSPS, WTSSALL),
  vpsu   = VPSU, vstrat = VSTRAT,
  remote_c = WRKHOME - 1,
  post     = ifelse(YEAR == 2022, 1L, 0L),
  period   = factor(ifelse(YEAR == 2022, "Post", "Pre"), levels = c("Pre","Post")),
  ## autonomy and skill items
  WKFREEDM = rv4(WKFREEDM), WKDECIDE = rv4(WKDECIDE), MYSKILLS = rv4(MYSKILLS),
  LEARNNEW = rv4(LEARNNEW), OPDEVEL  = rv4(OPDEVEL),
  ## dignity, trust, and safety items
  RESPECT  = rv4(RESPECT),  TRUSTMAN = rv4(TRUSTMAN), PROUDEMP = rv4(PROUDEMP),
  SAFEHLTH = rv4(SAFEHLTH), SAFEFRST = rv4(SAFEFRST), WKSMOOTH = rv4(WKSMOOTH),
  MANVSEMP = ifelse(MANVSEMP %in% 1:5, 6 - MANVSEMP, NA),
  ## job-demand items (raw coding already runs from more to less strain)
  STRESS   = ifelse(STRESS   %in% 1:5, STRESS, NA),
  OVERWORK = ifelse(OVERWORK %in% 1:4, OVERWORK, NA),
  WORKFAST = ifelse(WORKFAST %in% 1:4, WORKFAST, NA),
  ## economic items
  SATFIN   = rv3(SATFIN),
  FINRELA  = ifelse(FINRELA %in% 1:5, FINRELA, NA),
  realinc  = ifelse(REALINC > 0, REALINC, NA), loginc = log(realinc),
  ## observed outcomes
  happy    = rv3(HAPPY),
  health   = ifelse(HEALTH %in% 1:4, 5 - HEALTH, NA),
  socrel   = ifelse(SOCREL   %in% 1:7, 8 - SOCREL,   NA),
  socfrend = ifelse(SOCFREND %in% 1:7, 8 - SOCFREND, NA),
  soccommun= ifelse(SOCOMMUN %in% 1:7, 8 - SOCOMMUN, NA),
  socbar   = ifelse(SOCBAR   %in% 1:7, 8 - SOCBAR,   NA),
  ## controls
  female   = ifelse(SEX == 2, 1, ifelse(SEX == 1, 0, NA)),
  nonwhite = ifelse(RACE == 1, 0, ifelse(RACE %in% c(2,3), 1, NA)),
  educ     = ifelse(EDUC %in% 0:20, EDUC, NA),
  age10    = ifelse(AGE %in% 18:89, AGE, NA)/10,
  married  = ifelse(MARITAL == 1, 1, ifelse(!is.na(MARITAL), 0, NA)),
  childs   = ifelse(CHILDS %in% 0:8, CHILDS, NA),
  prestige_z = (ifelse(PRESTG10 %in% 16:80, PRESTG10, NA) - 44)/13,
  parttime = ifelse(HRS1 %in% 1:34, 1, ifelse(HRS1 %in% 35:89, 0, NA)),
  selfemp  = ifelse(WRKSLF == 1, 1, ifelse(WRKSLF == 2, 0, NA)),
  govt_raw = dplyr::coalesce(ifelse(WRKGOVT %in% c(1,2), WRKGOVT, NA_real_),
                             ifelse(WRKGOVT1 %in% c(1,2), WRKGOVT1, NA_real_),
                             ifelse(WRKGOVT2 %in% c(1,2), WRKGOVT2, NA_real_)),
  govt     = ifelse(govt_raw == 1, 1, ifelse(govt_raw == 2, 0, NA)),
  mustwork = ifelse(MUSTWORK == 1, 1, ifelse(MUSTWORK == 2, 0, NA)),
  ## used only in the sensitivity check at the end (section 13f)
  class_   = factor(ifelse(CLASS %in% 1:4, CLASS, NA), levels = 1:4, labels = c("Lower","Working","Middle","Upper")),
  region   = factor(REGION)
)
rm(raw); invisible(gc())

soc_items <- c("socrel","socfrend","soccommun","socbar")
ds$social <- ifelse(rowSums(!is.na(ds[soc_items])) > 0, rowMeans(ds[, soc_items], na.rm = TRUE), NA)
ds$soc_z  <- as.numeric(scale(ds$social))
ds$rxp    <- ds$remote_c * ds$post
ds$loginc_z <- as.numeric(scale(ds$loginc))
ds$clid <- as.integer(interaction(ds$YEAR, ds$vstrat, ds$vpsu, drop = TRUE))
ds$wt <- ds$wt / mean(ds$wt, na.rm = TRUE)
cat("\nSEM sample N:", nrow(ds), "\n")

controls <- "female + nonwhite + educ + age10 + married + childs + prestige_z + parttime + selfemp + govt + mustwork"
meas_model <- '
  Auton   =~ WKFREEDM + WKDECIDE + MYSKILLS + LEARNNEW + OPDEVEL
  Dignity =~ RESPECT + TRUSTMAN + PROUDEMP + SAFEHLTH + SAFEFRST + WKSMOOTH + MANVSEMP
  Strain  =~ STRESS + OVERWORK + WORKFAST
  Econ    =~ SATFIN + FINRELA + loginc_z
  SAFEHLTH ~~ SAFEFRST
  WKFREEDM ~~ WKDECIDE
  LEARNNEW ~~ OPDEVEL
'
fac_lab <- c(Auton="Work autonomy", Dignity="Workplace dignity and trust",
             Strain="Manageable job demands", Econ="Economic well-being")
out_lab <- c(fac_lab, happy="Happiness", health="Self-rated health", soc_z="Social engagement")
item_lab <- c(
  WKFREEDM="Freedom to decide how to do the job (WKFREEDM)", WKDECIDE="Takes part in workplace decisions (WKDECIDE)",
  MYSKILLS="Job allows use of skills (MYSKILLS)", LEARNNEW="Job requires learning new things (LEARNNEW)",
  OPDEVEL="Opportunity to develop abilities (OPDEVEL)", RESPECT="Treated with respect at work (RESPECT)",
  TRUSTMAN="Trusts management at work (TRUSTMAN)", PROUDEMP="Proud to work for employer (PROUDEMP)",
  SAFEHLTH="Good safety and health conditions (SAFEHLTH)", SAFEFRST="No shortcuts on worker safety (SAFEFRST)",
  WKSMOOTH="Workplace runs smoothly (WKSMOOTH)", MANVSEMP="Good management-employee relations (MANVSEMP)",
  STRESS="Work seldom stressful (STRESS)", OVERWORK="Workload manageable, not overloaded (OVERWORK)",
  WORKFAST="Work pace not excessive (WORKFAST)", SATFIN="Satisfied with financial situation (SATFIN)",
  FINRELA="Family income relative to others (FINRELA)", loginc_z="Log family income (REALINC)")

## 13a. Measurement model: Table S1, Figures S5 to S7
section("Table S1: confirmatory factor analysis")
cfa_fit <- cfa(meas_model, data = ds, estimator = "MLR", missing = "fiml",
               sampling.weights = "wt", cluster = "clid", std.lv = TRUE)
print(round(fitMeasures(cfa_fit, c("chisq.scaled","df","cfi.robust","tli.robust","rmsea.robust","srmr")), 3))
ld <- standardizedSolution(cfa_fit); ld <- ld[ld$op == "=~", ]
om <- sapply(c("Auton","Dignity","Strain","Econ"), function(f){
  l <- ld$est.std[ld$lhs == f]; (sum(l)^2) / (sum(l)^2 + sum(1 - l^2)) })
tS1 <- data.frame(Factor = unname(fac_lab[ld$lhs]), Item = unname(item_lab[ld$rhs]),
                  Loading = sprintf("%.3f%s", ld$est.std, star(ld$pvalue)), row.names = NULL)
print(tS1, row.names = FALSE)
cat("N =", lavInspect(cfa_fit, "nobs"), "\nComposite reliability (omega):\n"); print(round(om, 2))
save_tab(tS1, "TableS1")
fc <- standardizedSolution(cfa_fit)
fc <- fc[fc$op=="~~" & fc$lhs!=fc$rhs & fc$lhs %in% names(fac_lab) & fc$rhs %in% names(fac_lab), c("lhs","rhs","est.std")]
cat("Factor correlations\n"); print(fc %>% mutate(est.std = round(est.std, 2)), row.names = FALSE)

theme_j <- theme_classic(base_size = 11) +
  theme(plot.title = element_text(face="bold", size=12), plot.subtitle = element_text(colour="grey35", size=10))
labf <- c(Auton="Autonomy",Dignity="Dignity",Strain="Manageable demands",Econ="Economic")
fc2 <- rbind(data.frame(a=fc$lhs,b=fc$rhs,r=fc$est.std), data.frame(a=fc$rhs,b=fc$lhs,r=fc$est.std),
             data.frame(a=names(labf),b=names(labf),r=1))
fc2$a<-factor(labf[fc2$a],levels=labf); fc2$b<-factor(labf[fc2$b],levels=rev(labf))
pC <- ggplot(fc2, aes(a,b,fill=r)) + geom_tile(colour="white") +
  geom_text(aes(label=sprintf("%.2f",r)), size=3.6) +
  scale_fill_gradient2(low="#D55E00",mid="white",high="#0072B2",midpoint=0,limits=c(-1,1),name="r") +
  labs(title="Latent factor correlations", subtitle="Estimated correlations among the four latent factors (confirmatory factor analysis)",
       x=NULL,y=NULL) + theme_j + theme(panel.grid=element_blank())
save_fig(pC, "FigureS5", 6.5, 5.5)

ldf <- ld; ldf$Item <- unname(item_lab[ldf$rhs])
ldf$Factor <- factor(c(Auton="Work autonomy",Dignity="Dignity and trust",Strain="Manageable job demands",Econ="Economic")[ldf$lhs],
                     levels=c("Work autonomy","Dignity and trust","Manageable job demands","Economic"))
pA <- ggplot(ldf, aes(reorder(Item, est.std), est.std, fill=Factor)) +
  geom_col(width=.7) + geom_text(aes(label=sprintf("%.2f", est.std)), hjust=-0.15, size=3) +
  coord_flip() + facet_grid(Factor~., scales="free_y", space="free_y") +
  scale_fill_manual(values=c(`Work autonomy`="#0072B2",`Dignity and trust`="#009E73",`Manageable job demands`="#E69F00",Economic="#CC79A7"), guide="none") +
  scale_y_continuous(limits=c(0, 0.95), expand=expansion(mult=c(0,.02))) +
  labs(title="Standardized factor loadings", subtitle="Confirmatory factor analysis of the four well-being factors",
       x=NULL, y="Standardized loading") + theme_j +
  theme(strip.text.y = element_text(angle=0, face="bold"), panel.grid.major.x = element_line(colour="grey92"))
save_fig(pA, "FigureS6", 8, 6.5)

## Figure S7 (skipped if semPlot is not installed)
tryCatch({
  if (requireNamespace("semPlot", quietly = TRUE)) {
    png(file.path(FIG, "FigureS7.png"), width = 2400, height = 1600, res = 300)
    semPlot::semPaths(cfa_fit, what = "std", layout = "tree2", edge.color = "grey40",
                      nCharNodes = 6, sizeMan = 4, sizeLat = 8, label.cex = 1.1)
    dev.off()
  } else message("semPlot not installed; Figure S7 skipped.")
}, error = function(e) message("Figure S7 skipped: ", e$message))

## 13b. Measurement invariance: Table S2
section("Table S2: measurement invariance")
configural <- cfa(meas_model, data = ds, group = "period", estimator = "MLR",
                  missing = "fiml", sampling.weights = "wt", cluster = "clid", check.gradient = FALSE)
metric <- cfa(meas_model, data = ds, group = "period", group.equal = "loadings",
              estimator = "MLR", missing = "fiml", sampling.weights = "wt", cluster = "clid", check.gradient = FALSE)
scalar <- cfa(meas_model, data = ds, group = "period", group.equal = c("loadings","intercepts"),
              estimator = "MLR", missing = "fiml", sampling.weights = "wt", cluster = "clid", check.gradient = FALSE)
inv <- rbind(configural = fitMeasures(configural, c("cfi.robust","rmsea.robust")),
             metric     = fitMeasures(metric,     c("cfi.robust","rmsea.robust")),
             scalar     = fitMeasures(scalar,     c("cfi.robust","rmsea.robust")))
inv <- as.data.frame(round(inv, 3))
inv$dCFI   <- c(NA, round(diff(inv$cfi.robust), 3))
inv$dRMSEA <- c(NA, round(diff(inv$rmsea.robust), 3))
print(inv); save_tab(data.frame(Model = rownames(inv), inv, row.names = NULL), "TableS2")

## 13c. Structural model: Table 3, Tables S3 and S3a, Figure 4, Figure S8, Table S10
section("Table 3 and Table S3: structural model")
struct_model <- paste0(meas_model, '
  Auton   ~ remote_c + post + aAu*rxp + ', controls, '
  Dignity ~ remote_c + post + aDi*rxp + ', controls, '
  Strain  ~ remote_c + post + aSt*rxp + ', controls, '
  Econ    ~ remote_c + post + aEc*rxp + ', controls, '
  happy   ~ remote_c + post + aHa*rxp + ', controls, '
  health  ~ remote_c + post + aHe*rxp + ', controls, '
  soc_z   ~ remote_c + post + aSo*rxp + ', controls, '
')
sem_fit <- sem(struct_model, data = ds, estimator = "MLR", missing = "fiml",
               sampling.weights = "wt", cluster = "clid", check.gradient = FALSE)
print(round(fitMeasures(sem_fit, c("cfi.robust","tli.robust","rmsea.robust","srmr")), 3))
ssA <- standardizedSolution(sem_fit); ps2 <- parameterEstimates(sem_fit)
cell <- function(lhs, rhs){ a <- ssA[ssA$op=="~" & ssA$lhs==lhs & ssA$rhs==rhs, ]
  if (nrow(a)==0) return(c("","")); c(sprintf("%.3f%s", a$est.std, star(a$pvalue)), sprintf("(%.3f)", a$se)) }
t3 <- data.frame(Dimension = unname(out_lab),
  `Remote-work intensity (pre-2022)` = sapply(names(out_lab), function(o) cell(o,"remote_c")[1]),
  `2022 wave` = sapply(names(out_lab), function(o) cell(o,"post")[1]),
  `Remote-work intensity x 2022 wave` = sapply(names(out_lab), function(o) cell(o,"rxp")[1]),
  check.names = FALSE, row.names = NULL)
print(t3, row.names = FALSE)
save_tab(t3, "Table3"); save_tab(t3, "TableS3")

ind_list <- list(Auton=c("WKFREEDM","WKDECIDE","MYSKILLS","LEARNNEW","OPDEVEL"),
                 Dignity=c("RESPECT","TRUSTMAN","PROUDEMP","SAFEHLTH","SAFEFRST","WKSMOOTH","MANVSEMP"),
                 Strain=c("STRESS","OVERWORK","WORKFAST"), Econ=c("SATFIN","FINRELA","loginc_z"),
                 happy="happy", health="health", soc_z="soc_z")
n_of <- function(o) sum(rowSums(!is.na(ds[, ind_list[[o]], drop=FALSE])) > 0 & !is.na(ds$remote_c))
pred_lab <- c(remote_c="Remote-work intensity", post="2022 wave (vs. pre-2022)", rxp="Remote x 2022 wave",
              female="Female", nonwhite="Non-White", educ="Education (years)", age10="Age (per 10 years)",
              married="Married", childs="Number of children", prestige_z="Occupational prestige (z)",
              parttime="Part-time", selfemp="Self-employed", govt="Government (vs. private)",
              mustwork="Must work to make ends meet")
rowsl <- list()
for (p in names(pred_lab)){
  rowsl[[paste0(p,"_e")]] <- c(pred_lab[[p]], sapply(names(out_lab), function(o) cell(o,p)[1]))
  rowsl[[paste0(p,"_s")]] <- c("",            sapply(names(out_lab), function(o) cell(o,p)[2]))
}
r2v <- lavInspect(sem_fit, "rsquare")
tS3a <- as.data.frame(do.call(rbind, c(rowsl,
          list(N  = c("N (non-missing)", format(sapply(names(out_lab), n_of), big.mark = ",")),
               r2 = c("R-squared", sapply(names(out_lab), function(o) sprintf("%.3f", r2v[[o]])))))),
          stringsAsFactors = FALSE)
names(tS3a) <- c("Predictor", unname(out_lab)); rownames(tS3a) <- NULL
print(tS3a, row.names = FALSE); save_tab(tS3a, "TableS3a")

## Figure 4
fig <- ssA[ssA$op == "~" & ssA$rhs == "rxp" & ssA$lhs %in% names(out_lab), ]
fig$Dimension <- factor(out_lab[fig$lhs], levels = rev(unname(out_lab)))
fig$lo <- fig$est.std - 1.96*fig$se; fig$hi <- fig$est.std + 1.96*fig$se
pF <- ggplot(fig, aes(est.std, Dimension)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55") +
  geom_pointrange(aes(xmin = lo, xmax = hi, colour = est.std < 0), linewidth = .7, fatten = 3) +
  scale_colour_manual(values = c("TRUE" = "#D55E00", "FALSE" = "#0072B2"), guide = "none") +
  labs(title = "Remote-intensity by 2022 interaction, by well-being dimension",
       subtitle = "Standardized remote-intensity x post-2022 interaction, by well-being dimension (95% CI)",
       x = "Change in the remote-work association in 2022 (standardized)", y = NULL) +
  theme_classic(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 12),
        plot.subtitle = element_text(colour = "grey35", size = 10),
        panel.grid.major.x = element_line(colour = "grey92"))
save_fig(pF, "Figure4", 8.5, 4.6)

## Figure S8: model-implied autonomy and economic well-being
gb <- function(lhs, rhs) ps2$est[ps2$op=="~" & ps2$lhs==lhs & ps2$rhs==rhs]
traj <- do.call(rbind, lapply(c("Auton","Econ"), function(L){
  br<-gb(L,"remote_c"); bp<-gb(L,"post"); bx<-gb(L,"rxp"); r<-0:5
  rbind(data.frame(Dim=L, remote=r, period="Pre-2022 (2006-2018)", yhat=br*r),
        data.frame(Dim=L, remote=r, period="2022", yhat=br*r + bp + bx*r)) }))
traj$Dimension <- factor(c(Auton="Work autonomy",Econ="Economic well-being")[traj$Dim],
                         levels=c("Work autonomy","Economic well-being"))
pB <- ggplot(traj, aes(remote, yhat, colour=period)) +
  geom_line(linewidth=1) + geom_point(size=1.8) + facet_wrap(~Dimension, scales="free_y") +
  scale_colour_manual(values=c("Pre-2022 (2006-2018)"="#0072B2","2022"="#D55E00"), name=NULL) +
  labs(title="Model-implied autonomy and economic well-being by remote-work intensity, pre-2022 vs. 2022",
       subtitle="Model-implied latent value by remote-work intensity, pre-2022 vs. 2022 (controls at means)",
       x="Remote-work intensity (0 = never to 5 = mainly at home)", y="Predicted latent value (relative)") + theme_j +
  theme(legend.position="top", panel.grid.major.y=element_line(colour="grey92"))
save_fig(pB, "FigureS8", 9.5, 4.6)

## Table S10, part 1: domain-specificity tests
section("Table S10: domain-specificity tests")
print(lavTestWald(sem_fit, "aAu==aDi\naAu==aSt\naAu==aEc\naAu==aHa\naAu==aHe\naAu==aSo"))
cat("Pairwise Wald tests, autonomy versus each other dimension\n")
pair <- do.call(rbind, lapply(list(c("aDi","Dignity"),c("aSt","Strain"),c("aEc","Econ"),
                                   c("aHa","happy"),c("aHe","health"),c("aSo","soc_z")), function(pr){
  w <- lavTestWald(sem_fit, paste0("aAu==", pr[1]))
  data.frame(dimension = unname(out_lab[pr[2]]), chi2 = round(w$stat, 2), p = round(w$p.value, 3)) }))
print(pair, row.names = FALSE)

## 13d. Table S4: ordered-categorical estimator
section("Table S4: WLSMV")
ord <- c("WKFREEDM","WKDECIDE","MYSKILLS","LEARNNEW","OPDEVEL","RESPECT","TRUSTMAN",
         "PROUDEMP","SAFEHLTH","SAFEFRST","WKSMOOTH","MANVSEMP","STRESS","OVERWORK","WORKFAST","SATFIN","FINRELA")
wfit <- sem(struct_model, data = ds, estimator = "WLSMV", ordered = ord)
wp <- parameterEstimates(wfit, standardized = TRUE)
wp <- wp[wp$op=="~" & wp$rhs=="rxp" & wp$lhs %in% names(fac_lab), ]
tS4 <- data.frame(Dimension = unname(fac_lab[wp$lhs]),
                  `Std. remote x 2022 wave (WLSMV)` = sprintf("%.3f%s", wp$std.all, star(wp$pvalue)),
                  p = round(wp$pvalue, 3), check.names = FALSE)
print(tS4, row.names = FALSE); save_tab(tS4, "TableS4")

## 13e. Table S10, part 2: autonomy split into decision control and skill development
section("Table S10: autonomy split")
split_model <- paste0('
  DecCtrl  =~ WKFREEDM + WKDECIDE
  SkillDev =~ MYSKILLS + LEARNNEW + OPDEVEL
  Dignity  =~ RESPECT + TRUSTMAN + PROUDEMP + SAFEHLTH + SAFEFRST + WKSMOOTH + MANVSEMP
  Strain   =~ STRESS + OVERWORK + WORKFAST
  Econ     =~ SATFIN + FINRELA + loginc_z
  SAFEHLTH ~~ SAFEFRST
  LEARNNEW ~~ OPDEVEL
  DecCtrl  ~ remote_c + post + dC*rxp + ', controls, '
  SkillDev ~ remote_c + post + sD*rxp + ', controls, '
  Dignity  ~ remote_c + post + rxp + ', controls, '
  Strain   ~ remote_c + post + rxp + ', controls, '
  Econ     ~ remote_c + post + rxp + ', controls, '
  happy    ~ remote_c + post + rxp + ', controls, '
  health   ~ remote_c + post + rxp + ', controls, '
  soc_z    ~ remote_c + post + rxp + ', controls, '
')
split_fit <- sem(split_model, data = ds, estimator = "MLR", missing = "fiml",
                 sampling.weights = "wt", cluster = "clid", check.gradient = FALSE)
print(round(fitMeasures(split_fit, c("cfi.robust","tli.robust","rmsea.robust","srmr")), 3))
sp <- parameterEstimates(split_fit, standardized = TRUE)
print(sp[sp$op=="~" & sp$rhs=="rxp" & sp$lhs %in% c("DecCtrl","SkillDev"), c("lhs","est","se","pvalue","std.all")],
      row.names = FALSE, digits = 3)
print(lavTestWald(split_fit, "dC==sD"))

cat("\nRemote versus non-remote gap in each autonomy item, pre-2022 and 2022 (weighted means)\n")
ds$anyrem <- ifelse(ds$remote_c > 0, 1L, 0L)
for (it in c("WKFREEDM","WKDECIDE","MYSKILLS","LEARNNEW","OPDEVEL")) {
  agg <- ds %>% filter(!is.na(.data[[it]]), !is.na(anyrem)) %>%
    group_by(post, anyrem) %>% summarise(m = weighted.mean(.data[[it]], wt), .groups="drop")
  pre_gap  <- agg$m[agg$post==0 & agg$anyrem==1] - agg$m[agg$post==0 & agg$anyrem==0]
  post_gap <- agg$m[agg$post==1 & agg$anyrem==1] - agg$m[agg$post==1 & agg$anyrem==0]
  cat(sprintf("  %-9s pre = %+.3f   2022 = %+.3f   change = %+.3f\n", it, pre_gap, post_gap, post_gap - pre_gap))
}

tS10 <- data.frame(
  Test = c("Autonomy interaction differs from the other six (joint Wald)",
           "Decision-control interaction (std.)", "Skill-development interaction (std.)",
           "Decision-control equals skill-development (Wald)",
           "Job-demands composite reliability (omega)", "CFA fit: CFI / RMSEA / SRMR"),
  Value = c(sprintf("chi2(6) = %.1f, p = %.3f", lavTestWald(sem_fit, "aAu==aDi\naAu==aSt\naAu==aEc\naAu==aHa\naAu==aHe\naAu==aSo")$stat,
                    lavTestWald(sem_fit, "aAu==aDi\naAu==aSt\naAu==aEc\naAu==aHa\naAu==aHe\naAu==aSo")$p.value),
            sprintf("%.3f, p = %.3f", sp$std.all[sp$op=="~" & sp$rhs=="rxp" & sp$lhs=="DecCtrl"],  sp$pvalue[sp$op=="~" & sp$rhs=="rxp" & sp$lhs=="DecCtrl"]),
            sprintf("%.3f, p = %.3f", sp$std.all[sp$op=="~" & sp$rhs=="rxp" & sp$lhs=="SkillDev"], sp$pvalue[sp$op=="~" & sp$rhs=="rxp" & sp$lhs=="SkillDev"]),
            sprintf("chi2(1) = %.2f, p = %.2f", lavTestWald(split_fit, "dC==sD")$stat, lavTestWald(split_fit, "dC==sD")$p.value),
            sprintf("%.2f", om["Strain"]),
            sprintf("%.3f / %.3f / %.3f", fitMeasures(cfa_fit,"cfi.robust"), fitMeasures(cfa_fit,"rmsea.robust"), fitMeasures(cfa_fit,"srmr"))))
save_tab(tS10, "TableS10")

## 13f. Sensitivity check: structural model with subjective class and Census region added
section("Sensitivity: structural model with class and region controls")
ds$cls_working <- as.integer(ds$class_ == "Working")
ds$cls_middle  <- as.integer(ds$class_ == "Middle")
ds$cls_upper   <- as.integer(ds$class_ == "Upper")
reg_levels <- levels(ds$region)[-1]
for (r in reg_levels) ds[[paste0("reg", r)]] <- as.integer(ds$region == r)
controls_sens <- paste(controls, "+ cls_working + cls_middle + cls_upper +",
                       paste(paste0("reg", reg_levels), collapse = " + "))
sens_fit <- sem(gsub(controls, controls_sens, struct_model, fixed = TRUE), data = ds,
                estimator = "MLR", missing = "fiml", sampling.weights = "wt", cluster = "clid",
                check.gradient = FALSE)
ssS <- standardizedSolution(sens_fit)
cellS <- function(lhs, rhs){ a <- ssS[ssS$op=="~" & ssS$lhs==lhs & ssS$rhs==rhs, ]
  sprintf("%.3f%s", a$est.std, star(a$pvalue)) }
tSens <- data.frame(Dimension = unname(out_lab),
  `Remote-work intensity, main`  = sapply(names(out_lab), function(o) cell(o, "remote_c")[1]),
  `Remote-work intensity, added` = sapply(names(out_lab), cellS, rhs = "remote_c"),
  `2022 wave, main`  = sapply(names(out_lab), function(o) cell(o, "post")[1]),
  `2022 wave, added` = sapply(names(out_lab), cellS, rhs = "post"),
  `Interaction, main`  = sapply(names(out_lab), function(o) cell(o, "rxp")[1]),
  `Interaction, added` = sapply(names(out_lab), cellS, rhs = "rxp"),
  check.names = FALSE, row.names = NULL)
print(tSens, row.names = FALSE)
cat("N used:", lavInspect(sens_fit, "nobs"), "\n")
print(round(fitMeasures(sens_fit, c("cfi.robust","rmsea.robust","srmr")), 3))
save_tab(tSens, "TableS3_sensitivity")

## ---- 14. Session information ------------------------------------------------
writeLines(capture.output(sessionInfo()), "output/sessionInfo.txt")
cat("\nDone. Tables are in output/tables, figures in output/figures.\n")
