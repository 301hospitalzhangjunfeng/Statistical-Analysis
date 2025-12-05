library(survminer)
library(readxl)
library(survival)
library(rms)

train_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")

dd <- datadist(train_data)
options(datadist = "dd")


fit_hrs <- cph(Surv(Time, Status) ~ rcs(HRS,4) + rcs(KPS,4) + MGMT + GTR , data = train_data, x = TRUE, y = TRUE, surv = TRUE)
anova(fit_hrs)


fit_hrs <- cph(Surv(Time, Status) ~ rcs(ITHscore,4) + rcs(IPEvolume,4) + rcs(LATratio,4) + rcs(rCBV_HAT,4) + rcs(rCBV_LAT,4) + rcs(rCBV_IPE,4) + rcs(MTT_LAT,4) + rcs(MTT_IPE,4) + rcs(HATratio,4), data = train_data, x = TRUE, y = TRUE, surv = TRUE)
anova(fit_hrs)

fit_hrs <- cph(Surv(Time, Status) ~ rcs(lp,4) + Therapytype, data = train_data, x = TRUE, y = TRUE, surv = TRUE)
anova(fit_hrs)


