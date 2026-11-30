source("./WGTED-ARIM.R")
source("./LFD WGTED.R")
library(ggplot2)
library(dplyr)
library(slider)
input <- Sys.getenv("MYPATH")
load(file.path(Sys.getenv("FILEPATH"),"data/njot_all.RData"))
catch <- catch[catch$SPP==631,]
second <- length[length$SPP==631,]
abund <- merge(tows, catch, all=T) 
abund$YEAR <- as.integer(sapply(abund$ID, function(x) substr(x, 1, 4)))
abund <- abund[abund$VALIDITY > 0,]
second <- merge(tows, second)
second <- second[second$VALIDITY > 0,]
abund[is.na(abund$SPP),]$WEIGHT <- 0
abund[is.na(abund$SPP),]$NUMBER <- 0
abund <- abund[abund$VALIDITY > 0,]
outdir <- file.path(Sys.getenv("FILEPATH"),"output/sasr")

#index <- WgtedAriM(input, "Jonah crab", outdir=outdir)
# index <- WgtedAriM(input, "Black drum", area="INM", cruise="Oct", outdir=outdir)
# index <- WgtedAriM(input, "Scup", outdir=outdir) #"INM", "AugOct"
#index <- WgtedAriM(input, myspp="Spot", area="INM", cruise="AugOct", outdir=outdir)
#index <- WgtedAriM(input, "Spot", outdir=outdir)
# index <- WgtedAriM(input, "Summer flounder", outdir=outdir)
# index <- WgtedAriM(input, "Summer flounder", cruise="AprthruOct", outdir=outdir)
# index <- WgtedAriM(input, "Tautog", outdir=outdir)
# index <- WgtedAriM(input, "Weakfish", cruise="AugOct", outdir=outdir)
## index <- WgtedAriM(input, "Lobster - F (GE53mm)")
## index <- WgtedAriM(input, "Lobster - M (GE53mm)")
# WgtedAriM(mypath=input, myspp="Atl croaker", cruise="AugOct", outdir=outdir)
# lf <- LFD(input, "Summer flounder", cruise="AprthruOct", outdir=outdir)
# index <- WgtedAriM(input, myspp="Lobster - F (GE53mm)", outdir=outdir)
# index <- WgtedAriM(input, "Lobster - F (GE53mm)", cruise="Spring", outdir=outdir)
# index <- WgtedAriM(input, "Lobster - F (GE53mm)", cruise="Oct", outdir=outdir)
# lf <- LFD(input, myspp="Lobster - F (GE53mm)", cruise="Spring", outdir=outdir)
# lf <- LFD(input, "Lobster - F (GE53mm)", cruise="Oct", outdir=outdir)

# index <- WgtedAriM(input, "Lobster - M (GE53mm)", outdir=outdir)
# index <- WgtedAriM(input, "Lobster - M (GE53mm)", cruise="Spring", outdir=outdir)
# index <- WgtedAriM(input, "Lobster - M (GE53mm)", cruise="Oct", outdir=outdir)
# lf <- LFD(input, "Lobster - M (GE53mm)", cruise="Spring", outdir=outdir)
# lf <- LFD(input, "Lobster - M (GE53mm)", cruise="Oct", outdir=outdir)

# index <- WgtedAriM(input, "Striped bass", cruise="Apr", outdir=outdir)
#lf <- LFD(input, "Striped bass", cruise = "Apr", outdir = outdir, totlenin=T)
#lf <- LFD(input, "Spot", outdir = outdir)

index_annual <- WgtedAriM("Sheepshead", abund, outdir=outdir)
index <- WgtedAriM(myspp="Sheepshead", abund, area="INM", cruise="AugOct", outdir=outdir)
lf <- LFD("Sheepshead", abund, second, outdir = outdir)
