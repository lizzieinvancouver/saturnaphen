### Started 22 May 2014 ###
### By Lizzie ###

## Updated April 2020 with new data ##

## Saturna! ##

setwd("~/Documents/git/projects/saturna/R")
options(stringsAsFactors=FALSE)

library(reshape)
library(ggplot2)

# change the ggplot theme
# theme_set(theme_bw)

theme_update(panel.background = element_blank(), panel.grid.minor = element_blank(),
    axis.line = element_line(colour = "black"))

# no grid lines
# theme_update(panel.grid.major = element_blank(), panel.grid.minor = element_blank(), 
#    panel.background = element_blank(), axis.line = element_line(colour = "black"))

# f(x)s
source("..//..//misc/varclimLTER/summarySE.R")

cleantemp <- function(dater, datetimecolname, plotname){
    goo <- t(as.data.frame(strsplit(dater[[datetimecolname]],' ')))
    goo1 <- as.Date(goo[,1], format="%m/%d/%y")
    dater$date <- goo1
    datermean <- aggregate(dater[c("temp", "gdd")], dater["date"],
        FUN=mean, na.rm=TRUE)
    datermean$plot <- plotname
    return(datermean)
}

# phenology data and matching species info #
spp <- read.csv("input/splist.csv", header=TRUE)
sppup <- read.csv("input/splist_updated.csv", header=TRUE)
phen2013 <- read.csv("input/phen2013.csv", header=TRUE)
phen2020 <- read.csv("input/phen2020.csv", header=TRUE)
names(phen2013)[names(phen2013)=="X"] <- "notes"

# clean a little and merge phenology data 
phen2020$plot[phen2020$plot_corr=="hobo10"] <- phen2020$plot_corr[phen2020$plot_corr=="hobo10"]
phen2020$plot_corr <- NULL
phenall <- rbind(phen2013, phen2020)

# codes for plots
plotcodes <- read.csv("input/hobocodes.csv", header=TRUE)

# climate data #
plotcabinair <- read.csv("input/hobo/10291744.csv", skip=1, header=FALSE,
    col.names=c("num", "datetime", "temp", "gdd"))
plot97 <- read.csv("input/hobo/10291745.csv", skip=1, header=FALSE,
    col.names=c("num", "datetime", "temp", "gdd"))
plot86 <- read.csv("input/hobo/10291746.csv", skip=1, header=FALSE,
    col.names=c("num", "datetime", "temp", "gdd"))
plot11 <- read.csv("input/hobo/10291747.csv", skip=1, header=FALSE,
    col.names=c("num", "datetime", "temp", "gdd"))
plot66 <- read.csv("input/hobo/10291748.csv", skip=1, header=FALSE,
    col.names=c("num", "datetime", "temp", "gdd"))
plot10 <- read.csv("input/hobo/10291749.csv", skip=1, header=FALSE,
    col.names=c("num", "datetime", "temp", "gdd"))
# plot12 <- read.csv("input/hobo/10291750.csv", skip=1, header=FALSE,
#     col.names=c("num", "datetime", "temp", "gdd")) # lost hobo I think
plot100 <- read.csv("input/hobo/10291751.csv", skip=1, header=FALSE,
    col.names=c("num", "datetime", "temp", "gdd"))
plot1 <- read.csv("input/hobo/10291752.csv", skip=1, header=FALSE,
    col.names=c("num", "datetime", "temp", "gdd"))
plotcabinsoil <- read.csv("input/hobo/10291753.csv", skip=1, header=FALSE,
    col.names=c("num", "datetime", "temp", "gdd"))

plotcabinairmeans <- cleantemp(plotcabinair, "datetime", "nrcabin")
plot97means <- cleantemp(plot97, "datetime", "hobo97")
plot86means <- cleantemp(plot86, "datetime", "hobo86")
plot11means <- cleantemp(plot11, "datetime", "hobo11")
plot66means <- cleantemp(plot66, "datetime", "hobo66")
plot10means <- cleantemp(plot10, "datetime", "hobo10")
plot100means <- cleantemp(plot100, "datetime", "hobo100")
plot1means <- cleantemp(plot1, "datetime", "hobo1")
plotcabinsoilmeans <- cleantemp(plotcabinsoil, "datetime", "cabin")

plotclimate <- rbind(plot97means, plot86means, plot11means, plot66means,
    plot10means, plot100means, plot1means)
plotcodes$plot <- tolower(plotcodes$code)
plotclimateswcodes <- merge(plotclimate, plotcodes, by="plot", all.x=TRUE)

# rm data when not sampling phenology
plotclimateswcodes$doy <- as.numeric(format(plotclimateswcodes$date, "%j"))
# hobos are pulled in July so remove data after 1 July
plotclimateswcodes <- subset(plotclimateswcodes, doy<182 & doy>89)
# make a dataframe for hobos during time of phenology collection
plotclimateswcodesMay8 <- subset(plotclimateswcodes, doy<128 & doy>89)

####################
## clean species ##
####################

## back to the phenology data (2013)
sppmatch2013 <- subset(spp, select=c("code", "coderep")) # right, I should get this working some day
phen2013$cleanedspp <- phen2013$species

# identify which phen2013 rows correspond to corrections
needschange <- phen2013$species %in% sppmatch2013$code
# update the lookup.gen and lookup.sp columns accordingly
phen2013$cleanedspp[needschange] <-
    sppmatch2013$coderep[match(phen2013$species[needschange], sppmatch2013$code)]

# add in some more lookups
phen2013$cleanedspp[phen2013$cleanedspp=="unknB.1"] <- "nempar"
phen2013$cleanedspp[phen2013$cleanedspp=="claytonia"] <- "claper"

## now for the full data ...
sppmatch <- subset(sppup, select=c("code", "coderep"))
needschangeall <- phenall$species %in% sppmatch$code
# update the lookup.gen and lookup.sp columns accordingly
phenall$cleanedspp <- phenall$species
phenall$cleanedspp[needschangeall] <-
    sppmatch$coderep[match(phenall$species[needschangeall], sppmatch$code)]


### format and calculate richness, 2013
phen2013noNA <- subset(phen2013, is.na(cleanedspp)==FALSE) # rm NA plots
table(phen2013$plot, phen2013$date) # need to do recast instead
phen2013sm <- subset(phen2013, select=c("date", "plot", "plot_type", "cleanedspp"))
phen2013sm$date <- as.Date(phen2013sm$date, format="%d-%b-%y")

richness <- recast(phen2013sm, id.var=c("date", "plot", "plot_type"),
    date+plot+plot_type~., fun=length)

names(richness)[names(richness)=="(all)"] <- "richness"
richness$truerich <- richness$richness-1
richnessseas <- richness[-1,] # remove Feb observation of 0

## format all data
phenallsm <- subset(phenall, select=c("date", "plot", "plot_type", "cleanedspp"))
phenallsm$date <- as.Date(phenallsm$date, format="%d-%b-%y")

# diverging from what I did in 2013, I will add a count column (assume NA in 2013 is 0 and I know none=0)
phenallsm$count <- 1
phenallsm$count[is.na(phenallsm$cleanedspp)==TRUE] <- 0
phenallsm$count[phenallsm$cleanedspp=="none"] <- 0
phenallsm$year <- format(phenallsm$date, format="%Y")
phenallsm$month <- format(phenallsm$date, format="%b")
phenallsm$doy <- format(phenallsm$date, format="%j")

phenallsmforrich <- subset(phenallsm, select=c("date", "plot_type", "count"))
countall <- recast(phenallsm, id.var=c("date", "plot_type"), measure.var="count",
    date+plot_type~., fun=sum)
names(countall)[names(countall)=="(all)"] <- "count"
countall <- subset(countall, plot_type!="both")

phenallsmforrich <- phenallsm
phenallsmforrich$plot <- NULL
phenallsmforrich <- phenallsmforrich[!duplicated(phenallsmforrich), ]
richnessall <- recast(phenallsmforrich, id.var=c("date", "plot_type"), measure.var="count",
    date+plot_type~., fun=sum)
names(richnessall)[names(richnessall)=="(all)"] <- "richness"
richnessall <- subset(richnessall, plot_type!="both")


# Get year and subset to certain months ... 
countall$year <- format(countall$date, format="%Y")
countall$month <- format(countall$date, format="%b")
countall$doy <- format(countall$date, format="%j")

# Get year and subset to certain months ... 
richnessall$year <- format(richnessall$date, format="%Y")
richnessall$month <- format(richnessall$date, format="%b")
richnessall$doy <- format(richnessall$date, format="%j")

##############
## plotting ##
##############

## First some quick plots in 2020
ggplot(countall, aes(x=doy, y=count, color=plot_type)) +
    geom_point() + facet_wrap(~as.factor(year))

someyears <- subset(countall, year==2013|year==2018|year==2020)
someyearsrich <- subset(richnessall, year==2013|year==2018|year==2020)
someyearsopen <- subset(someyears, plot_type=="open")

ggplot(someyears, aes(x=as.numeric(doy), y=count, color=year)) +
    geom_point() + geom_line()+ facet_wrap(~as.factor(plot_type)) +
    xlab("day of year") + ylab("plant count")

ggplot(someyearsrich, aes(x=as.numeric(doy), y=richness, color=year)) +
    geom_point() + geom_line()+ facet_wrap(~as.factor(plot_type)) +
    xlab("day of year") + ylab("richness count")

ggplot(someyearsopen, aes(x=as.numeric(doy), y=count, color=year)) +
    geom_point() + geom_line()

ggplot(subset(countall, plot_type=="open"), aes(x=as.numeric(doy), y=count, color=year)) +
    geom_point() + geom_line()

ggplot(countall, aes(x=as.numeric(doy), y=count, color=year)) +
    geom_point() + geom_line() + facet_wrap(~as.factor(plot_type))

## Back to 2013

plot(truerich~date, data=countseas)

ggplot() + 
    geom_boxplot(data = richnessseas,
        aes(x = as.factor(date), y = truerich, fill=plot_type))

ggplot() + 
    geom_point(data = richnessseas,
        aes(x = date, y = truerich, colour=plot_type)) 

# which species overlap?
closed <- subset(phen2013sm, plot_type=="closed")
open <- subset(phen2013sm, plot_type=="open")

unique(closed$cleanedspp)[which(unique(closed$cleanedspp) %in%
   unique(open$cleanedspp))]

matchingsp <- subset(phen2013sm, cleanedspp=="stemed"| cleanedspp=="monlin"|
    cleanedspp=="juneff"| cleanedspp=="antodo"| cleanedspp=="tarlae")

matchspclim <- merge(plotclimate, matchingsp, by=c("date", "plot")) # note that since all.y=TRUE is *not* included here we lose plot12

# aggregate over the dates (so to plot and species)
matchspclimaggdates <- aggregate(matchspclim["gdd"],
    matchspclim[c("plot", "plot_type", "cleanedspp")], FUN=mean)

# plot, plot
ggplot(matchspclim, aes(x=plot_type, y=gdd)) +
    geom_boxplot() + geom_point()+ facet_wrap(~cleanedspp)

ggplot(matchspclimaggdates, aes(x=plot_type, y=gdd)) +
    geom_boxplot() + geom_point()+ facet_wrap(~cleanedspp)

# how different are these gdd values?
ggplot(plotclimateswcodes, aes(x=gdd)) + 
    geom_histogram(data=subset(plotclimateswcodesMay8, plot_type == 'open'),
        fill = "red", alpha = 0.2) +
    geom_histogram(data=subset(plotclimateswcodesMay8, plot_type == 'closed'),
        fill = "blue", alpha = 0.2)

# plot all gdd by species
allspclim <- merge(plotclimate, phen2013sm, by=c("date", "plot"))
allspclimaggdates <- aggregate(allspclim["gdd"],
    allspclim[c("plot", "plot_type", "cleanedspp")], FUN=mean)

quartz(height=7, width=9)
ggplot(allspclim, aes(x=cleanedspp, y=gdd, colour=cleanedspp)) +
    geom_boxplot() + facet_wrap(~plot_type)

quartz(height=7, width=9)
ggplot(allspclimaggdates, aes(x=cleanedspp, y=gdd, colour=cleanedspp)) +
    geom_boxplot() + facet_wrap(~plot_type)

# climate plots
ggplot(plotclimateswcodesMay8, aes(x=plot_type, y=gdd)) + geom_boxplot() + facet_wrap(~cleanedspp)

quartz(height=4.5, width=6)
ggplot() + 
    geom_line(data = plotclimateswcodes,
        aes(x = date, y = temp, group=plot_type, color=plot_type))

## miscellaneous ##
urgh <- recast(phen2013, id.var=c("date", "plot", "plot_type", "cleanedspp"),
    date+plot+plot_type~cleanedspp, fun=length)

# richness by plot
plotrichdata <- summarySE(richnessseas, measurevar="truerich", groupvars=c("date", "plot_type"))

quartz(height=5, width=7)
ggplot(richnessseas, aes(x=date, y=truerich, colour=plot_type)) +
    geom_line() +
    facet_wrap(~plot)

ggplot(richnessseas, aes(x=date, y=truerich, linetype=plot, colour=plot_type)) +
    geom_line() +
    facet_wrap(~plot_type)

# richness with SE
quartz(height=4.5, width=6)
ggplot(plotrichdata, aes(x=date, y=truerich, colour=plot_type)) + 
    geom_errorbar(aes(ymin=truerich-se, ymax=truerich+se), width=.1) +
    geom_line() +
    geom_point()

# Use 95% confidence interval instead of SEM
# The ci's overlapped, so use position_dodge to move them horizontally
pd <- position_dodge(.1) # move them .05 to the left and right
ggplot(plotrichdata, aes(x=date, y=truerich, colour=plot_type)) + 
    geom_errorbar(aes(ymin=truerich-ci, ymax=truerich+ci), width=.1, position=pd) +
    geom_line(position=pd) +
    geom_point(position=pd)

# species #s minus 1 for NA
length(unique(phen2013$cleanedspp))-1
length(unique(closed$cleanedspp))-1
length(unique(open$cleanedspp))-1
