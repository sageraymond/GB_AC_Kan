#Set WD
setwd("C:/Users/sager/OneDrive/Desktop/school/MSc/manuscripts/Claire/Data")

#Load libraries (including unnecessary ones)
library(lme4)
library(survival)
library(Hmisc)
library(ggplot2)
library(AICcmodavg)
library(rafalib)
library(MuMIn)
library(MASS)
library(pROC)
library(car)
library(caret)
library(psych)
library(dplyr)
library(tidyr)
library(broom)
library(tidyverse)
library(magrittr)
library(irr)
library(splitstackshape)
library(jtools)
library(ggstance)
library(ggh4x)
library(grid)
library(gridExtra)
library(jtools)
library(interactions)
library(BAMMtools)
library(multcompView)
library(multcomp)
library(sjPlot)
library(klaR)
library(FactoMineR)
library(ggcorrplot)
library(vegan)
library(performance)
library(lubridate)
library(DescTools)
library(ggpubr)
library(data.table)
library(broom.mixed)
library(ggeffects)
library(marginaleffects)

#############Preliminary Vizualization-----------------------
#Read in cleaned data
Data <- read.csv("Data_Cleaned.csv")

#Remove unneeded columns
Data <- Data %>%
  dplyr::select(-(c(X, time_obs, location_category, location_code,
                    Date2)))

#Program attributes-----------------------------------------------------------
#Mean number of AC events per year
Events_by_year <- Data %>% 
  group_by(Year) %>% 
  summarise(NoEvents = n())

Events_by_year <- as.data.frame(Events_by_year)
min(Events_by_year$NoEvents)
max(Events_by_year$NoEvents)
mean(Events_by_year$NoEvents)
sd(Events_by_year$NoEvents)

remove(Events_by_year)

#Preliminary Plotting
Events <- Data %>% 
  group_by(Sex, Year) %>% 
  summarise(NoEvents = n())

Events <- as.data.frame(Events)
Events$Sex <- factor(Events$Sex, levels = c("Female", "Male", "Unknown"))

PanelA <- ggplot(data = Events,
                 mapping = aes(fill=Sex, y=NoEvents, x=Year)) +
  geom_bar(stat = "identity", colour = "black", position = "stack") +
  theme_classic() + 
  scale_fill_manual(values = c("#d11141", "#00aedb", "#ffc425")) +
  theme(axis.text.x = element_text(colour = "black", face = "plain", size = 13),
        axis.text.y = element_text(colour = "black", face = "plain", size = 13),
        axis.title.x = element_text(colour = "black", face = "plain", size = 13),
        axis.title.y = element_text(colour = "black", face = "plain", size = 13),
        legend.text = element_text(colour = "black", face = "plain", size = 13),
        legend.title = element_blank(),
        legend.position = "none") +
  labs(x="Year", y="Number of AC Events") + 
    ggtitle("A. Number of AC Events by Year")

remove(Events)  

#No. Marked bears, no events on marked vs. unmarked bears
unique(Data$Marked)
Marked <- Data %>%
  dplyr::filter(Marked == "Y")
MarkedList <- Marked %>% dplyr::select(bear_id)
MarkedList <- unique(MarkedList) #57 marked individuals
remove(MarkedList)

#Also quantify known but unmarked events
unique(Data$bear_id)
Known <- Data %>%
  dplyr::filter(bear_id == "Elbow_GB"|
                  bear_id == "Gb43bc" |
                  bear_id == "Rock_Glacier" |
                  bear_id == "2019_104cub" |
                  bear_id == "2019_139cub" |
                  bear_id == "2020_139cub" |
                  bear_id == "2023_104cub")
KnownList <- Known %>% dplyr::select(bear_id)
KnownList <- unique(KnownList) #7 known individuals
remove(KnownList)
remove(Known)

#Known and Marked
Marked_Known <- Data %>% dplyr::filter(bear_id != "Unknown")

#Determine no. AC events per individual
ACperInd <- Marked_Known %>%
  group_by(bear_id) %>%
  summarise(No.Events = n())

ACperInd <- as.data.frame(ACperInd)
min(ACperInd$No.Events) #1
max(ACperInd$No.Events) #1040
mean(ACperInd$No.Events) #103.6508
sd(ACperInd$No.Events) #224.5696

#Use this to create Panel B
remove(ACperInd)
ACperInd <- Marked_Known %>%
  group_by(Sex, bear_id) %>%
  summarise(No.Events = n())
ACperInd <- as.data.frame(ACperInd)

#Bins are necessary
ACperInd$Bin <- "Bin"
ACperInd$Bin <- ifelse(ACperInd$No.Events > 0 & ACperInd$No.Events < 10, "0 - 9", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 9 & ACperInd$No.Events < 20, "10 - 19", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 19 & ACperInd$No.Events < 30, "20 - 29", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 29 & ACperInd$No.Events < 40, "30 - 39", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 39 & ACperInd$No.Events < 50, "40 - 49", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 49 & ACperInd$No.Events < 60, "50 - 59", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 59 & ACperInd$No.Events < 70, "60 - 69", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 69 & ACperInd$No.Events < 80, "70 - 79", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 79 & ACperInd$No.Events < 90, "80 - 89", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 89 & ACperInd$No.Events < 100, "90 - 99", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 99 & ACperInd$No.Events < 110, "100 - 109", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 109 & ACperInd$No.Events < 120, "110 - 119", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 119 & ACperInd$No.Events < 130, "120 - 129", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 129 & ACperInd$No.Events < 140, "130 - 139", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 139 & ACperInd$No.Events < 150, "140 - 149", ACperInd$Bin)
ACperInd$Bin <- ifelse(ACperInd$No.Events > 150, "> 150", ACperInd$Bin)

ACperInd <- ACperInd %>%
  group_by(Bin, Sex) %>%
  summarise(NoInd = n())

ACperInd <- as.data.frame(ACperInd)
ACperInd$Bin <- factor(ACperInd$Bin, levels = c("0 - 9",
                                                "10 - 19",
                                                "20 - 29",
                                                "30 - 39",
                                                "40 - 49",
                                                "50 - 59",
                                                "60 - 69",
                                                "70 - 79",
                                                "80 - 89",
                                                "90 - 99",
                                                "100 - 109",
                                                "110 - 119",
                                                "120 - 129",
                                                "130 - 139",
                                                "140 - 149",
                                                "> 150"))

ACperInd$Sex <- factor(ACperInd$Sex, levels = c("Female", "Male", "Unknown"))

PanelB <- ggplot(data = ACperInd,
                 mapping = aes(fill=Sex, y=NoInd, x=Bin)) +
  geom_bar(stat = "identity", colour = "black", position = "stack", width = 1) +
  theme_classic() +
  scale_fill_manual(values = c("#d11141", "#00aedb", "#ffc425")) +
  theme(axis.text.x = element_text(colour = "black", face = "plain", size = 13, angle = 90),
        axis.text.y = element_text(colour = "black", face = "plain", size = 13),
        axis.title.x = element_text(colour = "black", face = "plain", size = 13),
        axis.title.y = element_text(colour = "black", face = "plain", size = 13),
        axis.ticks.x=element_blank(),
        legend.text = element_text(colour = "black", face = "plain", size = 13),
        legend.title = element_blank(),
        legend.position = "none") +
  labs(x="Total Number of AC Events", y="Number of Individual Bears") + 
  ggtitle("B. Number of AC Events by Individual Bear")
remove(ACperInd)

#Determine duration of AC by individual
ACDurperInd <- Marked_Known %>%
  group_by(bear_id) %>%
  summarise(minyear = min(Year),
            maxyear = max(Year)) %>%
  dplyr::mutate(YearDuration = maxyear - minyear + 1)

ACDurperInd <- as.data.frame(ACDurperInd)
min(ACDurperInd$YearDuration) #1
max(ACDurperInd$YearDuration) #20
mean(ACDurperInd$YearDuration) #3.761905
sd(ACDurperInd$YearDuration) #4.630594
remove(ACDurperInd)

#Create chart showing; include sex
ACDurperInd <- Marked_Known %>%
  group_by(Sex, bear_id) %>%
  summarise(minyear = min(Year),
            maxyear = max(Year)) %>%
  dplyr::mutate(YearDuration = maxyear - minyear + 1)
ACDurperInd <- as.data.frame(ACDurperInd)


ACDurperInd$Bin <- "Bin"
ACDurperInd$Bin <- ifelse(ACDurperInd$YearDuration > 0 & ACDurperInd$YearDuration < 6, "0 - 5", ACDurperInd$Bin)
ACDurperInd$Bin <- ifelse(ACDurperInd$YearDuration > 5 & ACDurperInd$YearDuration < 11, "6 - 10", ACDurperInd$Bin)
ACDurperInd$Bin <- ifelse(ACDurperInd$YearDuration > 10 & ACDurperInd$YearDuration < 16, "11 - 15", ACDurperInd$Bin)
ACDurperInd$Bin <- ifelse(ACDurperInd$YearDuration > 15 & ACDurperInd$YearDuration < 21, "16 - 20", ACDurperInd$Bin)

ACDurperInd <- ACDurperInd %>%
  group_by(Bin, Sex) %>%
  summarise(NoInd = n())

ACDurperInd <- as.data.frame(ACDurperInd)
ACDurperInd$Bin <- factor(ACDurperInd$Bin, levels = c("0 - 5",
                                                "6 - 10",
                                                "11 - 15",
                                                "16 - 20"))

ACDurperInd$Sex <- factor(ACDurperInd$Sex, levels = c("Female", "Male", "Unknown"))

PanelC <- ggplot(data = ACDurperInd,
                 mapping = aes(fill=Sex, y=NoInd, x=Bin)) +
  geom_bar(stat = "identity", colour = "black", position = "stack", width = 1) +
  theme_classic() +
  scale_fill_manual(values = c("#d11141", "#00aedb", "#ffc425")) +
  theme(axis.text.x = element_text(colour = "black", face = "plain", size = 13, angle = 90),
        axis.text.y = element_text(colour = "black", face = "plain", size = 13),
        axis.title.x = element_text(colour = "black", face = "plain", size = 13),
        axis.title.y = element_text(colour = "black", face = "plain", size = 13),
        axis.ticks.x=element_blank(),
        legend.text = element_text(colour = "black", face = "plain", size = 13),
        legend.title = element_blank(),
        legend.position = "none") +
  labs(x="Total Years Subjected to AC Events", y="Number of Individual Bears") + 
  ggtitle("C. Duration (Years) of AC Program by\nIndividual Bear")
remove(ACDurperInd)

#Split by SEX
KnownSex <- Data %>% 
  dplyr::filter(Sex != "Unknown") %>%
  group_by(Sex) %>%
  summarise(No.Events = n()) #5717 events tartgeting F, 1068 targeted M
remove(KnownSex)

#AC Duration by sex
#Determine duration of AC by individual
Dur_by_Sex <- Marked_Known %>%
  dplyr::filter(Sex != "Unknown") %>%
  group_by(bear_id, Sex) %>%
  summarise(minyear = min(Year),
            maxyear = max(Year)) %>%
  dplyr::mutate(YearDuration = maxyear - minyear + 1)


#Next, work with AGE. For now, worrk with age class
KnownAge <- Data %>% dplyr::filter(AgeClass == "Adult"|
                                     AgeClass == "YLY"|
                                     AgeClass == "Subadult") #5867 observations

#Get number of each age class
KnownAge %>%
  group_by(AgeClass) %>%
  summarise(No.AC = n()) #Adult = 5033, Sub = 559, 1 or 2 yo = 275 

#Figure panel
KnownAge1 <- KnownAge %>%
  group_by(AgeClass, Sex) %>%
  summarise(No.AC = n())

KnownAge1$AgeClass <- ifelse(KnownAge1$AgeClass == "YLY", "1 or 2 years", KnownAge1$AgeClass)
KnownAge1 <- as.data.frame(KnownAge1)
KnownAge1$Sex <- factor(KnownAge1$Sex, levels = c("Female", "Male", "Unknown"))
KnownAge1$AgeClass <- factor(KnownAge1$AgeClass, levels = c("Adult", "Subadult", "1 or 2 years"))

PanelX <- ggplot(data = KnownAge1,
                 mapping = aes(fill=Sex, y=No.AC, x=AgeClass)) +
  geom_bar(stat = "identity", colour = "black", position = "stack") +
  theme_classic() +
  scale_fill_manual(values = c("#d11141", "#00aedb", "#ffc425")) +
  theme(axis.text.x = element_text(colour = "black", face = "plain", size = 13),
        axis.text.y = element_text(colour = "black", face = "plain", size = 13),
        axis.title.x = element_text(colour = "black", face = "plain", size = 13),
        axis.title.y = element_text(colour = "black", face = "plain", size = 13),
        legend.text = element_text(colour = "black", face = "plain", size = 13),
        legend.title = element_blank(),
        legend.position = "none") +
  labs(x="Age Class", y="Number of AC Events") + 
  ggtitle("D. Number of AC Events by Age Class")

remove(KnownAge1)
remove(Marked)
remove(KnownAge)
remove(Marked_Known_Sex)
remove(Marked_Known)

#Develop age-sex class summary, targeting no ac events
unique(Data$AgeSexClass)
Data %>% group_by(AgeSexClass) %>%
  summarise(n= n()) #This is a good summary

#Alternate summary: for females, use CUBYEAR
Data$Alt_AgeSexClass <- Data$AgeSexClass
Data$Alt_AgeSexClass <- ifelse(Data$CUBYEAR == "COY",
                               "Female_w_COY",
                               Data$Alt_AgeSexClass)

Data$Alt_AgeSexClass <- ifelse(Data$CUBYEAR == "1YO",
                               "Female_w_1YO",
                               Data$Alt_AgeSexClass)

Data$Alt_AgeSexClass <- ifelse(Data$CUBYEAR == "2YO",
                               "Female_w_2YO",
                               Data$Alt_AgeSexClass)

Data$Alt_AgeSexClass <- ifelse(Data$CUBYEAR == "1_OR_2YO",
                               "Female_w_1_OR_2YO",
                               Data$Alt_AgeSexClass)

Data$Alt_AgeSexClass <- ifelse(Data$CUBYEAR == "DNR",
                               "Female_Cubs_Unk_Age",
                               Data$Alt_AgeSexClass)

unique(Data$Alt_AgeSexClass)
Data %>% group_by(Alt_AgeSexClass) %>%
  summarise(n= n()) #This is a good summary

#Plot by age-sex class
Data$NEWAGE <- Data$AgeClass
Data$NEWAGE <- ifelse(Data$cubpresent == "Y", "F + Cub(s)", Data$NEWAGE)
Data$NEWAGE <- ifelse(Data$NEWAGE == "YLY", "1 or 2 YO", Data$NEWAGE)

AgePlotData <- Data %>%
  dplyr::filter(NEWAGE != "Unknown" &
                  Sex != "Unknown") %>%
  group_by(NEWAGE, Sex) %>%
  summarise(NoAC = n())
AgePlotData <- as.data.frame(AgePlotData)

AgePlotData$NEWAGE <- factor(AgePlotData$NEWAGE, levels = c("Adult",
                                                            "Subadult",
                                                            "1 or 2 YO",
                                                            "F + Cub(s)"))

Data$NEWSEX <- Data$Sex
Data$NEWSEX <- ifelse(Data$CUBYEAR == "COY", "COY", Data$NEWSEX)
Data$NEWSEX <- ifelse(Data$CUBYEAR == "1YO", "1YO", Data$NEWSEX)
Data$NEWSEX <- ifelse(Data$CUBYEAR == "2YO", "2YO", Data$NEWSEX)
Data$NEWSEX <- ifelse(Data$CUBYEAR == "1_OR_2YO", "1 or 2YO", Data$NEWSEX)
Data$NEWSEX <- ifelse(Data$CUBYEAR == "DNR", "Unk. Age", Data$NEWSEX)

AgePlotData2 <- Data %>%
  dplyr::filter(NEWAGE != "Unknown" &
                  Sex != "Unknown") %>%
  group_by(NEWAGE, NEWSEX) %>%
  summarise(NoAC = n())
AgePlotData2 <- as.data.frame(AgePlotData2)

AgePlotData2$NEWAGE <- factor(AgePlotData2$NEWAGE, levels = c("Adult",
                                                            "Subadult",
                                                            "1 or 2 YO",
                                                            "F + Cub(s)"))


AgePlotData2$NEWSEX <- factor(AgePlotData2$NEWSEX, levels = c("Female",
                                                              "Male",
                                                              "COY",
                                                              "1YO",
                                                              "2YO",
                                                              "1 or 2YO",
                                                              "Unk. Age"))

PanelE2 <- ggplot(data = AgePlotData2,
                 mapping = aes(fill=NEWSEX, y=NoAC, x=NEWAGE)) +
  geom_bar(stat = "identity", colour = "black", position = "stack") +
  theme_classic() +
  scale_fill_manual(values = c("#D55E00", "#56B4E9", "#000000",
                               "#F0E442", "#0072B2", "#CC79A7", "#E69F00")) +
  theme(axis.text.x = element_text(colour = "black", face = "plain", size = 13),
        axis.text.y = element_text(colour = "black", face = "plain", size = 13),
        axis.title.x = element_text(colour = "black", face = "plain", size = 13),
        axis.title.y = element_text(colour = "black", face = "plain", size = 13),
        legend.text = element_text(colour = "black", face = "plain", size = 13),
        legend.title = element_blank(),
        legend.position = "none") +
  labs(x="Age Class", y="Number of AC Events") + 
  ggtitle("E. Number of AC Events by Age Class")

remove(AgePlotData)
remove(AgePlotData2)
Data <- Data %>% dplyr:: select(-(c(NEWSEX, NEWAGE)))


#This is much better. It would be more balanced with the alternate way of clasifying females

#I will need one column, NEWAGE, which should have values: Adult, Sub, YLY, F + Cubs
#And a second column, NEWSEX, which should have values M, F, and then the 5 cub groups
Sub <- Data %>%
  dplyr::filter(Sex != "Unknown") %>%
  dplyr::filter(AgeClass != "Unknown")

Sub$NEWAGE <- "TBD"
Sub$NEWSEX <- "TBD"

Sub$NEWSEX <- ifelse(Sub$Alt_AgeSexClass == "SoloAdultFemale" | 
                       Sub$Alt_AgeSexClass == "SubadultFemale"|
                       Sub$Alt_AgeSexClass == "YLYFemale",
                     "Female", Sub$NEWSEX)


Sub$NEWSEX <- ifelse(Sub$Alt_AgeSexClass == "AdultMale" | 
                       Sub$Alt_AgeSexClass == "SubadultMale"|
                       Sub$Alt_AgeSexClass == "YLYMale",
                     "Male", Sub$NEWSEX)


Sub$NEWSEX <- ifelse(Sub$Alt_AgeSexClass == "Female_Cubs_Unk_Age",
                     "Unk. Age", Sub$NEWSEX)
Sub$NEWSEX <- ifelse(Sub$Alt_AgeSexClass == "Female_w_1YO",
                     "1-3 YO", Sub$NEWSEX)
Sub$NEWSEX <- ifelse(Sub$Alt_AgeSexClass == "Female_w_COY",
                     "COY", Sub$NEWSEX)
Sub$NEWSEX <- ifelse(Sub$Alt_AgeSexClass == "Female_w_2YO",
                     "1-3 YO", Sub$NEWSEX)
Sub$NEWSEX <- ifelse(Sub$Alt_AgeSexClass == "Female_w_1_OR_2YO",
                     "1-3 YO", Sub$NEWSEX)

#Now address AGE. Recall we want 4 categories
Sub$NEWAGE <- ifelse(Sub$Alt_AgeSexClass == "Female_Cubs_Unk_Age",
                     "F + Cub(s)", Sub$NEWAGE)
Sub$NEWAGE <- ifelse(Sub$Alt_AgeSexClass == "Female_w_1YO",
                     "F + Cub(s)", Sub$NEWAGE)
Sub$NEWAGE <- ifelse(Sub$Alt_AgeSexClass == "Female_w_COY",
                     "F + Cub(s)", Sub$NEWAGE)
Sub$NEWAGE <- ifelse(Sub$Alt_AgeSexClass == "Female_w_2YO",
                     "F + Cub(s)", Sub$NEWAGE)
Sub$NEWAGE <- ifelse(Sub$Alt_AgeSexClass == "Female_w_1_OR_2YO",
                     "F + Cub(s)", Sub$NEWAGE)

Sub$NEWAGE <- ifelse(Sub$Alt_AgeSexClass == "SoloAdultFemale"|
                       Sub$Alt_AgeSexClass == "AdultMale",
                     "Adult", Sub$NEWAGE)

Sub$NEWAGE <- ifelse(Sub$Alt_AgeSexClass == "SubadultFemale"|
                       Sub$Alt_AgeSexClass == "SubadultMale",
                     "Subadult", Sub$NEWAGE)

Sub$NEWAGE <- ifelse(Sub$Alt_AgeSexClass == "YLYMale"|
                       Sub$Alt_AgeSexClass == "YLYFemale",
                     "1 or 2 YO", Sub$NEWAGE)

AgePlotData <- Sub %>%
  group_by(NEWAGE, NEWSEX) %>%
  summarise(NoAC = n())
AgePlotData <- as.data.frame(AgePlotData)

AgePlotData$NEWAGE <- factor(AgePlotData$NEWAGE, levels = c("Adult",
                                                              "Subadult",
                                                              "1 or 2 YO",
                                                              "F + Cub(s)"))


AgePlotData$NEWSEX <- factor(AgePlotData$NEWSEX, levels = c("Female",
                                                              "Male",
                                                              "COY",
                                                              "1-3 YO",
                                                              "Unk. Age"))
unique(AgePlotData$NEWSEX)

PanelD <- ggplot(data = AgePlotData,
                  mapping = aes(fill=NEWSEX, y=NoAC, x=NEWAGE)) +
  geom_bar(stat = "identity", colour = "black", position = "stack") +
  theme_classic() +
  scale_fill_manual(values = c("#d11141", "#00aedb", "#00b159",
                               "#f37735", "navy")) +
  theme(axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        axis.text.y = element_text(colour = "black", face = "plain", size = 13),
        axis.title.x = element_text(colour = "black", face = "plain", size = 12),
        axis.title.y = element_text(colour = "black", face = "plain", size = 13),
        legend.text = element_text(colour = "black", face = "plain", size = 13),
        legend.title = element_blank(),
        legend.position = "none") +
  labs(x="Age Class", y="Number of AC Events") + 
  ggtitle("D. Number of AC Events by Age Class")


#Get legend
PanelD1 <- ggplot(data = AgePlotData,
                 mapping = aes(fill=NEWSEX, y=NoAC, x=NEWAGE)) +
  geom_bar(stat = "identity", colour = "black", position = "stack") +
  theme_classic() +
  scale_fill_manual(values = c("#d11141", "#00aedb", "#00b159",
                               "#f37735", "navy")) +
  theme(axis.text.x = element_text(colour = "black", face = "plain", size = 13),
        axis.text.y = element_text(colour = "black", face = "plain", size = 13),
        axis.title.x = element_text(colour = "black", face = "plain", size = 13),
        axis.title.y = element_text(colour = "black", face = "plain", size = 13),
        legend.text = element_text(colour = "black", face = "plain", size = 13),
        legend.title = element_blank()) +
  labs(x="Age Class", y="Number of AC Events") + 
  ggtitle("D. Number of AC Events by Age Class")

Leg <- cowplot::get_legend(PanelD1)
grid.newpage()
grid.draw(Leg)
remove(PanelD1)


remove(Sub)
remove(AgePlotData)

#where were bears?
unique(Data$location_new)

#there are too many categories here; reduce
Data$location_new <- ifelse(Data$location_new == "Designated trail", "Trail", Data$location_new)
Data$location_new <- ifelse(Data$location_new == "FPP???", "Unk", Data$location_new)
Data$location_new <- ifelse(Data$location_new == "LeaseLand?", "OtherGreenSpace", Data$location_new)
Data$location_new <- ifelse(Data$location_new == "OtherGreenSpace", "Other", Data$location_new)
Data$location_new <- ifelse(Data$location_new == "SkiHill", "Other", Data$location_new)
Data$location_new <- ifelse(Data$location_new == "XXX", "Unk", Data$location_new)

LocationData <- Data %>% group_by(location_new) %>%
  summarise(NoAC = n())
remove(LocationData)

LocationData <- Data %>% group_by(Sex, location_new) %>%
  summarise(NoAC = n())

LocationData <- as.data.frame(LocationData)

LocationData$Sex <- factor(LocationData$Sex, levels = c("Female", "Male", "Unknown"))

LocationData$location_new <- ifelse(LocationData$location_new == "DayUse", "Day Use", LocationData$location_new)
LocationData$location_new <- ifelse(LocationData$location_new == "GolfCourse", "Golf Course", LocationData$location_new)
LocationData$location_new <- ifelse(LocationData$location_new == "NatEnv", "Natural", LocationData$location_new)
LocationData$location_new <- ifelse(LocationData$location_new == "Unk", "Unknown", LocationData$location_new)


PanelE <- ggplot(data = LocationData, aes(x= reorder(location_new, - NoAC), y = NoAC, fill=Sex)) +
      geom_bar(stat = "identity", colour = "black", position = "stack") +
      theme_classic() +
  scale_fill_manual(values = c("#d11141", "#00aedb", "#ffc425")) +
  theme(axis.text.x = element_text(colour = "black", face = "plain", size = 13, angle = 90),
            axis.text.y = element_text(colour = "black", face = "plain", size = 13),
            axis.title.x = element_text(colour = "black", face = "plain", size = 13),
            axis.title.y = element_text(colour = "black", face = "plain", size = 13),
            legend.text = element_text(colour = "black", face = "plain", size = 13),
            legend.title = element_blank(),
            legend.position = "none") +
      labs(x="Location", y="Number of AC Events") + 
      ggtitle("E. Number of AC Events by Location")
remove(LocationData)

#What were they up to?
unique(Data$bear_activity)

Data %>% group_by(bear_activity) %>%
  summarise(n = n())

#What about attractants
unique(Data$prime_attractant)
unique(Data$second_attractant)
unique(Data$prime_species)
unique(Data$second_species)

Data$prime_attractant <- ifelse(Data$prime_attractant == "Unknown", Data$second_attractant, Data$prime_attractant)
Data$prime_attractant <- ifelse(Data$prime_attractant == "Other", Data$second_attractant, Data$prime_attractant)
Data$prime_attractant <- ifelse(Data$prime_attractant == "Unkown", "Unknown", Data$prime_attractant)

Attractant <- Data %>% dplyr::filter(prime_attractant != "Unknown")
Attractant[!is.na(Attractant$prime_attractant),]

unique(Attractant$prime_attractant)
Attractant$prime_attractant <- ifelse(Attractant$prime_attractant == "NatVeg", "Natural Veg.", Attractant$prime_attractant)
Attractant$prime_attractant <- ifelse(Attractant$prime_attractant == "UnnatVeg", "Unnatural Veg.", Attractant$prime_attractant)
Attractant$prime_attractant <- ifelse(Attractant$prime_attractant == "WildlifeCarcass", "Carcass", Attractant$prime_attractant)
Attractant$prime_attractant <- ifelse(Attractant$prime_attractant == "GCVeg", "Unnatural Veg.", Attractant$prime_attractant)
Attractant$prime_attractant <- ifelse(Attractant$prime_attractant == "PetFood", "Anthropogenic", Attractant$prime_attractant)
Attractant$prime_attractant <- ifelse(Attractant$prime_attractant == "AnthroFood", "Anthropogenic", Attractant$prime_attractant)
Attractant$prime_attractant <- ifelse(Attractant$prime_attractant == "Garbage", "Anthropogenic", Attractant$prime_attractant)
Attractant$prime_attractant <- ifelse(Attractant$prime_attractant == "Garden", "Anthropogenic", Attractant$prime_attractant)
Attractant$prime_attractant <- ifelse(Attractant$prime_attractant == "Insect", "Insects", Attractant$prime_attractant)
Attractant$prime_attractant <- ifelse(Attractant$prime_attractant == "Grain Railway", "Anthropogenic", Attractant$prime_attractant)
Attractant$prime_attractant <- ifelse(Attractant$prime_attractant == "Livestock", "Anthropogenic", Attractant$prime_attractant)

unique(Attractant$prime_attractant)

Attractant %>% group_by(prime_attractant) %>% summarise(n = n())

Attractant2 <- Attractant %>%
  group_by(Sex, prime_attractant) %>% summarise(Count_Attract = n())

Attractant2 <- as.data.frame(Attractant2)

Attractant2$Sex <- factor(Attractant2$Sex, levels = c("Female", "Male", "Unknown"))
Attractant2$prime_attractant <- factor(Attractant2$prime_attractant, 
                                       levels = c("Natural Veg.",
                                                  "Unnatural Veg.",
                                                  "Insects",
                                                  "Carcass",
                                                  "Anthropogenic",
                                                  "Water"))


PanelF <- ggplot(data = Attractant2, aes(x= prime_attractant, y = Count_Attract, fill=Sex)) +
  geom_bar(stat = "identity", colour = "black", position = "stack") +
  theme_classic() +
  scale_fill_manual(values = c("#d11141", "#00aedb", "#ffc425")) +
  theme(axis.text.x = element_text(colour = "black", face = "plain", size = 13, angle = 90),
        axis.text.y = element_text(colour = "black", face = "plain", size = 13),
        axis.title.x = element_text(colour = "black", face = "plain", size = 13),
        axis.title.y = element_text(colour = "black", face = "plain", size = 13),
        legend.text = element_text(colour = "black", face = "plain", size = 13),
        legend.title = element_blank(),
        legend.position = "none") +
  labs(x="Attractant", y="Number of AC Events") + 
  ggtitle("F. Number of AC Events by Attractant")
remove(Attractant2)
remove(Attractant)

#remove panels i don't like
remove(PanelE1)
remove(PanelE2)
remove(PanelX)
remove(PanelF)


#Make one nice summary chart
Events <- Data %>% 
  group_by(Sex, Year) %>% 
  summarise(NoEvents = n())

Events <- as.data.frame(Events)
Events$Sex <- factor(Events$Sex, levels = c("Female", "Male", "Unknown"))

PanelA1 <- ggplot(data = Events,
                 mapping = aes(fill=Sex, y=NoEvents, x=Year)) +
  geom_bar(stat = "identity", colour = "black", position = "stack") +
  theme_classic() +
  scale_fill_manual(values = c("#d11141", "#00aedb", "#ffc425")) +
  theme(axis.text.x = element_text(colour = "black", face = "plain", size = 13),
        axis.text.y = element_text(colour = "black", face = "plain", size = 13),
        axis.title.x = element_text(colour = "black", face = "plain", size = 13),
        axis.title.y = element_text(colour = "black", face = "plain", size = 13),
        legend.text = element_text(colour = "black", face = "plain", size = 13),
        legend.title = element_blank()) +
  labs(x="Year", y="Number of AC Events") + 
  ggtitle("A. Number of AC Events by Year")

Leg1 <- cowplot::get_legend(PanelA1)
grid.newpage()
grid.draw(Leg1)
remove(PanelA1)

AA <- ggarrange(PanelA, PanelB, nrow = 1)
BB <- ggarrange(PanelC, PanelD, nrow = 1)
CC <- ggarrange(PanelE, Leg1, Leg, nrow = 1, widths = c(8,2,2))
DD <- ggarrange(AA, BB, CC, nrow = 3)
#ggsave("Fig1.pdf", DD, width = 8.5, height = 11, dpi = 700,  bg = "white") 

remove(PanelA)
remove(PanelB)
remove(PanelC)
remove(PanelD)
remove(PanelE)
remove(AA)
remove(BB)
remove(CC)
remove(DD)
remove(Leg)
remove(Leg1)
remove(Events)


#Summarise tools-----------------------------------------------------------
#Take a minute to summarise tools used in case you want to use that  in future analyses
Data <- Data %>%
  dplyr::mutate(Total_Tools = Horn + Siren + Bark + Shout + Voice + Clap +
                  ShotgunRack + VehicleApproach + FootApproach + Cracker9 +
                  Cracker12 + Screamer9 + RubberBullet + Paintball + BeanBag +
                  PepperSpray + ThumperGun + Pursuit + PursuitHuman + PursuitHumanDog +
                  Other + TruckBang + Shepherd + ShepherdKBD + ShepherdNoKBD + Blank) %>%
  dplyr::mutate(Sum_Noise = Horn + Siren + Shout + Voice + Clap + Bark +
                  ShotgunRack + TruckBang ) %>%
  dplyr::mutate(Sum_Approach = VehicleApproach + FootApproach) %>%
  dplyr::mutate(Sum_NC_Projectile = Cracker9 +
                  Cracker12 + Screamer9 + Blank) %>%
  dplyr::mutate(Sum_Con_Projectile = RubberBullet + Paintball + BeanBag +
                  PepperSpray + ThumperGun) %>%
  dplyr::mutate(Sum_Pursuit = Pursuit + PursuitHuman + PursuitHumanDog + 
                  Shepherd + ShepherdKBD + ShepherdNoKBD)

#BUT if the projectile didn't hit, it's not contact, just non contact projectile so:
Data$Sum_Con_Projectile <- as.numeric(Data$Sum_Con_Projectile)
Data$Sum_Con_Projectile <- ifelse(Data$Sum_Con_Projectile > 0 & Data$ProjectileHit != 1, NA, Data$Sum_Con_Projectile)

#Replace NAs with a flag of some sort
Data$Sum_Con_Projectile[is.na(Data$Sum_Con_Projectile)] <- 500
Data$Dummy <- 0

Data <- Data %>%
  group_by(Sum_Con_Projectile) %>%
  mutate(Dummy = ifelse(Sum_Con_Projectile == 500, 1, Dummy)) %>%
  ungroup()

Data$Dummy2 <- Data$Sum_NC_Projectile

Data <- Data %>% dplyr::select(-(Sum_NC_Projectile)) %>%
  dplyr::mutate(Sum_NC_Projectile = Dummy + Dummy2) %>%
  dplyr::select(-(c(Dummy, Dummy2)))

unique(Data$Sum_NC_Projectile)
unique(Data$Sum_Con_Projectile)
Data$Sum_Con_Projectile <- ifelse(Data$Sum_Con_Projectile == 500, 0, Data$Sum_Con_Projectile)

#Now include a column with the intensity (number of different tools) of prev Ac encounter
Data <- Data %>%
  group_by(bear_id) %>%
  arrange(Days_since_Jan1_1980, day_sequence) %>%
  mutate(PrevAcIntensity = lag(Total_Tools))

#Remove for unknown bears
Data$PrevAcIntensity <- ifelse(Data$bear_id == "Unknown", NA, Data$PrevAcIntensity)

#Simplify data
Data$AgeClass <- ifelse(Data$AgeClass == "Subadult", "Immature", Data$AgeClass)
Data$AgeClass <- ifelse(Data$AgeClass == "YLY", "Immature", Data$AgeClass)

Data$cubpresent_year <- Data$CUBYEAR
Data$cubpresent_year <- ifelse(Data$cubpresent_year == "NoCubs", "N", "Y")

Data$bear_activity <- ifelse(Data$bear_activity == "Unknown", "Unknown/Other", Data$bear_activity)
Data$bear_activity <- ifelse(Data$bear_activity == "Mating", "Unknown/Other", Data$bear_activity)


#Do some work to reduce complexity of some of these variables
unique(Data$location_new)
Data$location_new <- ifelse(Data$location_new == "GolfCourse", "Diurnal", Data$location_new)
Data$location_new <- ifelse(Data$location_new == "NatEnv", "Diurnal", Data$location_new)
Data$location_new <- ifelse(Data$location_new == "Trail", "Diurnal", Data$location_new)
Data$location_new <- ifelse(Data$location_new == "DayUse", "Diurnal", Data$location_new)
Data$location_new <- ifelse(Data$location_new == "Residential", "AllDay", Data$location_new)
Data$location_new <- ifelse(Data$location_new == "Facility", "AllDay", Data$location_new)
Data$location_new <- ifelse(Data$location_new == "Campground", "AllDay", Data$location_new)
Data$location_new <- ifelse(Data$location_new == "Other", "Unk", Data$location_new)



#Reorder variables
unique(Data$bear_activity)
Data$bear_activity <- factor(Data$bear_activity, levels = c("Unknown/Other", "Travelling", "Feeding", "Resting"))

unique(Data$location_new)
Data$location_new <- factor(Data$location_new, levels = c("Unk",
                                                            "Roadside",
                                                            "AllDay",
                                                            "Diurnal"))

Data$vehicle_mark <- factor(Data$vehicle_mark, levels = c("N", "Y", NA))
Data$cubpresent <- factor(Data$cubpresent, levels = c("N", "Y"))
Data$cubpresent_year <- factor(Data$cubpresent_year, levels = c("N", "Y"))


#Clean up cub data
cubdata <- Data %>%
  dplyr::filter(bear_id != "Unknown") %>%
  dplyr::filter(Sex == "Female")
cubdata <- as.data.frame(cubdata)
cubdata <- cubdata %>%
  dplyr::select(Year, Month, bear_id, No.Cub, CubAge, cubpresent, CUBYEAR,
                cubpresent_year)
cubdata <- unique(cubdata)
#write.csv(cubdata, file = "CubData.csv")
remove(cubdata)

#read in additional cub data that was provided by staff
Cubdata <- read.csv("CubData.csv")
Data1 <- Data
Data1 <- Data1 %>% dplyr::select(-(c(No.Cub, CubAge, CUBYEAR, cubpresent_year)))
Data1$BearidYear <- paste(Data1$bear_id, Data1$Year)
Cubdata$BearidYear <- paste(Cubdata$bear_id, Cubdata$Year)

Data2 <- full_join(Data1, Cubdata, by = "BearidYear")
remove(Cubdata)
remove(Data)
remove(Data1)

Data <- Data2
remove(Data2)

Data <- as.data.frame(Data)
Data <- Data %>%
  dplyr::select(-(c(bear_id.y, Year.y, BearidYear))) %>%
  dplyr::rename("Year" = Year.x,
                "bear_id" = bear_id.x)

#Tolerant vs. responsive bears-----------------------------------------------------------
#Now we need to make a column identofying responsive vs. unresponsive bears
Problem <- Data %>% dplyr::filter(bear_id != "Unknown") %>%
  group_by(bear_id) %>%
  summarise(noACLifetime = n())
Problem$Problem <- ifelse(Problem$noACLifetime > 149, "Problem", "Nope")

Data <- left_join(Data, Problem, by = "bear_id")
remove(Problem)

#Save this dataframe
#write.csv(Data, "FinalDataFrame.csv")
remove(Data)

#Read in cleaned data for first time-------------------------------
Data <- read.csv("FinalDataFrame.csv")


#Begin Arrival Response-----------------------------------
unique(Data$ArrivalResp)
data1 <- Data %>% dplyr::filter(ArrivalResp!= "TBD",
                                ArrivalResp!= "DNR")
D1 <- data1 %>% group_by(ArrivalResp) %>%
  summarise(n = n())
D1 <- D1 %>% dplyr::mutate(perc = n / 6545*100)
remove(D1)

#remove instances in which bear was unaware
data1 <- data1 %>%
  dplyr::filter(ArrivalResp != "Unaware")

#Desirable response = flight of some kind. 
data1$Resp <- 0
data1$Resp <- ifelse(data1$ArrivalResp == "Run", 1, data1$Resp)
data1$Resp <- ifelse(data1$ArrivalResp == "Walk", 1, data1$Resp)

data1 %>% group_by(Resp) %>% summarise(n = n())
#Bears only responded positively in 230 events, which is 3.9%

#Plan to run univariate models
#Create df containong ONLY the outcome variable and the variables I want to test
data2 <- data1 %>%
  dplyr::select(Year, Resp, bear_id, AgeClass, Sex, DistCov, DistObs, vehicle_mark,
                bear_activity, cubpresent, cubpresent_year, location_new, JulDate, Age,
                AC_per_day, Days_since_last_AC, day_sequence, count7N, count14N,
                count30N, count60N, count120N, PrevAcIntensity, Problem)

#For a few categories, I don't want Unknown. Replace Unk with NA
data2$AgeClass <- ifelse(data2$AgeClass == "Unknown", NA, data2$AgeClass)
data2$AgeClass <- factor(data2$AgeClass, levels = c("Adult", "Immature"))

data2$Sex <- ifelse(data2$AgeClass == "Unknown", NA, data2$Sex)
data2$Sex <- factor(data2$Sex, levels = c("Male", "Female"))

data2$Year <- factor(data2$Year)


#Use a GLMM to explore only events in which ID is known
#Start by creating df for known, unproblematic bears.
data3 <- data2 %>%
  dplyr::filter(bear_id != "Unknown") %>%
  dplyr::filter(Problem == "Nope")
data3 <- as.data.frame(data3)
data3_unscaled <- data3 #Save unscaled version

data3$Resp <- factor(data3$Resp, levels = c(0,1))
data3$bear_activity <- factor(data3$bear_activity, levels = c("Unknown/Other",
                                                              "Travelling",
                                                              "Feeding",
                                                              "Resting"))

data3$location_new <- factor(data3$location_new, levels = c("Unk",
                                                              "Roadside",
                                                              "AllDay",
                                                              "Diurnal"))


#And create dataframe for GLM for later. Stash away
data4 <- data2 %>%
  dplyr::filter(bear_id == "Unknown") #n = 1570
data4 <- as.data.frame(data4)
data4_unscaled <- data4 #Save unscaled version

data4$Resp <- factor(data4$Resp, levels = c(0,1))


#And a third for problem bears #3015
data5 <- data2 %>%
  dplyr::filter(bear_id != "Unknown") %>%
  dplyr::filter(Problem == "Problem")
data5 <- as.data.frame(data5)
data5_unscaled <- data5 #Save unscaled version

data5$Resp <- factor(data5$Resp, levels = c(0,1))
data5$bear_activity <- factor(data5$bear_activity, levels = c("Unknown/Other",
                                                              "Travelling",
                                                              "Feeding",
                                                              "Resting"))

data5$location_new <- factor(data5$location_new, levels = c("Unk",
                                                            "Roadside",
                                                            "AllDay",
                                                            "Diurnal"))


#GLMM: Scale and center numeric variables
data3[, sapply(data3, is.numeric)] <- scale(data3[, sapply(data3, is.numeric)])
data3 <- as.data.frame(data3)

data5[, sapply(data5, is.numeric)] <- scale(data5[, sapply(data5, is.numeric)])
data5 <- as.data.frame(data5)


#CONTEXT
Context <- list()
for(i in c(1:6)) {
  if(i==1){ArrResp <- ("DistCov")}
  if(i==2){ArrResp <- ("DistObs")}
  if(i==3){ArrResp <- ("vehicle_mark")}
  if(i==4){ArrResp <- ("bear_activity")}
  if(i==5){ArrResp <- ("location_new")}
  if(i==6){ArrResp <- ("JulDate")}

  
  # Create a data frame to store the results from all the models.
  Context[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(ArrResp)){
    
    model <- glmer(Resp ~ data3[,j] + (1|bear_id), # Create the predictive model
                    data=data3, family = binomial)
    
    Context[[i]][j,1] <- j # First column is the predictor
    Context[[i]][j,2] <- AIC(model) # Second column is AIC
    Context[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    Context[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    Context[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    Context[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    Context[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    Context[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    Context[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(Context[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                                       "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                                       "Marg_R2", "CondR2", "sample_size")
}
Contexta <- dplyr::bind_rows(Context)

Contexta <- Contexta %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)



#DEMOGRAPHY
Demog <- list()
for(i in c(1:5)) {
  if(i==1){ArrResp <- ("AgeClass")}
  if(i==2){ArrResp <- ("Sex")}
  if(i==3){ArrResp <- ("cubpresent")}
  if(i==4){ArrResp <- ("cubpresent_year")}
  if(i==5){ArrResp <- ("Age")}

  
  # Create a data frame to store the results from all the models.
  Demog[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(ArrResp)){
    
    model <- glmer(Resp ~ data3[,j] + (1|bear_id), # Create the predictive model
                    data=data3, family = binomial)
    
    Demog[[i]][j,1] <- j # First column is the predictor
    Demog[[i]][j,2] <- AIC(model) # Second column is AIC
    Demog[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    Demog[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    Demog[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    Demog[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    Demog[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    Demog[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    Demog[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(Demog[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                                       "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                                       "Marg_R2", "CondR2", "sample_size")
}
Demoga <- dplyr::bind_rows(Demog)

Demoga <- Demoga %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)


#AC Attributes
AC <- list()
for(i in c(1:9)) {
  if(i==1){ArrResp <- ("AC_per_day")}
  if(i==2){ArrResp <- ("Days_since_last_AC")}
  if(i==3){ArrResp <- ("day_sequence")}
  if(i==4){ArrResp <- ("count7N")}
  if(i==5){ArrResp <- ("count14N")}
  if(i==6){ArrResp <- ("count30N")}
  if(i==7){ArrResp <- ("count60N")}
  if(i==8){ArrResp <- ("count120N")}
  if(i==9){ArrResp <- ("PrevAcIntensity")}
  

  # Create a data frame to store the results from all the models.
  AC[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(ArrResp)){
    
    model <- glmer(Resp ~ data3[,j] + (1|bear_id), # Create the predictive model
                 data=data3, family = binomial)
    
    AC[[i]][j,1] <- j # First column is the predictor
    AC[[i]][j,2] <- AIC(model) # Second column is AIC
    AC[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    AC[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    AC[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    AC[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    AC[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    AC[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    AC[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(AC[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                                      "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                                      "Marg_R2", "CondR2", "sample_size")
}
ACa <- dplyr::bind_rows(AC)

ACa <- ACa %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
              UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)


#Bind these three tables
GLMM_Analysis1a_Univariates <- rbind(Contexta, Demoga, ACa)

#Write to CSV
#write.csv(GLMM_Analysis1a_Univariates, file = "GLMM_Analysis1a_UnivariatesNP.csv")


#For a few of these with categorical variables, it will be easier to determine
#All info using individual models. 
Mod1 <- glmer(Resp~(1|bear_id) + bear_activity, data = data3, family = "binomial")
summary(Mod1)
confint(Mod1, method = "Wald")
r2_nakagawa(Mod1)

Mod1a <- glmer(Resp~(1|bear_id) +location_new, data = data3, family = "binomial")
summary(Mod1a)
confint(Mod1a, method = "Wald")
r2_nakagawa(Mod1a)

Mod1b <- glmer(Resp~(1|bear_id) + I(JulDate^2) + JulDate, data = data3, family = "binomial")
summary(Mod1b)
confint(Mod1b, method = "Wald")
r2_nakagawa(Mod1b)

Mod1c <- glmer(Resp~(1|bear_id) + I(Age^2) + Age, data = data3, family = "binomial")
summary(Mod1c)
confint(Mod1c, method = "Wald")
r2_nakagawa(Mod1c)

#Context: retain Jul Date, locattion, behaviour
data3context <- data3 %>% 
  dplyr::select(Resp, bear_id, bear_activity, location_new, JulDate, Year)

#Dmeography, Retain age, age class
data3demog <- data3 %>% 
  dplyr::select(Resp, bear_id, AgeClass, Age)

#AC Retain
data3AC <- data3 %>% 
  dplyr::select(Resp, bear_id, count7N, count14N, count30N, count120N)

#Repeat for problem bears
#CONTEXT
Context <- list()
for(i in c(1:5)) {
  if(i==1){ArrResp <- ("DistCov")}
  if(i==2){ArrResp <- ("DistObs")}
  #if(i==3){ArrResp <- ("vehicle_mark")}
  if(i==3){ArrResp <- ("bear_activity")}
  if(i==4){ArrResp <- ("location_new")}
  if(i==5){ArrResp <- ("JulDate")}
  
  
  # Create a data frame to store the results from all the models.
  Context[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(ArrResp)){
    
    model <- glmer(Resp ~ data5[,j] + (1|bear_id), # Create the predictive model
                   data=data5, family = binomial)
    
    Context[[i]][j,1] <- j # First column is the predictor
    Context[[i]][j,2] <- AIC(model) # Second column is AIC
    Context[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    Context[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    Context[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    Context[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    Context[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    Context[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    Context[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(Context[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                              "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                              "Marg_R2", "CondR2", "sample_size")
}
Contexta <- dplyr::bind_rows(Context)

Contexta <- Contexta %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)



#DEMOGRAPHY
Demog <- list()
for(i in c(1:4)) {
  if(i==1){ArrResp <- ("AgeClass")}
  #if(i==2){ArrResp <- ("Sex")}
  if(i==2){ArrResp <- ("cubpresent")}
  if(i==3){ArrResp <- ("cubpresent_year")}
  if(i==4){ArrResp <- ("Age")}
  
  
  # Create a data frame to store the results from all the models.
  Demog[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(ArrResp)){
    
    model <- glmer(Resp ~ data5[,j] + (1|bear_id), # Create the predictive model
                   data=data5, family = binomial)
    
    Demog[[i]][j,1] <- j # First column is the predictor
    Demog[[i]][j,2] <- AIC(model) # Second column is AIC
    Demog[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    Demog[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    Demog[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    Demog[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    Demog[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    Demog[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    Demog[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(Demog[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                            "Marg_R2", "CondR2", "sample_size")
}
Demoga <- dplyr::bind_rows(Demog)

Demoga <- Demoga %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)


#AC Attributes
AC <- list()
for(i in c(1:9)) {
  if(i==1){ArrResp <- ("AC_per_day")}
  if(i==2){ArrResp <- ("Days_since_last_AC")}
  if(i==3){ArrResp <- ("day_sequence")}
  if(i==4){ArrResp <- ("count7N")}
  if(i==5){ArrResp <- ("count14N")}
  if(i==6){ArrResp <- ("count30N")}
  if(i==7){ArrResp <- ("count60N")}
  if(i==8){ArrResp <- ("count120N")}
  if(i==9){ArrResp <- ("PrevAcIntensity")}
  
  
  # Create a data frame to store the results from all the models.
  AC[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(ArrResp)){
    
    model <- glmer(Resp ~ data5[,j] + (1|bear_id), # Create the predictive model
                   data=data5, family = binomial)
    
    AC[[i]][j,1] <- j # First column is the predictor
    AC[[i]][j,2] <- AIC(model) # Second column is AIC
    AC[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    AC[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    AC[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    AC[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    AC[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    AC[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    AC[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(AC[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                         "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                         "Marg_R2", "CondR2", "sample_size")
}
ACa <- dplyr::bind_rows(AC)

ACa <- ACa %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)


#Bind these three tables
GLMM_Analysis1a_Univariates_Problem <- rbind(Contexta, Demoga, ACa)

#Write to CSV
#write.csv(GLMM_Analysis1a_Univariates_Problem, file = "GLMM_Analysis1a_UnivariatesProblem.csv")


#For a few of these with categorical variables, it will be easier to determine
#All info using individual models. 
Mod1 <- glmer(Resp~(1|bear_id) + bear_activity, data = data5, family = "binomial")
summary(Mod1)
confint(Mod1, method = "Wald")
r2_nakagawa(Mod1)

Mod1a <- glmer(Resp~(1|bear_id) +location_new, data = data5, family = "binomial")
summary(Mod1a)
confint(Mod1a, method = "Wald")
r2_nakagawa(Mod1a)

Mod1b <- glmer(Resp~(1|bear_id) + I(JulDate^2) + JulDate, data = data5, family = "binomial")
summary(Mod1b)
confint(Mod1b, method = "Wald")
r2_nakagawa(Mod1b)

Mod1c <- glmer(Resp~(1|bear_id) + I(Age^2) + Age, data = data5, family = "binomial")
summary(Mod1c)
confint(Mod1c, method = "Wald")
r2_nakagawa(Mod1c)

#Context: retain Jul Date, locattion, behaviour
data5context <- data5 %>% 
  dplyr::select(Resp, bear_id, bear_activity, location_new, JulDate, DistObs)

#Dmeography, Retain age, cub present year
data5demog <- data5 %>% 
  dplyr::select(Resp, bear_id, cubpresent_year, Age)

#AC Retain
data5AC <- data5 %>% 
  dplyr::select(Resp, bear_id, Days_since_last_AC, count7N, count14N, count30N, 
                count60N, count120N)


#Proceed with context variables for unproblematic bears
str(data3context)
unique(data3context$bear_activity)
unique(data3context$location_new)
unique(data3context$JulDate)

#No NA or correlation or anything to deal with

# fit context model with all parameters
AllSubsGLMM_Context<-glmer(Resp~(1|bear_id) + bear_activity + location_new +
                     JulDate + I(JulDate^2), 
                   data = data3context, family = "binomial", na.action = "na.fail",
                   control = glmerControl(optimizer = "bobyqa"))
#Check for overdispersion in global model
check_overdispersion(AllSubsGLMM_Context) #No overdispersion

GLMMresults_context<-dredge(AllSubsGLMM_Context, trace = 2)
GLMMresults_context


#Two top model
GLMM_context1 <- get.models(GLMMresults_context, 1)[[1]]
GLMM_context1 <- glmer(Resp ~  (1 | bear_id) + bear_activity + JulDate,
                       data = data3context,
                       family = "binomial",
                       control = glmerControl(optimizer = "bobyqa"))
GLMM_context1_unscaled <- glmer(Resp ~  (1 | bear_id) + bear_activity + JulDate,
                       data = data3_unscaled,
                       family = "binomial",
                       control = glmerControl(optimizer = "bobyqa"))


GLMM_context2 <- get.models(GLMMresults_context, 2)[[1]]
GLMM_context2 <- glmer(Resp ~  (1 | bear_id) + bear_activity + JulDate + location_new,
                       data = data3context,
                       family = "binomial",
                       control = glmerControl(optimizer = "bobyqa"))
GLMM_context2_unscaled <- glmer(Resp ~  (1 | bear_id) + bear_activity + JulDate + location_new,
                       data = data3_unscaled,
                       family = "binomial",
                       control = glmerControl(optimizer = "bobyqa"))

#Get summary for average
GLMMcontextAvg <- model.avg(GLMM_context1, GLMM_context2)
summary(GLMMcontextAvg)
confint(GLMMcontextAvg)

#calculate odds ratio using covariates--BUT THE CONTINUOUS ONES NEED UNSCALED DATA
exp(GLMMcontextAvg$coefficients)
exp(confint(GLMMcontextAvg))

#Get ORs for continuous variables
GLMMcontextAvgunscaled <- model.avg(GLMM_context1_unscaled, GLMM_context2_unscaled)
exp(GLMMcontextAvgunscaled$coefficients)
exp(confint(GLMMcontextAvgunscaled))

#Get model performance metrics
#VIF
check_collinearity(GLMM_context1) #Max 1.00
check_collinearity(GLMM_context2) #Max 1.02


#ROC AUC
roc.GLMMcontext <- roc(data3context$Resp~fitted(GLMM_context1))
auc(roc.GLMMcontext) #0.850

roc.GLMMcontext <- roc(data3context$Resp~fitted(GLMM_context2))
auc(roc.GLMMcontext) #0.839

#Pseudo R2
r2_nakagawa(GLMM_context1) #Cond = 0.423, marg = 0.115
r2_nakagawa(GLMM_context2) #Cond = 0.393, marg = 0.237

#LR Test
ContextNull <- glmer(Resp ~  (1 | bear_id),
                     data = data3context,
                     family = "binomial",
                     control = glmerControl(optimizer = "bobyqa"))

anova(ContextNull, GLMM_context1, test = "Chisq") #P < 0.001
anova(ContextNull, GLMM_context2, test = "Chisq") #P < 0.001


##Proceed with demog variables
str(data3demog)
unique(data3$AgeClass)
unique(data3$Age)

#There are NA values in each category
#For age, subsitute with mean value for group
data3demog <- data3demog %>%
  group_by(Resp) %>%
  mutate(Age = ifelse(is.na(Age) & Resp == 1, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data3demog <- data3demog %>%
  group_by(Resp) %>%
  mutate(Age = ifelse(is.na(Age) & Resp == 0, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

#Do for unscaled too
data3_unscaled <- data3_unscaled %>%
  group_by(Resp) %>%
  mutate(Age = ifelse(is.na(Age) & Resp == 1, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data3_unscaled <- data3_unscaled %>%
  group_by(Resp) %>%
  mutate(Age = ifelse(is.na(Age) & Resp == 0, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()


#Age class--actually there are insufficient immature bears that fled to use this
data3demog %>% group_by(Resp, AgeClass) %>% summarise(n = n())

#No correlation concerns
AllSubsGLMM_Demog<-glmer(Resp~(1|bear_id) + Age + I(Age^2), 
                           data = data3demog, family = "binomial", na.action = "na.fail",
                           control = glmerControl(optimizer = "bobyqa"))
#Check for overdispersion in global model
check_overdispersion(AllSubsGLMM_Demog) #No overdispersion

GLMMresults_demog<-dredge(AllSubsGLMM_Demog, trace = 2)
GLMMresults_demog

#One top models
GLMM_demog1 <- get.models(GLMMresults_demog, 2)[[1]]
GLMM_demog1 <- glmer(Resp ~  (1 | bear_id) + Age,
                       data = data3demog,
                       family = "binomial",
                       control = glmerControl(optimizer = "bobyqa"))
GLMM_demog1_unscaled <- glmer(Resp ~  (1 | bear_id) + Age,
                     data = data3_unscaled,
                     family = "binomial",
                     control = glmerControl(optimizer = "bobyqa"))

#Get summary and CIs
summary(GLMM_demog1)
confint(GLMM_demog1, method = "Wald")

#Get OR
summary(GLMM_demog1_unscaled)
confint(GLMM_demog1_unscaled, method = "Wald")

#Get model performance metrics
#VIF
check_collinearity(GLMM_demog1) #Max 1.00


#ROC AUC
roc.GLMMdemog1 <- roc(data3demog$Resp~fitted(GLMM_demog1))
auc(roc.GLMMdemog1) #0.9953

#Pseudo R2
r2_nakagawa(GLMM_demog1) #Cond = 0.998  , marg = 0.307

#LR Test
DemogNull <- glmer(Resp ~  (1 | bear_id),
                     data = data3demog,
                     family = "binomial",
                     control = glmerControl(optimizer = "bobyqa"))

anova(DemogNull, GLMM_demog1, test = "Chisq") #P < 0.001




##Proceed with AC variables
str(data3AC)
unique(data3AC$count7N)
unique(data3AC$count14N)
unique(data3AC$count30N)
unique(data3AC$count120N)

#NO Na values

#Next step is to check for correlation in the data
#Assess colinearity in data2 (GLMM data)
cor(data3AC[sapply(data3AC, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#Several collinarities here:
#count 7N and count 14n
#count 7n and 30 n
#count 7n and 120 n
#count 14n and count 30n
#count 14n and 120n
#30 and 120

#Make subset term
subset1 <- expression(!(count7N && count14N) + 
                           (count7N && count30N) +
                        (count7N && count120N) +
                           (count14N && count30N) +
                           (count14N && count120N) + 
                           (count30N && count120N))

# fit context model with all parameters
AllSubsGLMM_AC<-glmer(Resp~(1|bear_id) + count7N + count14N + count30N + count120N, 
                         data = data3AC, family = "binomial", na.action = "na.fail",
                         control = glmerControl(optimizer = "bobyqa"))
#Check for overdispersion in global model
check_overdispersion(AllSubsGLMM_AC) #No overdispersion

GLMMresults_AC <-dredge(AllSubsGLMM_AC, trace = 2, subset = subset1)
GLMMresults_AC


#One top models
GLMM_AC1 <- get.models(GLMMresults_AC, 1)[[1]]
GLMM_AC1 <- glmer(Resp ~  (1 | bear_id) + count14N,
                     data = data3AC,
                     family = "binomial",
                     control = glmerControl(optimizer = "bobyqa"))

GLMM_AC1_unscaled <- glmer(Resp ~  (1 | bear_id) + count14N,
                  data = data3_unscaled,
                  family = "binomial",
                  control = glmerControl(optimizer = "bobyqa"))


#Getsummary and CIs
summary(GLMM_AC1)
confint(GLMM_AC1, method = "Wald")

#Get OR
summary(GLMM_AC1_unscaled)
exp(0.03583)

exp(confint(GLMM_AC1_unscaled, method = "Wald"))


#Get model performance metrics
#VIF- one term, so no scope for collineairty

#ROC AUC
roc.GLMMAC <- roc(data3AC$Resp~fitted(GLMM_AC1))
auc(roc.GLMMAC) #0.8119

#Pseudo R2
r2_nakagawa(GLMM_AC1) #Cond = 0.418 , marg = 0.015

#LR Test
ACNull <- glmer(Resp ~  (1 | bear_id),
                     data = data3AC,
                     family = "binomial",
                     control = glmerControl(optimizer = "bobyqa"))

anova(ACNull, GLMM_AC1, test = "Chisq") #P < 0.001

#Before developing charts, remove everything you don't need
remove(ACNull)
remove(ContextNull)
remove(DemogNull)

remove(AllSubsGLMM_AC)
remove(AllSubsGLMM_Context)
remove(AllSubsGLMM_Demog)

remove(ArrResp)
remove(i)
remove(j)
remove(subset1)
remove(model)

remove(roc.GLMMAC)
remove(roc.GLMMcontext)
remove(roc.GLMMdemog1)
remove(roc.GLMMdemog2)

remove(GLMMresults_AC)
remove(GLMMresults_context)
remove(GLMMresults_demog)

remove(Demog)
remove(Demoga)

remove(data1)
remove(data2)




#Repeat for problem bears:
#Proceed with context variables for unproblematic bears
str(data5context)
unique(data5context$bear_activity)
unique(data5context$location_new)
unique(data5context$JulDate)
unique(data5context$DistObs)

#For dist observer, replace NAs with avg for group
data5context <- data5context %>%
  group_by(Resp) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp == 1, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

data5context <- data5context %>%
  group_by(Resp) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp == 0, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

#Do for unscaled too
data5_unscaled <- data5_unscaled %>%
  group_by(Resp) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp == 1, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

data5_unscaled <- data5_unscaled %>%
  group_by(Resp) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp == 0, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()


# fit context model with all parameters
AllSubsGLMM_ContextP<-glmer(Resp~(1|bear_id) + bear_activity + location_new +
                             JulDate + I(JulDate^2) + DistObs, 
                           data = data5context, family = "binomial", na.action = "na.fail",
                           control = glmerControl(optimizer = "bobyqa"))
GLMMresults_contextP<-dredge(AllSubsGLMM_ContextP, trace = 2)
GLMMresults_contextP

#Three top model
GLMM_contextP1 <- get.models(GLMMresults_contextP, 1)[[1]]
GLMM_contextP1 <- glmer(Resp ~  (1 | bear_id) + DistObs + bear_activity + JulDate +
                          I(JulDate^2) + location_new,
                       data = data5context,
                       family = "binomial",
                       control = glmerControl(optimizer = "bobyqa"))
GLMM_contextP1_unscaled <- glmer(Resp ~  (1 | bear_id) + DistObs + bear_activity + JulDate +
                                   I(JulDate^2) + location_new,
                                data = data5_unscaled,
                                family = "binomial",
                                control = glmerControl(optimizer = "bobyqa"))


GLMM_contextP2 <- get.models(GLMMresults_contextP, 2)[[1]]
GLMM_contextP2 <- glmer(Resp ~  (1 | bear_id) + DistObs + bear_activity + JulDate + 
                          I(JulDate^2),
                       data = data5context,
                       family = "binomial",
                       control = glmerControl(optimizer = "bobyqa"))
GLMM_contextP2_unscaled <- glmer(Resp ~  (1 | bear_id) + DistObs + bear_activity + JulDate + 
                                   I(JulDate^2),
                                data = data5_unscaled,
                                family = "binomial",
                                control = glmerControl(optimizer = "bobyqa"))

GLMM_contextP3 <- get.models(GLMMresults_contextP, 3)[[1]]
GLMM_contextP3 <- glmer(Resp ~  (1 | bear_id) + bear_activity + JulDate + location_new +
                          I(JulDate^2),
                        data = data5context,
                        family = "binomial",
                        control = glmerControl(optimizer = "bobyqa"))
GLMM_contextP3_unscaled <- glmer(Resp ~  (1 | bear_id) + bear_activity + JulDate + location_new +
                                   I(JulDate^2),
                                 data = data5_unscaled,
                                 family = "binomial",
                                 control = glmerControl(optimizer = "bobyqa"))


#Get summary for average
GLMMcontextPAvg <- model.avg(GLMM_contextP1, GLMM_contextP2, GLMM_contextP3)
summary(GLMMcontextPAvg)
confint(GLMMcontextPAvg)

#calculate odds ratio using covariates--BUT THE CONTINUOUS ONES NEED UNSCALED DATA
exp(GLMMcontextPAvg$coefficients)
exp(confint(GLMMcontextPAvg))

#Get ORs for continuous variables
GLMMcontextPAvgunscaled <- model.avg(GLMM_contextP1_unscaled, GLMM_contextP2_unscaled, GLMM_contextP3_unscaled)
exp(GLMMcontextPAvgunscaled$coefficients)
exp(confint(GLMMcontextPAvgunscaled))

#Get model performance metrics
#VIF
check_collinearity(GLMM_contextP1) #Max 1.06
check_collinearity(GLMM_contextP2) #Max 1.05
check_collinearity(GLMM_contextP3) #Max 1.05


#ROC AUC
roc.GLMMcontext <- roc(data5context$Resp~fitted(GLMM_contextP1))
auc(roc.GLMMcontext) #0.8299

roc.GLMMcontext <- roc(data5context$Resp~fitted(GLMM_contextP2))
auc(roc.GLMMcontext) #0.8296

roc.GLMMcontext <- roc(data5context$Resp~fitted(GLMM_contextP3))
auc(roc.GLMMcontext) #0.825

#Pseudo R2
r2_nakagawa(GLMM_contextP1) #Cond = 0.482, marg = 0.219
r2_nakagawa(GLMM_contextP2) #Cond = 0.499, marg = 0.112
r2_nakagawa(GLMM_contextP3) #Cond = 0.494, marg = 0.199

#LR Test
ContextNull <- glmer(Resp ~  (1 | bear_id),
                     data = data5context,
                     family = "binomial",
                     control = glmerControl(optimizer = "bobyqa"))

anova(ContextNull, GLMM_contextP1, test = "Chisq") #P < 0.001
anova(ContextNull, GLMM_contextP2, test = "Chisq") #P < 0.001
anova(ContextNull, GLMM_contextP3, test = "Chisq") #P < 0.001


##Proceed with demog variables
str(data5demog)
unique(data5$cubpresent_year)
unique(data5$Age)

#There are NA values in each category
#For age, subsitute with mean value for group
data5demog <- data5demog %>%
  group_by(Resp) %>%
  mutate(Age = ifelse(is.na(Age) & Resp == 1, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data5demog <- data5demog %>%
  group_by(Resp) %>%
  mutate(Age = ifelse(is.na(Age) & Resp == 0, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

#Do for unscaled too
data5_unscaled <- data5_unscaled %>%
  group_by(Resp) %>%
  mutate(Age = ifelse(is.na(Age) & Resp == 1, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data5_unscaled <- data5_unscaled %>%
  group_by(Resp) %>%
  mutate(Age = ifelse(is.na(Age) & Resp == 0, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

#For cubs, say no if unknown
data5demog$cubpresent_year[is.na(data5demog$cubpresent_year)] <- "N"
data5_unscaled$cubpresent_year[is.na(data5_unscaled$cubpresent_year)] <- "N"

#No correlation concerns
AllSubsGLMM_DemogP<-glmer(Resp~(1|bear_id) + Age + I(Age^2) + cubpresent_year, 
                         data = data5demog, family = "binomial", na.action = "na.fail",
                         control = glmerControl(optimizer = "bobyqa"))

GLMMresults_demogP<-dredge(AllSubsGLMM_DemogP, trace = 2)
GLMMresults_demogP


#Two top models
GLMM_demog1P <- get.models(GLMMresults_demogP, 1)[[1]]
GLMM_demog1P <- glmer(Resp ~  (1 | bear_id) + Age + cubpresent_year,
                     data = data5demog,
                     family = "binomial",
                     control = glmerControl(optimizer = "bobyqa"))
GLMM_demog1P_unscaled <- glmer(Resp ~  (1 | bear_id) + Age + cubpresent_year,
                              data = data5_unscaled,
                              family = "binomial",
                              control = glmerControl(optimizer = "bobyqa"))


GLMM_demog2P <- get.models(GLMMresults_demogP, 2)[[1]]
GLMM_demog2P <- glmer(Resp ~  (1 | bear_id) + Age + I(Age^2),
                      data = data5demog,
                      family = "binomial",
                      control = glmerControl(optimizer = "bobyqa"))
GLMM_demog2P_unscaled <- glmer(Resp ~  (1 | bear_id) + Age + I(Age^2),
                               data = data5_unscaled,
                               family = "binomial",
                               control = glmerControl(optimizer = "bobyqa"))


#Model Average
GLMM_demogP_Avg <- model.avg(GLMM_demog1P, GLMM_demog2P)
GLMM_demogP_Avg_unscaled <- model.avg(GLMM_demog1P_unscaled, GLMM_demog2P_unscaled)


#Get summary and CIs
summary(GLMM_demogP_Avg)
confint(GLMM_demogP_Avg)

#Get OR
exp(GLMM_demogP_Avg$coefficients)
exp(confint(GLMM_demogP_Avg))

exp(GLMM_demogP_Avg_unscaled$coefficients)
exp(confint(GLMM_demogP_Avg_unscaled))


#Get model performance metrics
#VIF
check_collinearity(GLMM_demog1P) #Max 1.18
check_collinearity(GLMM_demog2P) #Max 1.00


#ROC AUC
roc.GLMMdemog1 <- roc(data5demog$Resp~fitted(GLMM_demog1P))
auc(roc.GLMMdemog1) #0.765

roc.GLMMdemog1 <- roc(data5demog$Resp~fitted(GLMM_demog2P))
auc(roc.GLMMdemog1) #0.7315

#Pseudo R2
r2_nakagawa(GLMM_demog1P) #Cond = 0.678  , marg = 0.040
r2_nakagawa(GLMM_demog2P) #Cond = 0.690  , marg = 0.026


#LR Test
DemogNull <- glmer(Resp ~  (1 | bear_id),
                   data = data5demog,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

anova(DemogNull, GLMM_demog1P, test = "Chisq") #P < 0.001
anova(DemogNull, GLMM_demog2P, test = "Chisq") #P < 0.001




##Proceed with AC variables
str(data5AC)
unique(data5AC$count7N)
unique(data5AC$count14N)
unique(data5AC$count30N)
unique(data5AC$count120N)

#NA values in days since last AC. replace with group means
#For age, subsitute with mean value for group
data5AC <- data5AC %>%
  group_by(Resp) %>%
  mutate(Days_since_last_AC = ifelse(is.na(Days_since_last_AC) & Resp == 1, mean(Days_since_last_AC, na.rm = TRUE), Days_since_last_AC)) %>%
  ungroup()

data5AC <- data5AC %>%
  group_by(Resp) %>%
  mutate(Days_since_last_AC = ifelse(is.na(Days_since_last_AC) & Resp == 0, mean(Days_since_last_AC, na.rm = TRUE), Days_since_last_AC)) %>%
  ungroup()

#Do for unscaled too
data5_unscaled <- data5_unscaled %>%
  group_by(Resp) %>%
  mutate(Days_since_last_AC = ifelse(is.na(Days_since_last_AC) & Resp == 1, mean(Days_since_last_AC, na.rm = TRUE), Days_since_last_AC)) %>%
  ungroup()

data5_unscaled <- data5_unscaled %>%
  group_by(Resp) %>%
  mutate(Days_since_last_AC = ifelse(is.na(Days_since_last_AC) & Resp == 0, mean(Days_since_last_AC, na.rm = TRUE), Days_since_last_AC)) %>%
  ungroup()


#Next step is to check for correlation in the data
#Assess colinearity in data2 (GLMM data)
cor(data5AC[sapply(data5AC, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#Several collinarities here:
#count 7N and count 14n
#count 7n and 30 n
#14 and 30
#14 abd 60
#30 and 60
#30 and 120
#60 and 120

#Make subset term
subset1 <- expression(!(count7N && count14N) + 
                        (count7N && count30N) +
                        (count14N && count30N) +
                        (count14N && count60N) + 
                        (count30N && count60N) + 
                        (count60N && count60N) +
                        (count30N && count120N))

# fit context model with all parameters
AllSubsGLMM_ACP<-glmer(Resp~(1|bear_id) + count7N + count14N + count30N + count60N + count120N + Days_since_last_AC, 
                      data = data5AC, family = "binomial", na.action = "na.fail",
                      control = glmerControl(optimizer = "bobyqa"))

GLMMresults_ACP <-dredge(AllSubsGLMM_ACP, trace = 2, subset = subset1)
GLMMresults_ACP


#Two top models
GLMM_ACP1 <- get.models(GLMMresults_ACP, 1)[[1]]
GLMM_ACP1 <- glmer(Resp ~  (1 | bear_id) + count30N,
                  data = data5AC,
                  family = "binomial",
                  control = glmerControl(optimizer = "bobyqa"))

GLMM_ACP1_unscaled <- glmer(Resp ~  (1 | bear_id) + count30N,
                           data = data5_unscaled,
                           family = "binomial",
                           control = glmerControl(optimizer = "bobyqa"))


GLMM_ACP2 <- get.models(GLMMresults_ACP, 2)[[1]]
GLMM_ACP2 <- glmer(Resp ~  (1 | bear_id) + count30N + Days_since_last_AC,
                   data = data5AC,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

GLMM_ACP2_unscaled <- glmer(Resp ~  (1 | bear_id) + count30N + Days_since_last_AC,
                            data = data5_unscaled,
                            family = "binomial",
                            control = glmerControl(optimizer = "bobyqa"))

#Model Average
GLMM_ACP_Avg <- model.avg(GLMM_ACP1, GLMM_ACP2)
GLMM_ACP_Avg_unscaled <- model.avg(GLMM_ACP1_unscaled, GLMM_ACP2_unscaled)


#Get summary and CIs
summary(GLMM_ACP_Avg)
confint(GLMM_ACP_Avg)

#Get OR
exp(GLMM_ACP_Avg_unscaled$coefficients)
exp(confint(GLMM_ACP_Avg_unscaled))


#Getsummary and CIs
summary(GLMM_AC1)
confint(GLMM_AC1, method = "Wald")

#Get OR
summary(GLMM_AC1_unscaled)
exp(0.03583)

exp(confint(GLMM_AC1_unscaled, method = "Wald"))


#Get model performance metrics
check_collinearity(GLMM_ACP2) #1.04

#ROC AUC
roc.GLMMAC <- roc(data5AC$Resp~fitted(GLMM_ACP1))
auc(roc.GLMMAC) #0.7577

roc.GLMMAC <- roc(data5AC$Resp~fitted(GLMM_ACP2))
auc(roc.GLMMAC) #0.7581

#Pseudo R2
r2_nakagawa(GLMM_ACP1) #Cond = 0.543 , marg = 0.056
r2_nakagawa(GLMM_ACP2) #Cond = 0.544 , marg = 0.055

#LR Test
ACNull <- glmer(Resp ~  (1 | bear_id),
                data = data5AC,
                family = "binomial",
                control = glmerControl(optimizer = "bobyqa"))

anova(ACNull, GLMM_ACP1, test = "Chisq") #P < 0.001
anova(ACNull, GLMM_ACP2, test = "Chisq") #P < 0.001

#Before developing charts, remove everything you don't need
remove(ACNull)
remove(ContextNull)
remove(DemogNull)

remove(AllSubsGLMM_AC)
remove(AllSubsGLMM_Context)
remove(AllSubsGLMM_Demog)

remove(ArrResp)
remove(i)
remove(j)
remove(subset1)
remove(model)

remove(roc.GLMMAC)
remove(roc.GLMMcontext)
remove(roc.GLMMdemog1)
remove(roc.GLMMdemog2)

remove(GLMMresults_AC)
remove(GLMMresults_context)
remove(GLMMresults_demog)

remove(Demog)
remove(Demoga)

remove(data1)
remove(data2)


#Before making plots, repeat this process for GLMs (we will make one big plot)
#GLM: Scale and center numeric variables
data4[, sapply(data4, is.numeric)] <- scale(data4[, sapply(data4, is.numeric)])
data4 <- as.data.frame(data4)

data4$bear_activity <- factor(data4$bear_activity, levels = c("Unknown/Other",
                                                              "Travelling",
                                                              "Feeding",
                                                              "Resting"))

#CONTEXT
Context <- list()
for(i in c(1:5)) {
  if(i==1){ArrResp <- ("DistCov")}
  if(i==2){ArrResp <- ("DistObs")}
  #if(i==3){ArrResp <- ("vehicle_mark")}
  if(i==3){ArrResp <- ("bear_activity")}
  if(i==4){ArrResp <- ("location_new")}
  if(i==5){ArrResp <- ("JulDate")}
  
  
  # Create a data frame to store the results from all the models.
  Context[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(ArrResp)){
    
    model <- glm(Resp ~ data4[,j], # Create the predictive model
                 data=data4, family = binomial)
    
    Context[[i]][j,1] <- j # First column is the predictor
    Context[[i]][j,2] <- AIC(model) # Second column is AIC
    Context[[i]][j,3:4] <- model$coefficients # thirs and fourth column are beta for intercept and predictor
    Context[[i]][j,5:6] <- coef(summary(model))[,4] # fifth and sixth column are p values for intercept and predictor
    Context[[i]][j,7:10] <- confint(model) # 7, 8, 9, and 10 are CIs
    Context[[i]][j,11] <- PseudoR2(model, which = "McFadden") # 11 is McFadden R2
    Context[[i]][j,12] <- PseudoR2(model, which = "Nagelkerke") # 12 is McFadden R2
    Context[[i]][j,13] <- nobs(model) # 13 is n
    
  }
  
  colnames(Context[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                                       "Intercept_pval", "Predictor_pval", "Intercept_LowerCI", 
                                       "Predictor_LowerCI", "Intercept_UpperCI", "Predictor_UpperCI",
                                       "McFaddenR2", "NagelkerkeR2", "sample_size")
}
Context <- dplyr::bind_rows(Context)

Context <- Context %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, Predictor_LowerCI,
                Predictor_UpperCI, McFaddenR2, NagelkerkeR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval,
                "LowCI" = Predictor_LowerCI,
                "UppCI" = Predictor_UpperCI)


#DEMOGRAPHY
Demog <- list()
for(i in c(1:1)) {
  #if(i==1){ArrResp <- ("AgeClass")}
  if(i==1){ArrResp <- ("cubpresent")}
  #if(i==2){ArrResp <- ("Sex")}
  
  
  # Create a data frame to store the results from all the models.
  Demog[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(ArrResp)){
    
    model <- glm(Resp ~ data4[,j], # Create the predictive model
                 data=data4, family = binomial)
    
    Demog[[i]][j,1] <- j # First column is the predictor
    Demog[[i]][j,2] <- AIC(model) # Second column is AIC
    Demog[[i]][j,3:4] <- model$coefficients # thirs and fourth column are beta for intercept and predictor
    Demog[[i]][j,5:6] <- coef(summary(model))[,4] # fifth and sixth column are p values for intercept and predictor
    Demog[[i]][j,7:10] <- confint(model) # 7, 8, 9, and 10 are CIs
    Demog[[i]][j,11] <- PseudoR2(model, which = "McFadden") # 11 is McFadden R2
    Demog[[i]][j,12] <- PseudoR2(model, which = "Nagelkerke") # 12 is McFadden R2
    Demog[[i]][j,13] <- nobs(model) # 13 is n
    
  }
  
  colnames(Demog[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                              "Intercept_pval", "Predictor_pval", "Intercept_LowerCI", 
                              "Predictor_LowerCI", "Intercept_UpperCI", "Predictor_UpperCI",
                              "McFaddenR2", "NagelkerkeR2", "sample_size")
}
Demog <- dplyr::bind_rows(Demog)

Demog <- Demog %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, Predictor_LowerCI,
                Predictor_UpperCI, McFaddenR2, NagelkerkeR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval,
                "LowCI" = Predictor_LowerCI,
                "UppCI" = Predictor_UpperCI)

#Bind these two tables
GLM_Analysis1a_Univariates <- rbind(Context, Demog)

#Write to CSV
#write.csv(GLM_Analysis1a_Univariates, file = "GLM_Analysis1a_Univariates.csv")

#For a few of these with categorical variables, it will be easier to determine
#All info using individual models. 
Mod1 <- glm(Resp~bear_activity, data = data4, family = "binomial")
summary(Mod1)
confint(Mod1, method = "Wald")
PseudoR2(Mod1, which = "McFadden")
PseudoR2(Mod1, which = "Nagelkerke")
remove(Mod1)

Mod1X <- glm(Resp~ cubpresent, data = data4, family = "binomial")
summary(Mod1X)
confint(Mod1X, method = "Wald")
PseudoR2(Mod1X, which = "McFadden")
PseudoR2(Mod1X, which = "Nagelkerke")
remove(Mod1X)

Mod1b <- glm(Resp~I(JulDate^2) + JulDate, data = data4, family = "binomial")
summary(Mod1b)
confint(Mod1b, method = "Wald")
PseudoR2(Mod1b, which = "McFadden")
PseudoR2(Mod1b, which = "Nagelkerke")
remove(Mod1b)

#Context: retain Jul Date, locattion, behaviour
data4context <- data4 %>% 
  dplyr::select(Resp, DistObs, bear_activity, JulDate)

#NO relevant subsequent modelling steps for demography or AC 

#Proceed with context variables
str(data4context)
unique(data4context$bear_activity)
unique(data4context$DistObs) #contains NAs
unique(data4context$JulDate)

#replace Na with mean for group
#For dist obs, subsitute with mean value for group
data4context <- data4context %>%
  group_by(Resp) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp == 1, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

data4context <- data4context %>%
  group_by(Resp) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp == 0, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

#Repeat for inscaled
data4_unscaled <- data4_unscaled %>%
  group_by(Resp) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp == 1, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

data4_unscaled <- data4_unscaled %>%
  group_by(Resp) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp == 0, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()


data4context <- as.data.frame(data4context)


# fit context model with all parameters
AllSubsGLM_Context<-glm(Resp~ DistObs + bear_activity +
                             JulDate + I(JulDate^2), 
                           data = data4context, family = "binomial", na.action = "na.fail")

GLMresults_context<-dredge(AllSubsGLM_Context, trace = 2)
GLMresults_context


#Two top model
GLM_context1 <- get.models(GLMresults_context, 1)[[1]]
GLM_context2 <- get.models(GLMresults_context, 2)[[1]]

GLM_context1 <- glm(formula = Resp ~ bear_activity + DistObs + JulDate + I(JulDate^2) + 
                      1, family = "binomial", data = data4context, na.action = "na.fail")

GLM_context2 <- glm(formula = Resp ~ bear_activity + DistObs + JulDate + 1, family = "binomial", 
                    data = data4context, na.action = "na.fail")

#Repeat for unscaled
GLM_context1_unscaled <- glm(formula = Resp ~ bear_activity + DistObs + JulDate + I(JulDate^2) + 
                      1, family = "binomial", data = data4_unscaled, na.action = "na.fail")

GLM_context2_unscaled <- glm(formula = Resp ~ bear_activity + DistObs + JulDate + 1, family = "binomial", 
                    data = data4_unscaled, na.action = "na.fail")


#Average models
GLM_context_avg <- model.avg(GLM_context1, GLM_context2)

#unscaled
GLM_context_avg_unscaled <- model.avg(GLM_context1_unscaled, GLM_context2_unscaled)


#Get summary and CIs
summary(GLM_context_avg)
confint(GLM_context_avg)

#calculate odds ratio using covariates--BUT THE CONTINUOUS ONES NEED UNSCALED DATA
exp(GLM_context_avg$coefficients)
exp(confint(GLM_context_avg))

#Get standard deviation for each variable from original dataframe
data4_unscaled <- data4_unscaled %>%
  group_by(Resp) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp == 1, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

data4_unscaled <- data4_unscaled %>%
  group_by(Resp) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp == 0, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

unscaledstdev <- data4_unscaled %>%
  dplyr::select(JulDate, DistObs) %>%
  summarise(across(everything(), sd))

unscaledstdev <- t(unscaledstdev)
unscaledstdev <- as.data.frame(unscaledstdev)
unscaledstdev <- rownames_to_column(unscaledstdev, var = "Var") %>%
  dplyr::rename("SD_unscaled" = V1)


#Extract coefficients from model
scaled_coefficients <- as.data.frame(coef(GLM_context_avg))

scaled_coefficients <- rownames_to_column(scaled_coefficients, var = "Var")

scaled_coefficients <- scaled_coefficients %>%
  dplyr::rename("Beta_scaled" = "coef(GLM_context_avg)") %>%
  dplyr::filter(Var == "JulDate"|
                  Var == "DistObs"|
                  Var == "I(JulDate^2)")

#Extract confint from scaled model
scaled_confint <- as.data.frame(confint(GLM_context_avg))
scaled_confint <- rownames_to_column(scaled_confint, var = "Var")

colnames(scaled_confint) <- c("Var", "LowCI", "UppCI")

#Join these three dataframes
BetaStDev <- full_join(scaled_coefficients, unscaledstdev, by = "Var")
BetaStDev <- full_join(BetaStDev, scaled_confint, by = "Var")

BetaStDev$SD_unscaled <- ifelse(BetaStDev$Var == "I(JulDate^2)", 35.0404, BetaStDev$SD_unscaled)

#Calculate effect size (odds ratio) fot 1-unit change
#formula for this is the exponent of beta(scaled) X 1 / stdev(unscaled)
UnscaledORs <- BetaStDev %>%
  dplyr::mutate(A = 1/SD_unscaled) %>%
  dplyr::mutate(B = Beta_scaled * A) %>%
  dplyr::mutate(OR_scaled = exp(B)) %>%
  dplyr::mutate(C = LowCI * A) %>%
  dplyr::mutate(OR_LowCI_scaled = exp(C)) %>%
  dplyr::mutate(D = UppCI * A) %>%
  dplyr::mutate(OR_UppCI_scaled = exp(D)) %>%
  dplyr::select(Var, OR_scaled, OR_LowCI_scaled, OR_UppCI_scaled)
UnscaledORs

remove(UnscaledORs)
remove(BetaStDev)
remove(scaled_confint)
remove(scaled_coefficients)
remove(unscaledstdev)

#Get model performance metrics
#VIF
check_collinearity(GLM_context1) #Max 1.14
check_collinearity(GLM_context2) #Max 1.01

#ROC AUC
roc.GLMcontext1 <- roc(data4context$Resp~fitted(GLM_context1))
auc(roc.GLMcontext1) #0.7722

roc.GLMcontext2 <- roc(data4context$Resp~fitted(GLM_context2))
auc(roc.GLMcontext2) #0.7573


#Pseudo R2
PseudoR2(GLM_context1, which = "McFadden") #0.1064128 
PseudoR2(GLM_context1, which = "Nagelkerke") #0.120978 

PseudoR2(GLM_context2, which = "McFadden") #0.09861859 
PseudoR2(GLM_context2, which = "Nagelkerke") #0.1122453 


#LR Test
ContextNull <- glm(Resp ~ 1,
                   data = data4context,
                   family = "binomial")

anova(ContextNull, GLM_context1, test = "Chisq") #P < 0.001
anova(ContextNull, GLM_context2, test = "Chisq") #P < 0.001

#Before developing charts, remove everything you don't need
remove(ContextNull)

remove(Context)
remove(Demog)

remove(AllSubsGLM_Context)

remove(ArrResp)
remove(i)
remove(j)
remove(model)

remove(roc.GLMcontext1)
remove(roc.GLMcontext2)

remove(GLM_Analysis1a_Univariates)

remove(GLMresults_context)

#Start with a coefficient plot. Put different predictor suites in different colours
#Put different known vs. unknown in different shapes
#Plot coefficient estimates
plot_summs(GLMM_context1, GLMM_context2,
           GLMM_AC1,
           GLMM_contextP1,GLMM_contextP2, GLMM_contextP3,
           GLMM_demog1P, GLMM_demog2P,
           GLMM_ACP1,GLMM_ACP2,
           GLM_context1, GLM_context2,
           colors = c("black", "black", "black", "black", "black", "black",
                      "black", "black", "black", "black", "black", "black"))

COEFPLOT <- plot_summs(GLMM_context1, GLMM_context2,
                       GLMM_AC1,
                       GLMM_contextP1,GLMM_contextP2, GLMM_contextP3,
                       GLMM_demog1P, GLMM_demog2P,
                       GLMM_ACP1,GLMM_ACP2,
                       GLM_context1, GLM_context2,
                           colors = c("#b40e38", "#b40e38",
                                      "#ffc425", 
                                      "#ff004d", "#ff004d", "#ff004d",
                                      "#00aedb", "#00aedb",
                                      "#ffeba1", "#ffeba1",
                                      "#e68195", "#e68195"),
                           point.size = 8,
                       point.shape = c(16,16,16,
                                       17,17, 17, 17, 17, 17, 17,
                                       15, 15),
                           coefs = c("Dist. Observer" = "DistObs",
                                     "Travelling" = "bear_activityTravelling",
                                     "Feeding" = "bear_activityFeeding",
                                     "Resting" = "bear_activityResting",
                                     "Location- Roadside" = "location_newRoadside",
                                     "Location- All Day" = "location_newAllDay",
                                     "Location- Day Use" = "location_newDiurnal",
                                     "Julian Date (linear)" = "JulDate",
                                     "Julian Date (quadratic)" = "I(JulDate^2)",
                                     "Cub(s) present (year)" = "cubpresent_yearY",
                                     "Age (linear)" = "Age",
                                     "Age (quadratic)" = "I(Age^2)",
                                     "Days since last AC" = "Days_since_last_AC",
                                     "No. AC in last 14 days" = "count14N",
                                     "No. AC in last 30 days" = "count30N")) +
  theme(legend.position = "none",
        axis.title.x=element_blank(),
        axis.text.y = element_text(colour = "black", face = "plain", size = 12),
        axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        panel.border = element_rect(colour = "black", fill=NA, size=1)) + 
  ggtitle("A. Predictors of Arrival Response") +
  geom_hline(yintercept = c(3.5, 6.5), linetype = "dashed", color = "black", size = 1.5)

#Make marginal plots of specific effects:

#
#Age (problem bears)
#NO AC last 14 days (known)
#No AC last 30 days (problem)
#julian date (known)
#Julian date (unknown)
#Julian date (problem)

Bpreds <- ggpredict(GLMM_context1_unscaled, terms = "JulDate [all]")
B <- ggplot(Bpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
 geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Retreat") +
  xlim(120, 320) +
  ggtitle("B. Julian Date - Responsive Bears") +
  scale_y_continuous(labels = label_number(accuracy = 0.001))
B

Cpreds <- ggpredict(GLMM_contextP1_unscaled, terms = "JulDate [all]")
C <- ggplot(Cpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ff004d", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ff004d", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Retreat") +
  xlim(120, 320) +
  ggtitle("C. Julian Date - Tolerant Bears") +
  scale_y_continuous(labels = label_number(accuracy = 0.001))
C


Dpreds <- ggpredict(GLM_context1_unscaled, terms = "JulDate [all]")
D <- ggplot(Dpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#e68195", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#e68195", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Retreat") +
  xlim(120, 300) +
  ggtitle("D. Julian Date - Unidentified Bears") +
  scale_y_continuous(labels = label_number(accuracy = 0.001))
D

Epreds <- ggpredict(GLMM_demog1P_unscaled, terms = "Age [all]")
E <- ggplot(Epreds, aes(x = x, y = predicted)) +
  geom_line(color = "#00aedb", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#00aedb", alpha = 0.2) +
  theme_classic() +
  labs(x = "Age", y = "Predicted Probability of Retreat") +
  # ylim(0, 0.05) +
  ggtitle("E. Age - Tolerant Bears") +
  scale_y_continuous(labels = label_number(accuracy = 0.001))
E


Fpreds <- ggpredict(GLMM_AC1_unscaled, terms = "count14N [all]")
F <- ggplot(Fpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. AC events in last 14 Days", y = "Predicted Probability of Retreat") +
  # ylim(0, 0.05) +
  ggtitle("F. Prev. AC Exposure - Responsive Bears") +
  scale_y_continuous(labels = label_number(accuracy = 0.001))
F

Gpreds <- ggpredict(GLMM_ACP1, terms = "count30N [all]")
G <- ggplot(Gpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffeba1", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffeba1", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. AC events in last 30 Days", y = "Predicted Probability of Retreat") +
  # ylim(0, 0.05) +
  ggtitle("G. Prev. AC Exposure - Tolerant Bears") +
  scale_y_continuous(labels = label_number(accuracy = 0.001))
G


#Get a legend
LegPlot <- plot_summs(GLMM_AC1, GLMM_AC1, GLMM_AC1, GLMM_AC1,GLMM_AC1, GLMM_AC1,
                       colors = c("#b40e38", "#ff004d", "#e68195",
                                  "#00aedb", 
                                  "#ffc425", "#ffeba1"),
                       point.size = 8,
                       point.shape = c(16,17,15,17,16,17),
                      model.names = c("Context (AC-Responsive Bears)",
                                      "Context (AC-Tolerant Bears)",
                                      "Context (Unknown Bears)",
                                      "Demography (AC-Tolerant Bears)",
                                      "AC Exposure (AC-Responsive Bears)",
                                      "AC Exposure (AC-Tolerant Bears)")) +
  theme(axis.title.x=element_blank(),
        axis.text.y = element_text(colour = "black", face = "plain", size = 12),
        legend.text = element_text(colour = "black", face = "plain", size = 12),
        legend.background = element_rect(color = "black", fill = "transparent"),
        legend.title = element_blank(),
        axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        panel.border = element_rect(colour = "black", fill=NA, size=1)) + 
  ggtitle("A. Predictors of Arrival Response") +
  geom_hline(yintercept = c(1.5, 4.5), linetype = "dashed", color = "black", size = 1.5) + 
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 2, byrow = TRUE),
         shape = guide_legend(nrow = 2, byrow = TRUE))
legend <- get_legend(LegPlot)


#Make a combined plot:
BC <- ggarrange(B, C, ncol = 2)
DE <- ggarrange(D, E, ncol = 2)
FG <- ggarrange(F, G, ncol = 2)
BCDEFG <- ggarrange(BC, DE, FG, ncol = 1)
ArrivalRespPlot <- ggarrange (COEFPLOT, BCDEFG, ncol = 2, widths = c(3,4))
ArrivalRespPlot2 <- ggarrange (ArrivalRespPlot, legend, nrow = 2, heights = c(8,1))

#ggsave("Fig4.pdf", ArrivalRespPlot2, width = 12, height = 9, dpi = 700,  bg = "white") 


#Try a different colour scheme
COEFPLOT <- plot_summs(GLMM_context1, GLMM_context2,
                       GLMM_AC1,
                       GLMM_contextP1,GLMM_contextP2, GLMM_contextP3,
                       GLMM_demog1P, GLMM_demog2P,
                       GLMM_ACP1,GLMM_ACP2,
                       GLM_context1, GLM_context2,
                       colors = c("#b40e38", "#b40e38",
                                  "#b40e38",
                                  "#ffc425", "#ffc425", "#ffc425", 
                                  "#ffc425", "#ffc425", 
                                  "#ffc425", "#ffc425", 
                                  "#00aedb", "#00aedb"),
                       point.size = 8,
                       point.shape = c(16,16,16,
                                       17,17, 17, 17, 17, 17, 17,
                                       15, 15),
                       coefs = c("Dist. Observer" = "DistObs",
                                 "Travelling" = "bear_activityTravelling",
                                 "Feeding" = "bear_activityFeeding",
                                 "Resting" = "bear_activityResting",
                                 "Location- Roadside" = "location_newRoadside",
                                 "Location- All Day" = "location_newAllDay",
                                 "Location- Day Use" = "location_newDiurnal",
                                 "Julian Date (linear)" = "JulDate",
                                 "Julian Date (quadratic)" = "I(JulDate^2)",
                                 "Cub(s) present (year)" = "cubpresent_yearY",
                                 "Age (linear)" = "Age",
                                 "Age (quadratic)" = "I(Age^2)",
                                 "Days since last AC" = "Days_since_last_AC",
                                 "No. AC in last 14 days" = "count14N",
                                 "No. AC in last 30 days" = "count30N")) +
  theme(legend.position = "none",
        axis.title.x=element_blank(),
        axis.text.y = element_text(colour = "black", face = "plain", size = 12),
        axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        panel.border = element_rect(colour = "black", fill=NA, size=1)) + 
  ggtitle("A. Predictors of Arrival Response") +
  geom_hline(yintercept = c(3.5, 6.5), linetype = "dashed", color = "black", size = 1.5)

#Make marginal plots of specific effects:

#
#Age (problem bears)
#NO AC last 14 days (known)
#No AC last 30 days (problem)
#julian date (known)
#Julian date (unknown)
#Julian date (problem)

Bpreds <- ggpredict(GLMM_context1_unscaled, terms = "JulDate [all]")
B <- ggplot(Bpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Flight") +
  xlim(120, 320) +
  ggtitle("B. Effect of Julian Date on Probability of\nFlight Upon Technician Arrival\n(Responsive Bears)") +
  scale_y_continuous(labels = label_number(accuracy = 0.001))
B

Cpreds <- ggpredict(GLMM_contextP1_unscaled, terms = "JulDate [all]")
C <- ggplot(Cpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Flight") +
  xlim(120, 320) +
  ggtitle("C. Effect of Julian Date on Probability of\nFlight Upon Technician Arrival\n(Resistant Bears)") +
  scale_y_continuous(labels = label_number(accuracy = 0.001))
C


Dpreds <- ggpredict(GLM_context1_unscaled, terms = "JulDate [all]")
D <- ggplot(Dpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#00aedb", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#00aedb", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Flight") +
  xlim(120, 300) +
  ggtitle("D. Effect of Julian Date on Probability of\nFlight Upon Technician Arrival\n(Unidentified Bears)") +
  scale_y_continuous(labels = label_number(accuracy = 0.001))
D

Epreds <- ggpredict(GLMM_demog1P_unscaled, terms = "Age [all]")
E <- ggplot(Epreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "Age", y = "Predicted Probability of Flight") +
  # ylim(0, 0.05) +
  ggtitle("E. Effect of Age on Probability of\nFlight Upon Technician Arrival\n(Resistant Bears)") +
  scale_y_continuous(labels = label_number(accuracy = 0.001))
E


Fpreds <- ggpredict(GLMM_AC1_unscaled, terms = "count14N [all]")
F <- ggplot(Fpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. AC events in last 14 Days", y = "Predicted Probability of Flight") +
  # ylim(0, 0.05) +
  ggtitle("F. Effect of AC Exposure on Probability of\nFlight Upon Technician Arrival\n(Responsive Bears)") +
  scale_y_continuous(labels = label_number(accuracy = 0.001))
F

Gpreds <- ggpredict(GLMM_ACP1, terms = "count30N [all]")
G <- ggplot(Gpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. AC events in last 30 Days", y = "Predicted Probability of Flight") +
  # ylim(0, 0.05) +
  ggtitle("G. Effect of AC Exposure on Probability of\nFlight Upon Technician Arrival\n(Resistant Bears)") +
  scale_y_continuous(labels = label_number(accuracy = 0.001))
G


#Get a legend
LegPlot <- plot_summs(GLMM_AC1, GLMM_AC1, GLMM_AC1,
                      colors = c("#b40e38",
                                 "#ffc425",
                                 "#00aedb"),
                      point.size = 8,
                      point.shape = c(16,17,15),
                      model.names = c("Context (AC-Responsive Bears)",
                                      "Context (AC-Resistant Bears)",
                                      "Context (Unknown Bears)")) +
  theme(axis.title.x=element_blank(),
        axis.text.y = element_text(colour = "black", face = "plain", size = 12),
        legend.text = element_text(colour = "black", face = "plain", size = 12),
        legend.background = element_rect(color = "black", fill = "transparent"),
        legend.title = element_blank(),
        axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        panel.border = element_rect(colour = "black", fill=NA, size=1)) + 
  ggtitle("A. Predictors of Arrival Response") +
  geom_hline(yintercept = c(1.5, 4.5), linetype = "dashed", color = "black", size = 1.5) + 
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 1, byrow = TRUE),
         shape = guide_legend(nrow = 1, byrow = TRUE))
legend <- get_legend(LegPlot)


#Make a combined plot:
BC <- ggarrange(B, C, ncol = 2)
DE <- ggarrange(D, E, ncol = 2)
FG <- ggarrange(F, G, ncol = 2)
BCDEFG <- ggarrange(BC, DE, FG, ncol = 1)
ArrivalRespPlot <- ggarrange (COEFPLOT, BCDEFG, ncol = 2, widths = c(3,4))
ArrivalRespPlot2 <- ggarrange (ArrivalRespPlot, legend, nrow = 2, heights = c(8,1))

#ggsave("Fig_August_colour_Option2.png", ArrivalRespPlot2, width = 14, height = 9, dpi = 700,  bg = "white") 



rm(list = setdiff(ls(), "Data"))

#######
#Next point of analysis is effectiveness of AC
#I will measure this in two ways
#Method 1 is whether a bear left at a run (1) or did some other behaviour (0)
#Method 2 is whether a bear required projectiles (0) or not (1)


#Begin Departure at Run--------------------------------------------
Data$bear_activity <- factor(Data$bear_activity, levels = c("Unknown/Other", 
                                                            "Travelling",
                                                            "Feeding",
                                                            "Resting"))
Data$location_new <- factor(Data$location_new, levels = c("Unk",
                                                          "Roadside",
                                                          "AllDay",
                                                          "Diurnal"))


#I will start with method 1
data <- Data %>%
  dplyr::select(bear_id, AgeClass, Sex, DistCov, DistObs, vehicle_mark,
                bear_activity, cubpresent, cubpresent_year, location_new,
                Unaware, Aware, Run, Walk, UnkRetreat, Approach, StandGround,
                Charge, JulDate, Age, Days_since_last_AC, day_sequence,
                count7N, count14N, count30N, count60N, count120N, Total_Tools,
                Sum_Noise, Sum_Approach, Sum_NC_Projectile, Sum_Con_Projectile,
                Sum_Pursuit, PrevAcIntensity, Problem)

#Develop event response column
data$Resp_Event <- "TBD"
data$Resp_Event <- ifelse(data$Run == 1, "Run", data$Resp_Event)
data$Resp_Event <- ifelse(data$Resp_Event != "Run" & data$Walk ==1, "Walk", data$Resp_Event)
data$Resp_Event <- ifelse(data$Resp_Event != "Run" & data$Resp_Event != "Walk" & data$UnkRetreat ==1, "UnkRetreat", data$Resp_Event)
data$Resp_Event <- ifelse(data$Resp_Event == "TBD", "Other", data$Resp_Event)

unique(data$Resp_Event)
data %>% group_by(Resp_Event) %>% summarise(n=n())

#remove unknown response. 
data <- data %>% dplyr::filter(Resp_Event != "UnkRetreat")
data$Resp_Event <- ifelse(data$Resp_Event == "Run", 1, 0)
data$Resp_Event <- factor(data$Resp_Event, levels = c(0,1))
data %>% group_by(Resp_Event) %>% summarise(n=n())

data1 <- data %>%
  dplyr::select(bear_id, AgeClass, Sex, DistCov, DistObs, vehicle_mark, bear_activity,
                cubpresent, cubpresent_year, location_new, JulDate, Age, Days_since_last_AC,
                day_sequence, count7N, count14N, count30N, count60N, count120N, Total_Tools,
                Sum_Noise, Sum_Approach, Sum_NC_Projectile, Sum_Con_Projectile, Sum_Pursuit,
                PrevAcIntensity, Resp_Event, Problem)


data1$AgeClass <- ifelse(data1$AgeClass == "Unknown", NA, data1$AgeClass)
data1$AgeClass <- factor(data1$AgeClass, levels = c("Adult", "Immature"))

data1$Sex <- ifelse(data1$Sex == "Unknown", NA, data1$Sex)
data1$Sex <- factor(data1$Sex, levels = c("Male", "Female"))

#I think whether or not each tool occured (rather than count tool) is more important
data1$Noise <- "0"
data1$Approach <- "0"
data1$NCProj <- "0"
data1$ConProj <- "0"
data1$Pursuit <- "0"

data1$Noise <- ifelse(data1$Sum_Noise > 0, "1", "0")
data1$Approach <- ifelse(data1$Sum_Approach > 0, "1", "0")
data1$NCProj <- ifelse(data1$Sum_NC_Projectile > 0, "1", "0")
data1$ConProj <- ifelse(data1$Sum_Con_Projectile > 0, "1", "0")
data1$Pursuit <- ifelse(data1$Sum_Pursuit > 0, "1", "0")

data1$Noise <- factor(data1$Noise, levels = c(0,1))
data1$Approach <- factor(data1$Approach, levels = c(0,1))
data1$NCProj <- factor(data1$NCProj, levels = c(0,1))
data1$ConProj <- factor(data1$ConProj, levels = c(0,1))
data1$Pursuit <- factor(data1$Pursuit, levels = c(0,1))

data1 <- data1 %>%
  dplyr::select(-(c(Sum_Con_Projectile, Sum_Noise, Sum_Pursuit, Sum_Approach,
                    Sum_NC_Projectile)))

#Split into known(problem + not problem) and unknown bears
data2 <- data1 %>% dplyr::filter(bear_id != "Unknown") %>% dplyr::filter(Problem != "Problem")
data3 <- data1 %>% dplyr::filter(bear_id == "Unknown")
data4 <- data1 %>% dplyr::filter(bear_id != "Unknown") %>% dplyr::filter(Problem == "Problem")


#Scale and center numeric variables
data2_unscaled <- data2
data3_unscaled <- data3
data4_unscaled <- data4

data2[, sapply(data2, is.numeric)] <- scale(data2[, sapply(data2, is.numeric)])
data3[, sapply(data3, is.numeric)] <- scale(data3[, sapply(data3, is.numeric)])
data4[, sapply(data4, is.numeric)] <- scale(data4[, sapply(data4, is.numeric)])

data2 <- as.data.frame(data2)
data3 <- as.data.frame(data3)
data4 <- as.data.frame(data4)

#remove some DFs
remove(data)
remove(data1)

#Complete univariate modelling

#
Context <- list()
for(i in c(1:6)) {
  if(i==1){EvResp <- ("DistCov")}
  if(i==2){EvResp <- ("DistObs")}
  if(i==3){EvResp <- ("vehicle_mark")} #singular fit!
  if(i==4){EvResp <- ("bear_activity")}
  if(i==5){EvResp <- ("location_new")}
  if(i==6){EvResp <- ("JulDate")}
  
  
  # Create a data frame to store the results from all the models.
  Context[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(EvResp)){
    
    model <- glmer(Resp_Event ~ data2[,j] + (1|bear_id), # Create the predictive model
                   data=data2, family = binomial)
    
    Context[[i]][j,1] <- j # First column is the predictor
    Context[[i]][j,2] <- AIC(model) # Second column is AIC
    Context[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    Context[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    Context[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    Context[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    Context[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    Context[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    Context[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(Context[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                                    "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                                    "Marg_R2", "CondR2", "sample_size")
}
Context <- dplyr::bind_rows(Context)

Context <- Context %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)

#Model a few of these independently
mod1 <- glmer(Resp_Event ~(1|bear_id) + bear_activity,
              data=data2, family = binomial)
summary(mod1)
confint(mod1, method = "Wald")
r2_nakagawa(mod1)
remove(mod1)

mod2 <- glmer(Resp_Event ~(1|bear_id) + location_new,
              data=data2, family = binomial)
summary(mod2)
confint(mod2, method = "Wald")
r2_nakagawa(mod2)
remove(mod2)

mod3 <- glmer(Resp_Event ~(1|bear_id) + JulDate + I(JulDate^2),
              data=data2, family = binomial)
summary(mod3)
confint(mod3, method = "Wald")
r2_nakagawa(mod3)
remove(mod3)


#Proceed with Dmeography
Demog <- list()
for(i in c(1:5)) {
  if(i==1){EvResp <- ("AgeClass")} #singular fit!!
  if(i==2){EvResp <- ("Sex")}
  if(i==3){EvResp <- ("cubpresent")}
  if(i==4){EvResp <- ("cubpresent_year")}
  if(i==5){EvResp <- ("Age")}

  
  # Create a data frame to store the results from all the models.
  Demog[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(EvResp)){
    
    model <- glmer(Resp_Event ~ data2[,j] + (1|bear_id), # Create the predictive model
                   data=data2, family = binomial)
    
    Demog[[i]][j,1] <- j # First column is the predictor
    Demog[[i]][j,2] <- AIC(model) # Second column is AIC
    Demog[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    Demog[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    Demog[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    Demog[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    Demog[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    Demog[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    Demog[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(Demog[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                                    "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                                    "Marg_R2", "CondR2", "sample_size")
}
Demog <- dplyr::bind_rows(Demog)

Demog <- Demog %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)


mod7 <- glmer(Resp_Event ~(1|bear_id) + Age + I(Age^2),
              data=data2, family = binomial)
summary(mod7)
confint(mod7, method = "Wald")
r2_nakagawa(mod7)
remove(mod7)

#Next do AC exposure
ACExp <- list()
for(i in c(1:8)) {
  if(i==1){EvResp <- ("Days_since_last_AC")}
  if(i==2){EvResp <- ("day_sequence")}
  if(i==3){EvResp <- ("count7N")}
  if(i==4){EvResp <- ("count14N")}
  if(i==5){EvResp <- ("count30N")}
  if(i==6){EvResp <- ("count60N")}
  if(i==7){EvResp <- ("count120N")}
  if(i==8){EvResp <- ("PrevAcIntensity")}
  
  
  # Create a data frame to store the results from all the models.
  ACExp[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(EvResp)){
    
    model <- glmer(Resp_Event ~ data2[,j] + (1|bear_id), # Create the predictive model
                   data=data2, family = binomial)
    
    ACExp[[i]][j,1] <- j # First column is the predictor
    ACExp[[i]][j,2] <- AIC(model) # Second column is AIC
    ACExp[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    ACExp[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    ACExp[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    ACExp[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    ACExp[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    ACExp[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    ACExp[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(ACExp[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                            "Marg_R2", "CondR2", "sample_size")
}
ACExp <- dplyr::bind_rows(ACExp)

ACExp <- ACExp %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)


#Finally AC attributes
ACAtt <- list()
for(i in c(1:6)) {
  if(i==1){EvResp <- ("Total_Tools")}
  if(i==2){EvResp <- ("Noise")}
  if(i==3){EvResp <- ("Approach")}
  if(i==4){EvResp <- ("NCProj")}
  if(i==5){EvResp <- ("ConProj")}
  if(i==6){EvResp <- ("Pursuit")}

  
  # Create a data frame to store the results from all the models.
  ACAtt[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(EvResp)){
    
    model <- glmer(Resp_Event ~ data2[,j] + (1|bear_id), # Create the predictive model
                    data=data2, family = binomial)
    
    ACAtt[[i]][j,1] <- j # First column is the predictor
    ACAtt[[i]][j,2] <- AIC(model) # Second column is AIC
    ACAtt[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    ACAtt[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    ACAtt[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    ACAtt[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    ACAtt[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    ACAtt[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    ACAtt[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(ACAtt[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                                       "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                                       "Marg_R2", "CondR2", "sample_size")
}
ACAtt <- dplyr::bind_rows(ACAtt)

ACAtt <- ACAtt %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)

#Bind these four tables
GLMM_Analysis2a_Univariates <- rbind(Context, Demog, ACExp, ACAtt)


#Write to CSV
#write.csv(GLMM_Analysis2a_Univariates, file = "GLMM_Analysis2a_Univariates.csv")
remove(GLMM_Analysis2a_Univariates)
remove(ACAtt)
remove(ACExp)
remove(Context)
remove(Demog)
remove(i)
remove(j)
remove(EvResp)
remove(model)

#Create dataframe containing relevant variables
#Make df for context
data2_context <- data2 %>%
  dplyr::select(bear_id, Resp_Event, bear_activity,
                location_new, JulDate)

#Make df for dmeography
data2_demog <- data2 %>%
  dplyr::select(bear_id, Resp_Event, AgeClass, Age)

#Make df for prev AC
data2_ACExp <- data2 %>%
  dplyr::select(bear_id, Resp_Event, count14N, PrevAcIntensity)

#Make df for AC event attributes
data2_ACAtt <- data2 %>%
  dplyr::select(bear_id, Resp_Event, Total_Tools, Pursuit, Approach, ConProj, Noise)

#Repeat for AGE in demography dataframe
#AGE
data2_demog <- data2_demog %>%
  group_by(Resp_Event) %>%
  mutate(Age = ifelse(is.na(Age) & Resp_Event == 1, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data2_demog <- data2_demog %>%
  group_by(Resp_Event) %>%
  mutate(Age = ifelse(is.na(Age) & Resp_Event == 0, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

#Unscaled
data2_unscaled <- data2_unscaled %>%
  group_by(Resp_Event) %>%
  mutate(Age = ifelse(is.na(Age) & Resp_Event == 1, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data2_unscaled <- data2_unscaled %>%
  group_by(Resp_Event) %>%
  mutate(Age = ifelse(is.na(Age) & Resp_Event == 0, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

#And remove entries with NAs in AC datasets (i.e., 'real NAs')
data2_ACAtt <- na.omit(data2_ACAtt)
data2_ACExp <- na.omit(data2_ACExp)


#Proceed with all subsets modelling for context
#Check for correlation
cor(data2_context[sapply(data2_context, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#No concerns

# fit model with all parameters
Context<-glmer(Resp_Event ~ (1|bear_id) + bear_activity + 
                 location_new + JulDate + I(JulDate^2), 
                 data = data2_context, 
                 family = binomial, 
                 na.action = "na.fail",
                 control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
Contextresults<-dredge(Context, trace = 2)
Contextresults #2 is the sole top model

GLMM_context1 <- get.models(Contextresults, 2)[[1]]

GLMM_context1 <- glmer(Resp_Event ~ bear_activity + JulDate + I(JulDate^2) +  
                         location_new + (1 | bear_id),
                       family = binomial,
                       data = data2_context,
                       control = glmerControl(optimizer = "bobyqa"))

#Repeat with unscaled
GLMM_context1_unscaled <- glmer(Resp_Event ~ bear_activity + JulDate + I(JulDate^2) +  
                                  location_new  + (1 | bear_id),
                       family = binomial,
                       data = data2_unscaled,
                       control = glmerControl(optimizer = "bobyqa"))

#Summary indo
summary(GLMM_context1)
confint(GLMM_context1, method = "Wald" )

#ORs
exp(fixef(GLMM_context1))
exp(confint(GLMM_context1, method = "Wald" ))

#OR for  continuous variables
exp(fixef(GLMM_context1_unscaled))
exp(confint(GLMM_context1, method = "Wald" ))


remove(Context)
remove(Contextresults)

#Get model performance metrics
check_collinearity(GLMM_context1) #1.07

#ROC AUC
roc.1 <- roc(data2_context$Resp_Event~fitted(GLMM_context1))
auc(roc.1) #0.6109
remove(roc.1)

#R2
r2_nakagawa(GLMM_context1)

ContextNull <- glmer(Resp_Event ~  (1 | bear_id),
                     data = data2_context,
                     family = "binomial",
                     control = glmerControl(optimizer = "bobyqa"))

anova(ContextNull, GLMM_context1, test = "Chisq") #P < 0.001
remove(ContextNull)

#Proceed with all subsets modelling for demography
#Check for correlation
cor(data2_demog[sapply(data2_demog, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#No concerns

#Cant replace NA values so omit those cases:
data2_demog <- na.omit(data2_demog)

# fit model with all parameters
Demog<-glmer(Resp_Event ~ (1|bear_id) + Age + AgeClass, 
               data = data2_demog, 
               family = binomial, 
               na.action = "na.fail",
               control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
Demogresults<-dredge(Demog, trace = 2)
Demogresults #2 top models

GLMM_demog1 <- get.models(Demogresults, 1)[[1]]
GLMM_demog2 <- get.models(Demogresults, 2)[[1]]

GLMM_demog1 <- glmer(Resp_Event ~ AgeClass + 
                       (1 | bear_id), family = "binomial",
                     data = data2_demog,
                     control = glmerControl(optimizer = "bobyqa"))
                     
GLMM_demog2 <- glmer(Resp_Event ~ Age + AgeClass +  
                       (1 | bear_id), family = "binomial",
                     data = data2_demog,
                     control = glmerControl(optimizer = "bobyqa"))

#Model average
GLMM_demogAvg <- model.avg(GLMM_demog1, GLMM_demog2)
summary(GLMM_demogAvg)
confint(GLMM_demogAvg)

exp(GLMM_demogAvg$coefficients)
exp(confint(GLMM_demogAvg))

#Repeat with unscaled
GLMM_demog1_unscaled <- glmer(Resp_Event ~ AgeClass + 
                       (1 | bear_id), family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

GLMM_demog2_unscaled <- glmer(Resp_Event ~ Age + AgeClass +  
                       (1 | bear_id), family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

#Model average
GLMM_demogAvg_unscaled <- model.avg(GLMM_demog1_unscaled, GLMM_demog2_unscaled)
exp(GLMM_demogAvg_unscaled$coefficients)
exp(confint(GLMM_demogAvg_unscaled))

remove(Demog)
remove(Demogresults)

exp(GLMM_demogAvg_unscaled$coefficients)
exp(confint(GLMM_demogAvg_unscaled))


#Get model performance metrics
check_collinearity(GLMM_demog1) #1.60
check_collinearity(GLMM_demog2) #1.60


#ROC AUC
roc.1 <- roc(data2_demog$Resp_Event~fitted(GLMM_demog1))
auc(roc.1) #0.5897

roc.2 <- roc(data2_demog$Resp_Event~fitted(GLMM_demog2))
auc(roc.2) #0.5949

remove(roc.1)
remove(roc.2)

#R2
r2_nakagawa(GLMM_demog1) #Cond = NA, marg = 0.042
r2_nakagawa(GLMM_demog2) ##Cond = NA, marg = 0.043


DemogNull <- glmer(Resp_Event ~  (1 | bear_id),
                     data = data2_demog,
                     family = "binomial",
                     control = glmerControl(optimizer = "bobyqa"))

anova(DemogNull, GLMM_demog1, test = "Chisq") #P < 0.001
anova(DemogNull, GLMM_demog2, test = "Chisq") #P = 0.001



#Proceed with all subsets modelling for Previous AC Exposure
#Check for correlation
cor(data2_ACExp[sapply(data2_ACExp, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")

# fit model with all parameters
ACExp<-glmer(Resp_Event ~ (1|bear_id)  + count14N + PrevAcIntensity, 
             data = data2_ACExp, 
             family = binomial, 
             na.action = "na.fail",
             control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
ACExpresults<-dredge(ACExp, trace = 2)
ACExpresults #2 models

GLMMACExp_1 <- get.models(ACExpresults, 1)[[1]]
GLMMACExp_2 <- get.models(ACExpresults, 2)[[1]]

GLMMACExp_1 <- glmer(Resp_Event ~ count14N + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExp_2 <- glmer(Resp_Event ~ PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

#Model average
GLMM_ACExpAvg <- model.avg(GLMMACExp_1, GLMMACExp_2)
summary(GLMM_ACExpAvg)
confint(GLMM_ACExpAvg)

#Create unscaled versions
GLMMACExp_1_unscaled <- glmer(Resp_Event ~ count14N + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExp_2_unscaled <- glmer(Resp_Event ~ PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

#Model average
GLMM_ACExpAvg_unscaled <- model.avg(GLMMACExp_1_unscaled, GLMMACExp_2_unscaled)
summary(GLMM_ACExpAvg_unscaled)
confint(GLMM_ACExpAvg_unscaled)

exp(GLMM_ACExpAvg_unscaled$coefficients)
exp(confint(GLMM_ACExpAvg_unscaled))

remove(ACExp)
remove(ACExpresults)


#Get model performance metrics
check_collinearity(GLMMACExp_1) #1.00


#ROC AUC
roc.1 <- roc(data2_ACExp$Resp_Event~fitted(GLMMACExp_1))
auc(roc.1) #0.6597

roc.2 <- roc(data2_ACExp$Resp_Event~fitted(GLMMACExp_2))
auc(roc.2) #0.6619

remove(roc.1)
remove(roc.2)


#R2
r2_nakagawa(GLMMACExp_1) #Cond 0.091, Marg 0.010
r2_nakagawa(GLMMACExp_2) #cond 0.096, Marg = 0.008

ACExpNull <- glmer(Resp_Event ~  (1 | bear_id),
                   data = data2_ACExp,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

anova(ACExpNull, GLMMACExp_1, test = "Chisq") #P 0.004
anova(ACExpNull, GLMMACExp_2, test = "Chisq") #P 0.004


#Proceed with all subsets modelling for Previous AC Exposure
#Check for correlation
cor(data2_ACAtt[sapply(data2_ACAtt, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")

# fit model with all parameters
ACAtt<-glmer(Resp_Event ~ (1|bear_id) + Total_Tools + Approach + Pursuit + Noise + ConProj, 
             data = data2_ACAtt, 
             family = binomial, 
             na.action = "na.fail",
             control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
ACAttresults<-dredge(ACAtt, trace = 2)
ACAttresults #5 models >:(

GLMMACAtt_1 <- get.models(ACAttresults, 1)[[1]]
GLMMACAtt_2 <- get.models(ACAttresults, 2)[[1]]
GLMMACAtt_3 <- get.models(ACAttresults, 3)[[1]]
GLMMACAtt_4 <- get.models(ACAttresults, 4)[[1]]
GLMMACAtt_5 <- get.models(ACAttresults, 5)[[1]]


GLMMACAtt_1 <- glmer(Resp_Event ~ ConProj + Approach + Noise + Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACAtt,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACAtt_2 <- glmer(Resp_Event ~ ConProj + Approach + Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACAtt,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACAtt_3 <- glmer(Resp_Event ~ Approach + Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACAtt,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACAtt_4 <- glmer(Resp_Event ~ Approach + Total_Tools + ConProj +
                       Noise + Pursuit + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACAtt,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACAtt_5 <- glmer(Resp_Event ~ Approach + Noise + Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACAtt,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACAtt_1_unscaled <- glmer(Resp_Event ~ ConProj + Approach + Noise + Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACAtt_2_unscaled <- glmer(Resp_Event ~ ConProj + Approach + Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACAtt_3_unscaled <- glmer(Resp_Event ~ Approach + Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACAtt_4_unscaled <- glmer(Resp_Event ~ Approach + Total_Tools + ConProj +
                       Noise + Pursuit + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACAtt_5_unscaled <- glmer(Resp_Event ~ Approach + Noise + Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

#Model average
GLMM_ACAttAvg <- model.avg(GLMMACAtt_1, GLMMACAtt_2, GLMMACAtt_3, GLMMACAtt_4, GLMMACAtt_5)
summary(GLMM_ACAttAvg)
confint(GLMM_ACAttAvg)

exp(GLMM_ACAttAvg$coefficients)
exp(confint(GLMM_ACAttAvg))

#Model average
GLMM_ACAttAvg_unscaled <- model.avg(GLMMACAtt_1_unscaled,
                                    GLMMACAtt_2_unscaled,
                                    GLMMACAtt_3_unscaled,
                                    GLMMACAtt_4_unscaled,
                                    GLMMACAtt_5_unscaled)
exp(GLMM_ACAttAvg_unscaled$coefficients)
exp(confint(GLMM_ACAttAvg_unscaled))

remove(ACAtt)
remove(ACAttresults)
remove(subset1)

#Get model performance metrics
check_collinearity(GLMMACAtt_1) #1.59
check_collinearity(GLMMACAtt_2) #1.09
check_collinearity(GLMMACAtt_3) #1.00
check_collinearity(GLMMACAtt_4) #1.64
check_collinearity(GLMMACAtt_5) #1.59


#ROC AUC
roc.1 <- roc(data2_ACAtt$Resp_Event~fitted(GLMMACAtt_1))
auc(roc.1) #0.6706

roc.2 <- roc(data2_ACAtt$Resp_Event~fitted(GLMMACAtt_2))
auc(roc.2) #0.6671

roc.3 <- roc(data2_ACAtt$Resp_Event~fitted(GLMMACAtt_3))
auc(roc.3) #0.6658

roc.3 <- roc(data2_ACAtt$Resp_Event~fitted(GLMMACAtt_4))
auc(roc.3) #0.6718

roc.3 <- roc(data2_ACAtt$Resp_Event~fitted(GLMMACAtt_5))
auc(roc.3) #0.6686

remove(roc.1)
remove(roc.2)
remove(roc.3)

#R2
r2_nakagawa(GLMMACAtt_1)
r2_nakagawa(GLMMACAtt_2)
r2_nakagawa(GLMMACAtt_3)
r2_nakagawa(GLMMACAtt_4)
r2_nakagawa(GLMMACAtt_5)

ACAttNull <- glmer(Resp_Event ~  (1 | bear_id),
                   data = data2_ACAtt,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

anova(ACAttNull, GLMMACAtt_1, test = "Chisq") #P < 0.001
anova(ACAttNull, GLMMACAtt_2, test = "Chisq") #P < 0.001
anova(ACAttNull, GLMMACAtt_3, test = "Chisq") #P < 0.001
anova(ACAttNull, GLMMACAtt_4, test = "Chisq") #P < 0.001
anova(ACAttNull, GLMMACAtt_5, test = "Chisq") #P < 0.001

remove(ACAttNull)
remove(ACExpNull)
remove(DemogNull)


#Repeat for problem bears
#Complete univariate modelling

#
Context <- list()
for(i in c(1:6)) {
  if(i==1){EvResp <- ("DistCov")}
  if(i==2){EvResp <- ("DistObs")}
  if(i==3){EvResp <- ("vehicle_mark")} #singular fit!
  if(i==4){EvResp <- ("bear_activity")}
  if(i==5){EvResp <- ("location_new")}
  if(i==6){EvResp <- ("JulDate")}
  
  
  # Create a data frame to store the results from all the models.
  Context[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(EvResp)){
    
    model <- glmer(Resp_Event ~ data4[,j] + (1|bear_id), # Create the predictive model
                   data=data4, family = binomial)
    
    Context[[i]][j,1] <- j # First column is the predictor
    Context[[i]][j,2] <- AIC(model) # Second column is AIC
    Context[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    Context[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    Context[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    Context[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    Context[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    Context[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    Context[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(Context[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                              "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                              "Marg_R2", "CondR2", "sample_size")
}
Context <- dplyr::bind_rows(Context)

Context <- Context %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)

#Model a few of these independently
mod1 <- glmer(Resp_Event ~(1|bear_id) + bear_activity,
              data=data4, family = binomial)
summary(mod1)
confint(mod1, method = "Wald")
r2_nakagawa(mod1)
remove(mod1)

mod2 <- glmer(Resp_Event ~(1|bear_id) + location_new,
              data=data4, family = binomial)
summary(mod2)
confint(mod2, method = "Wald")
r2_nakagawa(mod2)
remove(mod2)

mod3 <- glmer(Resp_Event ~(1|bear_id) + JulDate + I(JulDate^2),
              data=data4, family = binomial)
summary(mod3)
confint(mod3, method = "Wald")
r2_nakagawa(mod3)
remove(mod3)


#Proceed with Dmeography
Demog <- list()
for(i in c(1:4)) {
  if(i==1){EvResp <- ("AgeClass")} #singular fit!!
#  if(i==2){EvResp <- ("Sex")}
  if(i==2){EvResp <- ("cubpresent")}
  if(i==3){EvResp <- ("cubpresent_year")}
  if(i==4){EvResp <- ("Age")}
  
  
  # Create a data frame to store the results from all the models.
  Demog[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(EvResp)){
    
    model <- glmer(Resp_Event ~ data4[,j] + (1|bear_id), # Create the predictive model
                   data=data4, family = binomial)
    
    Demog[[i]][j,1] <- j # First column is the predictor
    Demog[[i]][j,2] <- AIC(model) # Second column is AIC
    Demog[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    Demog[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    Demog[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    Demog[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    Demog[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    Demog[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    Demog[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(Demog[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                            "Marg_R2", "CondR2", "sample_size")
}
Demog <- dplyr::bind_rows(Demog)

Demog <- Demog %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)


mod7 <- glmer(Resp_Event ~(1|bear_id) + Age + I(Age^2),
              data=data4, family = binomial)
summary(mod7)
confint(mod7, method = "Wald")
r2_nakagawa(mod7)
remove(mod7)

#Next do AC exposure
ACExp <- list()
for(i in c(1:8)) {
  if(i==1){EvResp <- ("Days_since_last_AC")}
  if(i==2){EvResp <- ("day_sequence")}
  if(i==3){EvResp <- ("count7N")}
  if(i==4){EvResp <- ("count14N")}
  if(i==5){EvResp <- ("count30N")}
  if(i==6){EvResp <- ("count60N")}
  if(i==7){EvResp <- ("count120N")}
  if(i==8){EvResp <- ("PrevAcIntensity")}
  
  
  # Create a data frame to store the results from all the models.
  ACExp[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(EvResp)){
    
    model <- glmer(Resp_Event ~ data4[,j] + (1|bear_id), # Create the predictive model
                   data=data4, family = binomial)
    
    ACExp[[i]][j,1] <- j # First column is the predictor
    ACExp[[i]][j,2] <- AIC(model) # Second column is AIC
    ACExp[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    ACExp[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    ACExp[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    ACExp[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    ACExp[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    ACExp[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    ACExp[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(ACExp[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                            "Marg_R2", "CondR2", "sample_size")
}
ACExp <- dplyr::bind_rows(ACExp)

ACExp <- ACExp %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)


#Finally AC attributes
ACAtt <- list()
for(i in c(1:6)) {
  if(i==1){EvResp <- ("Total_Tools")}
  if(i==2){EvResp <- ("Noise")}
  if(i==3){EvResp <- ("Approach")}
  if(i==4){EvResp <- ("NCProj")}
  if(i==5){EvResp <- ("ConProj")}
  if(i==6){EvResp <- ("Pursuit")}
  
  
  # Create a data frame to store the results from all the models.
  ACAtt[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(EvResp)){
    
    model <- glmer(Resp_Event ~ data4[,j] + (1|bear_id), # Create the predictive model
                   data=data4, family = binomial)
    
    ACAtt[[i]][j,1] <- j # First column is the predictor
    ACAtt[[i]][j,2] <- AIC(model) # Second column is AIC
    ACAtt[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    ACAtt[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    ACAtt[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    ACAtt[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    ACAtt[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    ACAtt[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    ACAtt[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(ACAtt[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                            "Marg_R2", "CondR2", "sample_size")
}
ACAtt <- dplyr::bind_rows(ACAtt)

ACAtt <- ACAtt %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)

#Bind these four tables
GLMM_Analysis2a_Univariates <- rbind(Context, Demog, ACExp, ACAtt)

#Write to CSV
#write.csv(GLMM_Analysis2a_Univariates, file = "GLMM_Analysis2a_Univariates.csv")
remove(GLMM_Analysis2a_Univariates)
remove(ACAtt)
remove(ACExp)
remove(Context)
remove(Demog)
remove(i)
remove(j)
remove(EvResp)
remove(model)

#Create dataframe containing relevant variables
#Make df for context
data4_context <- data4 %>%
  dplyr::select(bear_id, Resp_Event, bear_activity,
                location_new, JulDate, DistCov, DistObs)

#Make df for dmeography
data4_demog <- data4 %>%
  dplyr::select(bear_id, Resp_Event, AgeClass, Age, cubpresent, cubpresent_year)

#Make df for prev AC
data4_ACExp <- data4 %>%
  dplyr::select(bear_id, Resp_Event, count7N, count14N, count30N, count60N, count120N)

#Make df for AC event attributes
data4_ACAtt <- data4 %>%
  dplyr::select(bear_id, Resp_Event, Total_Tools, Noise, NCProj, ConProj)

#Deal with NAs
#DistCov
data4_context <- data4_context %>%
  group_by(Resp_Event) %>%
  mutate(DistCov = ifelse(is.na(DistCov) & Resp_Event == 1, mean(DistCov, na.rm = TRUE), DistCov)) %>%
  ungroup()

data4_context <- data4_context %>%
  group_by(Resp_Event) %>%
  mutate(DistCov = ifelse(is.na(DistCov) & Resp_Event == 0, mean(DistCov, na.rm = TRUE), DistCov)) %>%
  ungroup()

#Unscaled
data4_unscaled <- data4_unscaled %>%
  group_by(Resp_Event) %>%
  mutate(DistCov = ifelse(is.na(DistCov) & Resp_Event == 1, mean(DistCov, na.rm = TRUE), DistCov)) %>%
  ungroup()

data4_unscaled <- data4_unscaled %>%
  group_by(Resp_Event) %>%
  mutate(DistCov = ifelse(is.na(DistCov) & Resp_Event == 0, mean(DistCov, na.rm = TRUE), DistCov)) %>%
  ungroup()

#DistObs
data4_context <- data4_context %>%
  group_by(Resp_Event) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp_Event == 1, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

data4_context <- data4_context %>%
  group_by(Resp_Event) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp_Event == 0, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

#Unscaled
data4_unscaled <- data4_unscaled %>%
  group_by(Resp_Event) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp_Event == 1, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

data4_unscaled <- data4_unscaled %>%
  group_by(Resp_Event) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp_Event == 0, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

#AGE in demography dataframe
#AGE
data4_demog <- data4_demog %>%
  group_by(Resp_Event) %>%
  mutate(Age = ifelse(is.na(Age) & Resp_Event == 1, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data4_demog <- data4_demog %>%
  group_by(Resp_Event) %>%
  mutate(Age = ifelse(is.na(Age) & Resp_Event == 0, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

#Unscaled
data4_unscaled <- data4_unscaled %>%
  group_by(Resp_Event) %>%
  mutate(Age = ifelse(is.na(Age) & Resp_Event == 1, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data4_unscaled <- data4_unscaled %>%
  group_by(Resp_Event) %>%
  mutate(Age = ifelse(is.na(Age) & Resp_Event == 0, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

#And remove entries with NAs in AC datasets (i.e., 'real NAs')
data4_ACAtt <- na.omit(data4_ACAtt)
data4_ACExp <- na.omit(data4_ACExp)

#Proceed with all subsets modelling for context
#Check for correlation
cor(data4_context[sapply(data4_context, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#No concerns

# fit model with all parameters
ContextP<-glmer(Resp_Event ~ (1|bear_id) + bear_activity + 
                 location_new + JulDate + I(JulDate^2) + DistCov + DistObs, 
               data = data4_context, 
               family = binomial, 
               na.action = "na.fail",
               control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
ContextresultsP<-dredge(ContextP, trace = 2)
ContextresultsP #4 top models

GLMM_contextP1 <- get.models(ContextresultsP, 2)[[1]]
GLMM_contextP2 <- get.models(ContextresultsP, 4)[[1]]
GLMM_contextP3 <- get.models(ContextresultsP, 5)[[1]]
GLMM_contextP4 <- get.models(ContextresultsP, 6)[[1]]

GLMM_contextP1 <- glmer(Resp_Event ~ bear_activity + DistCov + DistObs +  
                         location_new + (1 | bear_id),
                       family = binomial,
                       data = data4_context,
                       control = glmerControl(optimizer = "bobyqa"))

GLMM_contextP2 <- glmer(Resp_Event ~ bear_activity + DistObs +  
                          location_new + (1 | bear_id),
                        family = binomial,
                        data = data4_context,
                        control = glmerControl(optimizer = "bobyqa"))

GLMM_contextP3 <- glmer(Resp_Event ~ bear_activity + DistCov + DistObs + JulDate +  
                          location_new + (1 | bear_id),
                        family = binomial,
                        data = data4_context,
                        control = glmerControl(optimizer = "bobyqa"))

GLMM_contextP4 <- glmer(Resp_Event ~ bear_activity + JulDate + I(JulDate^2) +  
                          location_new + DistCov + DistObs + (1 | bear_id),
                        family = binomial,
                        data = data4_context,
                        control = glmerControl(optimizer = "bobyqa"))


#Repeat with unscaled
GLMM_contextP1_unscaled <- glmer(Resp_Event ~ bear_activity + DistCov + DistObs +  
                          location_new + (1 | bear_id),
                        family = binomial,
                        data = data4_unscaled,
                        control = glmerControl(optimizer = "bobyqa"))

GLMM_contextP2_unscaled <- glmer(Resp_Event ~ bear_activity + DistObs +  
                          location_new + (1 | bear_id),
                        family = binomial,
                        data = data4_unscaled,
                        control = glmerControl(optimizer = "bobyqa"))

GLMM_contextP3_unscaled <- glmer(Resp_Event ~ bear_activity + DistCov + DistObs + JulDate +  
                          location_new + (1 | bear_id),
                        family = binomial,
                        data = data4_unscaled,
                        control = glmerControl(optimizer = "bobyqa"))

GLMM_contextP4_unscaled <- glmer(Resp_Event ~ bear_activity + JulDate + I(JulDate^2) +  
                          location_new + DistCov + DistObs + (1 | bear_id),
                        family = binomial,
                        data = data4_unscaled,
                        control = glmerControl(optimizer = "bobyqa"))

GLMM_contextP_Avg <- model.avg(GLMM_contextP1, GLMM_contextP2, GLMM_contextP3, GLMM_contextP4)
GLMM_contextp_unscaled_Avg <- model.avg(GLMM_contextP1_unscaled,
                                        GLMM_contextP2_unscaled, 
                                        GLMM_contextP3_unscaled,
                                        GLMM_contextP4_unscaled)

#Summary indo
summary(GLMM_contextP_Avg)
confint(GLMM_contextP_Avg)

#ORs
exp(GLMM_contextP_Avg$coefficients)
exp(confint(GLMM_contextP_Avg))

#OR for  continuous variables
exp(GLMM_contextp_unscaled_Avg$coefficients)
exp(confint(GLMM_contextp_unscaled_Avg))


remove(Context)
remove(Contextresults)

#Get model performance metrics
check_collinearity(GLMM_contextP1) #1.08
check_collinearity(GLMM_contextP2) #1.07
check_collinearity(GLMM_contextP3) #1.10
check_collinearity(GLMM_contextP4) #1.11

#ROC AUC
roc.1 <- roc(data4_context$Resp_Event~fitted(GLMM_contextP1))
auc(roc.1) #0.6109
remove(roc.1)

roc.1 <- roc(data4_context$Resp_Event~fitted(GLMM_contextP2))
auc(roc.1) #0.5787
remove(roc.1)

roc.1 <- roc(data4_context$Resp_Event~fitted(GLMM_contextP3))
auc(roc.1) #0.5799
remove(roc.1)

roc.1 <- roc(data4_context$Resp_Event~fitted(GLMM_contextP4))
auc(roc.1) #0.5813
remove(roc.1)


#R2
r2_nakagawa(GLMM_contextP1)
r2_nakagawa(GLMM_contextP2)
r2_nakagawa(GLMM_contextP3)
r2_nakagawa(GLMM_contextP4)

ContextNull <- glmer(Resp_Event ~  (1 | bear_id),
                     data = data4_context,
                     family = "binomial",
                     control = glmerControl(optimizer = "bobyqa"))

anova(ContextNull, GLMM_contextP1, test = "Chisq") #P < 0.001
anova(ContextNull, GLMM_contextP2, test = "Chisq") #P < 0.001
anova(ContextNull, GLMM_contextP3, test = "Chisq") #P < 0.001
anova(ContextNull, GLMM_contextP4, test = "Chisq") #P < 0.001

remove(ContextNull)

#Proceed with all subsets modelling for demography
#Check for correlation
cor(data4_demog[sapply(data4_demog, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#No concerns

#Change NA cub years to N
data4_demog$cubpresent_year[is.na(data4_demog$cubpresent_year)] <- "N"
data4_unscaled$cubpresent_year[is.na(data4_unscaled$cubpresent_year)] <- "N"


# fit model with all parameters
DemogP<-glmer(Resp_Event ~ (1|bear_id) + Age + I(Age^2) + cubpresent_year + cubpresent, 
             data = data4_demog, 
             family = binomial, 
             na.action = "na.fail",
             control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
DemogresultsP<-dredge(DemogP, trace = 2)
DemogresultsP #2 top models

GLMM_demogP1 <- get.models(DemogresultsP, 1)[[1]]
GLMM_demogP2 <- get.models(DemogresultsP, 2)[[1]]

GLMM_demogP1 <- glmer(Resp_Event ~ Age + I(Age^2) + cubpresent + cubpresent_year + 
                       (1 | bear_id), family = "binomial",
                     data = data4_demog,
                     control = glmerControl(optimizer = "bobyqa"))

GLMM_demogP2 <- glmer(Resp_Event ~ Age + I(Age^2) + cubpresent_year +  
                       (1 | bear_id), family = "binomial",
                     data = data4_demog,
                     control = glmerControl(optimizer = "bobyqa"))

#Model average
GLMM_demogPAvg <- model.avg(GLMM_demogP1, GLMM_demogP2)

#and unscaled:
GLMM_demogP1_unscaled <- glmer(Resp_Event ~ Age + I(Age^2) + cubpresent + cubpresent_year + 
                        (1 | bear_id), family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

GLMM_demogP2_unscaled <- glmer(Resp_Event ~ Age + I(Age^2) + cubpresent_year +  
                        (1 | bear_id), family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

#Model average
GLMM_demogPAvgP_unscaled <- model.avg(GLMM_demogP1_unscaled, GLMM_demogP2_unscaled)

summary(GLMM_demogPAvg)
confint(GLMM_demogPAvg)

exp(GLMM_demogPAvg$coefficients)
exp(confint(GLMM_demogPAvg))

exp(GLMM_demogPAvgP_unscaled$coefficients)
exp(confint(GLMM_demogPAvgP_unscaled))

remove(Demog)
remove(Demogresults)

#Get model performance metrics
check_collinearity(GLMM_demogP1) #1.33
check_collinearity(GLMM_demogP2) #1.16


#ROC AUC
roc.1 <- roc(data4_demog$Resp_Event~fitted(GLMM_demogP1))
auc(roc.1) #0.5914

roc.2 <- roc(data4_demog$Resp_Event~fitted(GLMM_demogP2))
auc(roc.2) #0.5852

remove(roc.1)
remove(roc.2)

#R2
r2_nakagawa(GLMM_demogP1) #
r2_nakagawa(GLMM_demogP2) ##


DemogNull <- glmer(Resp_Event ~  (1 | bear_id),
                   data = data4_demog,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

anova(DemogNull, GLMM_demogP1, test = "Chisq") #P < 0.001
anova(DemogNull, GLMM_demogP2, test = "Chisq") #P = 0.001


#Proceed with all subsets modelling for Previous AC Exposure
#Check for correlation
cor(data4_ACExp[sapply(data4_ACExp, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#cor in 7 and 14
#7 and 30
#14 and 30
#14v and 60
#30 and 60
#30 and 120
#60 and 120

subset1 <- expression(!(count7N && count14N) + 
                        (count7N && count30N) +
                        (count14N && count30N) +
                        (count14N && count60N) + 
                        (count30N && count60N) + 
                        (count30N && count120N) +
                        (count60N && count120N))


# fit model with all parameters
ACExpP<-glmer(Resp_Event ~ (1|bear_id)  + count7N + count14N + count30N + count60N +
               count120N, 
             data = data4_ACExp, 
             family = binomial, 
             na.action = "na.fail",
             control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
ACExpresultsP<-dredge(ACExpP, trace = 2, subset = subset1)
ACExpresultsP #3 models

GLMMACExpP_1 <- get.models(ACExpresultsP, 1)[[1]]
GLMMACExpP_2 <- get.models(ACExpresultsP, 2)[[1]]
GLMMACExpP_3 <- get.models(ACExpresultsP, 3)[[1]]

GLMMACExpP_1 <- glmer(Resp_Event ~ count120N + (1 | bear_id),
                     family = "binomial",
                     data = data4_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExpP_2 <- glmer(Resp_Event ~ count120N + count7N + (1 | bear_id),
                     family = "binomial",
                     data = data4_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExpP_3<- glmer(Resp_Event ~ count120N + count14N + (1 | bear_id),
                      family = "binomial",
                      data = data4_ACExp,
                      control = glmerControl(optimizer = "bobyqa"))


#Model average
GLMM_ACExpPAvg <- model.avg(GLMMACExpP_1, GLMMACExpP_2, GLMMACExpP_3)


#Repeat for unscaled
GLMMACExpP_1_unscaled <-  glmer(Resp_Event ~ count120N + (1 | bear_id),
                      family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

GLMMACExpP_2_unscaled <-  glmer(Resp_Event ~ count120N + count7N + (1 | bear_id),
                      family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

GLMMACExpP_3_unscaled <- glmer(Resp_Event ~ count120N + count14N + (1 | bear_id),
                     family = "binomial",
                     data = data4_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))


#Model average
GLMM_ACExpPAvg_unscaled <-  model.avg(GLMMACExpP_1_unscaled,
                                      GLMMACExpP_2_unscaled,
                                      GLMMACExpP_3_unscaled)

summary(GLMM_ACExpPAvg)
confint(GLMM_ACExpPAvg)

exp(GLMM_ACExpPAvg_unscaled$coefficients)
exp(confint(GLMM_ACExpPAvg_unscaled))

remove(ACExp)
remove(ACExpresults)

#Get model performance metrics
check_collinearity(GLMMACExpP_2) #1.27
check_collinearity(GLMMACExpP_3) #1.48


#ROC AUC
roc.1 <- roc(data4_ACExp$Resp_Event~fitted(GLMMACExpP_1))
auc(roc.1) #0.5368

roc.1 <- roc(data4_ACExp$Resp_Event~fitted(GLMMACExpP_2))
auc(roc.1) #0.5361

roc.1 <- roc(data4_ACExp$Resp_Event~fitted(GLMMACExpP_3))
auc(roc.1) #0.5359

remove(roc.1)


#R2
r2_nakagawa(GLMMACExpP_1) #Cond NA, Marg 0.010
r2_nakagawa(GLMMACExpP_2) #Cond NA, Marg 0.010
r2_nakagawa(GLMMACExpP_3) #Cond NA, Marg 0.010


ACExpNull <- glmer(Resp_Event ~  (1 | bear_id),
                   data = data4_ACExp,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

anova(ACExpNull, GLMMACExpP_1, test = "Chisq") #P <0.001
anova(ACExpNull, GLMMACExpP_2, test = "Chisq") #P <0.001
anova(ACExpNull, GLMMACExpP_3, test = "Chisq") #P <0.001


#Proceed with all subsets modelling for Previous AC Exposure
#Check for correlation
cor(data4_ACAtt[sapply(data4_ACAtt, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")

# fit model with all parameters
ACAttP<-glmer(Resp_Event ~ (1|bear_id) + Total_Tools + Noise + ConProj +NCProj, 
             data = data4_ACAtt, 
             family = binomial, 
             na.action = "na.fail",
             control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
ACAttPresults<-dredge(ACAttP, trace = 2)
ACAttPresults #2 models

GLMMACAttP_1 <- get.models(ACAttPresults, 1)[[1]]
GLMMACAttP_2 <- get.models(ACAttPresults, 2)[[1]]

GLMMACAttP_1 <- glmer(Resp_Event ~ ConProj + NCProj + Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data4_ACAtt,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACAttP_2 <- glmer(Resp_Event ~ ConProj + Noise + NCProj + Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data4_ACAtt,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACAttP_1unscaled <- glmer(Resp_Event ~ ConProj + NCProj + Total_Tools + (1 | bear_id),
                      family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

GLMMACAttP_2unscaled <- glmer(Resp_Event ~ ConProj + Noise + NCProj + Total_Tools + (1 | bear_id),
                      family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

#Model average
GLMM_ACAttPAvg <- model.avg(GLMMACAttP_1, GLMMACAttP_2)
summary(GLMM_ACAttPAvg)
confint(GLMM_ACAttPAvg)

exp(GLMM_ACAttPAvg$coefficients)
exp(confint(GLMM_ACAttPAvg))

#Model average
GLMM_ACAttPAvg_unscaled <- model.avg(GLMMACAttP_1unscaled,
                                     GLMMACAttP_2unscaled)
exp(GLMM_ACAttPAvg_unscaled$coefficients)
exp(confint(GLMM_ACAttPAvg_unscaled))

remove(ACAtt)
remove(ACAttresults)
remove(subset1)

#Get model performance metrics
check_collinearity(GLMMACAttP_1) #1.41
check_collinearity(GLMMACAttP_2) #1.97


#ROC AUC
roc.1 <- roc(data4_ACAtt$Resp_Event~fitted(GLMMACAttP_1))
auc(roc.1) #0.5991

roc.1 <- roc(data4_ACAtt$Resp_Event~fitted(GLMMACAttP_2))
auc(roc.1) #0.5991


remove(roc.1)

#R2
r2_nakagawa(GLMMACAttP_1)
r2_nakagawa(GLMMACAttP_2)

ACAttNull <- glmer(Resp_Event ~  (1 | bear_id),
                   data = data4_ACAtt,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

anova(ACAttNull, GLMMACAttP_1, test = "Chisq") #P < 0.001
anova(ACAttNull, GLMMACAttP_2, test = "Chisq") #P < 0.001

remove(ACAttNull)
remove(ACExpNull)
remove(DemogNull)


#Now move on to univariates for GLMs (unknown bears)
#
Context <- list()
for(i in c(1:6)) {
  if(i==1){EvResp <- ("DistCov")}
  if(i==2){EvResp <- ("DistObs")}
  if(i==3){EvResp <- ("vehicle_mark")}
  if(i==4){EvResp <- ("bear_activity")}
  if(i==5){EvResp <- ("location_new")}
  if(i==6){EvResp <- ("JulDate")}
  
  
  # Create a data frame to store the results from all the models.
  Context[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(EvResp)){
    
    model <- glm(Resp_Event ~ data3[,j], # Create the predictive model
                 data=data3, family = binomial)
    
    Context[[i]][j,1] <- j # First column is the predictor
    Context[[i]][j,2] <- AIC(model) # Second column is AIC
    Context[[i]][j,3:4] <- model$coefficients # thirs and fourth column are beta for intercept and predictor
    Context[[i]][j,5:6] <- coef(summary(model))[,4] # fifth and sixth column are p values for intercept and predictor
    Context[[i]][j,7:10] <- confint(model) # 7, 8, 9, and 10 are CIs
    Context[[i]][j,11] <- PseudoR2(model, which = "McFadden") # 11 is McFadden R2
    Context[[i]][j,12] <- PseudoR2(model, which = "Nagelkerke") # 12 is McFadden R2
    Context[[i]][j,13] <- nobs(model) # 13 is n
    
  }
  
  colnames(Context[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                              "Intercept_pval", "Predictor_pval", "Intercept_LowerCI", 
                              "Predictor_LowerCI", "Intercept_UpperCI", "Predictor_UpperCI",
                              "McFaddenR2", "NagelkerkeR2", "sample_size")
}
Context <- dplyr::bind_rows(Context)

Context <- Context %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, Predictor_LowerCI,
                Predictor_UpperCI, McFaddenR2, NagelkerkeR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval,
                "LowCI" = Predictor_LowerCI,
                "UppCI" = Predictor_UpperCI)

#Model a few of these independently
mod1 <- glm(Resp_Event ~ bear_activity,
              data=data3, family = binomial)
summary(mod1)
confint(mod1, method = "Wald")
PseudoR2(mod1, which = "McFadden")
PseudoR2(mod1, which = "Nagelkerke")
remove(mod1)

mod1 <- glm(Resp_Event ~ location_new,
            data=data3, family = binomial)
summary(mod1)
confint(mod1, method = "Wald")
PseudoR2(mod1, which = "McFadden")
PseudoR2(mod1, which = "Nagelkerke")
remove(mod1)

mod3 <- glm(Resp_Event ~ JulDate + I(JulDate^2),
            data=data3, family = binomial)
summary(mod3)
confint(mod3, method = "Wald")
PseudoR2(mod3, which = "McFadden")
PseudoR2(mod3, which = "Nagelkerke")
remove(mod3)


#Proceed with Dmeography
Demog <- list()
for(i in c(1:2)) {
    #if(i==1){EvResp <- ("AgeClass")} #singular fit!!
    if(i==1){EvResp <- ("Sex")}
    if(i==2){EvResp <- ("cubpresent")}

  
  # Create a data frame to store the results from all the models.
  Demog[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(EvResp)){
    
    model <- glm(Resp_Event ~ data3[,j], # Create the predictive model
                 data=data3, family = binomial)
    
    Demog[[i]][j,1] <- j # First column is the predictor
    Demog[[i]][j,2] <- AIC(model) # Second column is AIC
    Demog[[i]][j,3:4] <- model$coefficients # thirs and fourth column are beta for intercept and predictor
    Demog[[i]][j,5:6] <- coef(summary(model))[,4] # fifth and sixth column are p values for intercept and predictor
    Demog[[i]][j,7:10] <- confint(model) # 7, 8, 9, and 10 are CIs
    Demog[[i]][j,11] <- PseudoR2(model, which = "McFadden") # 11 is McFadden R2
    Demog[[i]][j,12] <- PseudoR2(model, which = "Nagelkerke") # 12 is McFadden R2
    Demog[[i]][j,13] <- nobs(model) # 13 is n
    
  }
  
  colnames(Demog[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                              "Intercept_pval", "Predictor_pval", "Intercept_LowerCI", 
                              "Predictor_LowerCI", "Intercept_UpperCI", "Predictor_UpperCI",
                              "McFaddenR2", "NagelkerkeR2", "sample_size")
}
Demog <- dplyr::bind_rows(Demog)

Demog <- Demog %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, Predictor_LowerCI,
                Predictor_UpperCI, McFaddenR2, NagelkerkeR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval,
                "LowCI" = Predictor_LowerCI,
                "UppCI" = Predictor_UpperCI)



#Finally AC attributes
AC <- list()
for(i in c(1:6)) {
  if(i==1){EvResp <- ("Total_Tools")}
  if(i==2){EvResp <- ("Noise")}
  if(i==3){EvResp <- ("Approach")}
  if(i==4){EvResp <- ("NCProj")}
  if(i==5){EvResp <- ("ConProj")}
  if(i==6){EvResp <- ("Pursuit")}
  
  
  # Create a data frame to store the results from all the models.
  AC[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(EvResp)){
    
    model <- glm(Resp_Event ~ data3[,j], # Create the predictive model
                 data=data3, family = binomial)
    
    AC[[i]][j,1] <- j # First column is the predictor
    AC[[i]][j,2] <- AIC(model) # Second column is AIC
    AC[[i]][j,3:4] <- model$coefficients # thirs and fourth column are beta for intercept and predictor
    AC[[i]][j,5:6] <- coef(summary(model))[,4] # fifth and sixth column are p values for intercept and predictor
    AC[[i]][j,7:10] <- confint(model) # 7, 8, 9, and 10 are CIs
    AC[[i]][j,11] <- PseudoR2(model, which = "McFadden") # 11 is McFadden R2
    AC[[i]][j,12] <- PseudoR2(model, which = "Nagelkerke") # 12 is McFadden R2
    AC[[i]][j,13] <- nobs(model) # 13 is n
    
  }
  
  colnames(AC[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "Intercept_LowerCI", 
                            "Predictor_LowerCI", "Intercept_UpperCI", "Predictor_UpperCI",
                            "McFaddenR2", "NagelkerkeR2", "sample_size")
}
AC <- dplyr::bind_rows(AC)

AC <- AC %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, Predictor_LowerCI,
                Predictor_UpperCI, McFaddenR2, NagelkerkeR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval,
                "LowCI" = Predictor_LowerCI,
                "UppCI" = Predictor_UpperCI)

#Bind these three tables
GLM_Analysis2a_Univariates <- rbind(Context, Demog, AC)

#Write to CSV
#write.csv(GLM_Analysis2a_Univariates, file = "GLM_Analysis2a_Univariates.csv")
remove(GLM_Analysis2a_Univariates)
remove(AC)
remove(Context)
remove(Demog)
remove(i)
remove(j)
remove(EvResp)
remove(model)


#Now it is time to do the all subsets moelling approach for each of context and AC event

#For context, retain location, activity, and dist. observer
data3_context <- data3 %>%
  dplyr::select(Resp_Event, DistObs, bear_activity,
                location_new)

#For AC event, retain total tools, noise, pursuit, projectiles of both types
data3_ACAtt <- data3 %>%
  dplyr::select(Resp_Event, Total_Tools, Pursuit, Noise, NCProj, ConProj)

#Check for NA values
unique(data3_context$DistObs) #NAs

#Replace NAs with mean for dist obs
data3_context <- data3_context %>%
  group_by(Resp_Event) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp_Event == 1, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

data3_context <- data3_context %>%
  group_by(Resp_Event) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp_Event == 0, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

#Repeat for unscaled data
data3_unscaled <- data3_unscaled %>%
  group_by(Resp_Event) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp_Event == 1, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

data3_unscaled <- data3_unscaled %>%
  group_by(Resp_Event) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Resp_Event == 0, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

#Proceed with all subsets modelling for context
#Check for correlation
cor(data3_context[sapply(data3_context, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#No concerns

# fit model with all parameters
Context<-glm(Resp_Event ~ DistObs + bear_activity + 
                 location_new, 
               data = data3_context, 
               family = binomial, 
               na.action = "na.fail")

#Run all subsets
Contextresults<-dredge(Context, trace = 2)
Contextresults #1 top model

GLM_context1 <- get.models(Contextresults, 1)[[1]]

GLM_context1 <- glm(formula = Resp_Event ~ bear_activity + DistObs + location_new + 
                       1, family = binomial, data = data3_context, na.action = "na.fail")

GLM_context1_unscaled <- glm(formula = Resp_Event ~ bear_activity + DistObs + location_new + 
                      1, family = binomial, data = data3_unscaled, na.action = "na.fail")

summary(GLM_context1)
confint(GLM_context1)
exp(GLM_context1$coefficients)
exp(confint(GLM_context1))

exp(GLM_context1_unscaled$coefficients)
exp(confint(GLM_context1_unscaled))

#Get model performance metrics
check_collinearity(GLM_context1) #1.12

#ROC AUC
roc.1 <- roc(data3_context$Resp_Event~fitted(GLM_context1))
auc(roc.1) #0.606

remove(roc.1)

#R2
PseudoR2(GLM_context1, which = "McFadden") #0.02521459 
PseudoR2(GLM_context1, which = "Nagelkerke") #0.04009099 

ContextNull <- glm(Resp_Event ~ 1,
                     data = data3_context,
                     family = "binomial")

anova(ContextNull, GLM_context1, test = "Chisq") #P < 0.001

remove(ContextNull)
remove(Context)
remove(Contextresults)

#Proceed with all subsets modelling for AC Event attributes
#Check for correlation
cor(data3_ACAtt[sapply(data3_ACAtt, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")

# fit model with all parameters
ACAtt<-glm(Resp_Event ~ Total_Tools + Noise + Pursuit + NCProj + ConProj, 
             data = data3_ACAtt, 
             family = binomial, 
             na.action = "na.fail")

#Run all subsets
ACAttresults<-dredge(ACAtt, trace = 2)
ACAttresults #4 models

GLMACAtt_1 <- get.models(ACAttresults, 1)[[1]]
GLMACAtt_2 <- get.models(ACAttresults, 2)[[1]]
GLMACAtt_3 <- get.models(ACAttresults, 3)[[1]]
GLMACAtt_4 <- get.models(ACAttresults, 4)[[1]]

GLMACAtt_1 <- glm(formula = Resp_Event ~ ConProj + NCProj + Noise + Pursuit + 
                    Total_Tools + 1, family = binomial, data = data3_ACAtt, na.action = "na.fail")

GLMACAtt_2 <- glm(formula = Resp_Event ~ ConProj + NCProj + Pursuit + Total_Tools + 
                    1, family = binomial, data = data3_ACAtt, na.action = "na.fail")

GLMACAtt_3 <- glm(formula = Resp_Event ~ ConProj + NCProj + Noise + Total_Tools + 
                    1, family = binomial, data = data3_ACAtt, na.action = "na.fail")

GLMACAtt_4 <- glm(formula = Resp_Event ~ ConProj + NCProj + Total_Tools + 1, 
                  family = binomial, data = data3_ACAtt, na.action = "na.fail")


#Model average
GLM_ACAttAvg <- model.avg(GLMACAtt_1, GLMACAtt_2, GLMACAtt_3, GLMACAtt_4)
summary(GLM_ACAttAvg)
confint(GLM_ACAttAvg)

exp(GLM_ACAttAvg$coefficients)
exp(confint(GLM_ACAttAvg))

#Create unscaled versions
GLMACAtt_1_unscaled <- glm(formula = Resp_Event ~ ConProj + NCProj + Noise + Pursuit + 
                    Total_Tools + 1, family = binomial, data = data3_unscaled, na.action = "na.fail")

GLMACAtt_2_unscaled <- glm(formula = Resp_Event ~ ConProj + NCProj + Pursuit + Total_Tools + 
                    1, family = binomial, data = data3_unscaled, na.action = "na.fail")

GLMACAtt_3_unscaled <- glm(formula = Resp_Event ~ ConProj + NCProj + Noise + Total_Tools + 
                    1, family = binomial, data = data3_unscaled, na.action = "na.fail")

GLMACAtt_4_unscaled <- glm(formula = Resp_Event ~ ConProj + NCProj + Total_Tools + 1, 
                  family = binomial, data = data3_unscaled, na.action = "na.fail")

#Model average
GLM_ACAttAvg_unscaled <- model.avg(GLMACAtt_1_unscaled,
                                   GLMACAtt_2_unscaled,
                                   GLMACAtt_3_unscaled,
                                   GLMACAtt_4_unscaled)
summary(GLM_ACAttAvg_unscaled)
confint(GLM_ACAttAvg_unscaled)

exp(GLM_ACAttAvg_unscaled$coefficients)
exp(confint(GLM_ACAttAvg_unscaled))

remove(ACAtt)
remove(ACAttresults)


#Get model performance metrics
check_collinearity(GLMACAtt_1) #2.28
check_collinearity(GLMACAtt_2) #1.55
check_collinearity(GLMACAtt_3) #2.18
check_collinearity(GLMACAtt_4) #1.49


#ROC AUC
roc.1 <- roc(data3_ACAtt$Resp_Event~fitted(GLMACAtt_1))
auc(roc.1) #0.6075

roc.2 <- roc(data3_ACAtt$Resp_Event~fitted(GLMACAtt_2))
auc(roc.2) #0.6047

roc.3 <- roc(data3_ACAtt$Resp_Event~fitted(GLMACAtt_3))
auc(roc.3) #0.6032

roc.4 <- roc(data3_ACAtt$Resp_Event~fitted(GLMACAtt_4))
auc(roc.4) #0.60

remove(roc.1)
remove(roc.2)
remove(roc.3)
remove(roc.4)


#R2
PseudoR2(GLMACAtt_1, which = "McFadden") #0.02403889 
PseudoR2(GLMACAtt_1, which = "Nagelkerke") #0.03824499 

PseudoR2(GLMACAtt_2, which = "McFadden") #0.02300189  
PseudoR2(GLMACAtt_2, which = "Nagelkerke") #0.03661489  

PseudoR2(GLMACAtt_3, which = "McFadden") #0.02268091  
PseudoR2(GLMACAtt_3, which = "Nagelkerke") #0.03610997  

PseudoR2(GLMACAtt_4, which = "McFadden") #0.02143135  
PseudoR2(GLMACAtt_4, which = "Nagelkerke") #0.03414273  


ACAttNull <- glm(Resp_Event ~  1,
                   data = data3_ACAtt,
                   family = "binomial")

anova(ACAttNull, GLMACAtt_1, test = "Chisq") #P < 0.001
anova(ACAttNull, GLMACAtt_2, test = "Chisq") #P < 0.001
anova(ACAttNull, GLMACAtt_3, test = "Chisq") #P < 0.001
anova(ACAttNull, GLMACAtt_4, test = "Chisq") #P < 0.001


remove(ACAttNull)


#Now create relevant plots. 
A <- plot_summs(GLMM_context1,
           GLMM_contextP1, GLMM_contextP2, GLMM_contextP3, GLMM_contextP4,
           GLM_context1)

B <- plot_summs(GLMM_demog1, GLMM_demog2,
           GLMM_demogP1, GLMM_demogP2)

C <- plot_summs(GLMMACExp_1, GLMMACExp_2,
           GLMMACExpP_1, GLMMACExpP_2, GLMMACExpP_3)
           
D <- plot_summs(GLMMACAtt_1, GLMMACAtt_2, GLMMACAtt_3, GLMMACAtt_4, GLMMACAtt_5,
           GLMMACAttP_1, GLMMACAttP_2,
           GLMACAtt_1, GLMACAtt_2, GLMACAtt_3, GLMACAtt_4,
           colors = c("blue", "blue", "blue",
                      "blue", "blue", "blue",
                      "blue", "blue", "blue",
                      "blue", "blue"))  


COEFPLOT <- plot_summs(GLMM_context1,
                       GLMM_demog1, GLMM_demog2,
                       GLMMACExp_1, GLMMACExp_2,
                       GLMACAtt_1, GLMACAtt_2, GLMACAtt_3, GLMACAtt_4, GLMMACAtt_5,
                       GLMM_contextP1, GLMM_contextP2, GLMM_contextP3, GLMM_contextP4,
                       GLMM_demogP1, GLMM_demogP2,
                       GLMMACExpP_1, GLMMACExpP_2, GLMMACExpP_3,
                       GLMMACAttP_1, GLMMACAttP_2,
                       GLM_context1,
                       GLMACAtt_1, GLMACAtt_2, GLMACAtt_3, GLMACAtt_4,
                       colors = c("#b40e38",
                                  "#0082A2", "#0082A2",
                                  "#ffc425", "#ffc425",
                                  "#007c3e", "#007c3e", "#007c3e", "#007c3e", "#007c3e",
                                  "#ff004d", "#ff004d", "#ff004d","#ff004d",
                                  "#00aedb", "#00aedb",
                                  "#ffeba1", "#ffeba1","#ffeba1",
                                  "#00b159", "#00b159",
                                  "#e68195",
                                  "lightgreen", "lightgreen", "lightgreen", "lightgreen"),
                       point.size = 8,
                       point.shape = c(16,16,16,16, 16, 16, 16, 16, 16, 16,
                                       17,17, 17, 17, 17, 17, 17,17,17,17,17,
                                       15, 15, 15, 15, 15),
                       coefs = c("Dist. Observer" = "DistObs",
                                 "Dist. Cover" = "DistCov",
                                 "Travelling" = "bear_activityTravelling",
                                 "Feeding" = "bear_activityFeeding",
                                 "Resting" = "bear_activityResting",
                                 "Location- Roadside" = "location_newRoadside",
                                 "Location- All Day" = "location_newAllDay",
                                 "Location- Day Use" = "location_newDiurnal",
                                 "Julian Date (linear)" = "JulDate",
                                 "Julian Date (quadratic)" = "I(JulDate^2)",
                                 "Cub(s) present (year)" = "cubpresent_yearY",
                                 "Cub(s) present (event)" = "cubpresentY",
                                 "Immature" = "AgeClassImmature",
                                 "Age (linear)" = "Age",
                                 "Age (quadratic)" = "I(Age^2)",
                                 "Prev. AC Complexity" = "PrevAcIntensity",
                                 "No. AC in last 7 days" = "count7N",
                                 "No. AC in last 14 days" = "count14N",
                                 "No. AC in last 120 days" = "count120N",
                                 "Total Tools" = "Total_Tools",
                                 "Noise" = "Noise1",
                                 "Approach" = "Approach1",
                                 "Non-Contact Projectile(s)" = "NCProj1",
                                 "Contact Projectile(s)" = "ConProj1",
                                 "Pursuit" = "Pursuit1"
                                 )) +
  theme(legend.position = "none",
        axis.title.x=element_blank(),
        axis.text.y = element_text(colour = "black", face = "plain", size = 12),
        axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        panel.border = element_rect(colour = "black", fill=NA, size=1)) + 
  ggtitle("A. Predictors of Departure at Run") +
  geom_hline(yintercept = c(6.5, 10.5, 15.5), linetype = "dashed", color = "black", size = 1.5)



#Make marginal plots of specific effects:
#DATE: resistant and responsive
#AGE : resistant and responsive
#Pregv AC complexity + last 14 days (resistant)
#last 120 days (resposive)
#Total tools for all three groups
Bpreds <- ggpredict(GLMM_context1_unscaled, terms = "JulDate [all]")
B <- ggplot(Bpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Run") +
  ggtitle("B. Effect of Julian Date on Probability of\n Running Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
B

Cpreds <- ggpredict(GLMM_contextP4_unscaled, terms = "JulDate [all]")
C <- ggplot(Cpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ff004d", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ff004d", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Run") +
  ggtitle("C. Effect of Julian Date on Probability of\n Running Departure (Tolerant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
C

Dpreds <- ggpredict(GLMM_demog2_unscaled, terms = "Age [all]")
D <- ggplot(Dpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#0082A2", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#0082A2", alpha = 0.2) +
  theme_classic() +
  labs(x = "Age (years)", y = "Predicted Probability of Run") +
  ggtitle("D. Effect of Age on Probability of\n Running Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
D

Epreds <- ggpredict(GLMM_demogP1_unscaled, terms = "Age [all]")
E <- ggplot(Epreds, aes(x = x, y = predicted)) +
  geom_line(color = "#00aedb", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#00aedb", alpha = 0.2) +
  theme_classic() +
  labs(x = "Age (years)", y = "Predicted Probability of Run") +
  ggtitle("E. Effect of Age on Probability of\n Running Departure (Tolerant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
E

Fpreds <- ggpredict(GLMMACExp_1_unscaled, terms = "count14N [all]")
F <- ggplot(Fpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. AC events in last 14 Days", y = "Predicted Probability of Run") +
  ggtitle("F. Effect of AC Exposure on Probability of\n Running Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
F

Gpreds <- ggpredict(GLMMACExp_1_unscaled, terms = "PrevAcIntensity [all]")
G <- ggplot(Gpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "Complexity of Previous AC Event", y = "Predicted Probability of Run") +
  ggtitle("G. Effect of Complexity on Probability of\n Running Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
G

Hpreds <- ggpredict(GLMMACExpP_1_unscaled, terms = "count120N [all]")
H <- ggplot(Hpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffeba1", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffeba1", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. AC events in last 120 Days", y = "Predicted Probability of Run") +
  ggtitle("H. Effect of AC Exposure on Probability of\n Running Departure (Tolerant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
H

Ipreds <- ggpredict(GLMMACAtt_1_unscaled, terms = "Total_Tools [all]")
I <- ggplot(Ipreds, aes(x = x, y = predicted)) +
  geom_line(color = "#007c3e", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#007c3e", alpha = 0.2) +
  theme_classic() +
  labs(x = "Total Tools", y = "Predicted Probability of Run") +
  ggtitle("I. Effect of Total Tools on Probability of\n Running Departure (Responsive Bears)") +
  ylim(0.6, 0.9)  + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
I

Jpreds <- ggpredict(GLMMACAttP_1unscaled, terms = "Total_Tools [all]")
J <- ggplot(Jpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#00b159", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#00b159", alpha = 0.2) +
  theme_classic() +
  labs(x = "Total Tools", y = "Predicted Probability of Run") +
  ggtitle("J. Effect of Total Tools on Probability of\n Running Departure (Tolerant Bears)")  +
  ylim(0.6, 0.9) + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
J

Kpreds <- ggpredict(GLMACAtt_1_unscaled, terms = "Total_Tools [all]")
K <- ggplot(Kpreds, aes(x = x, y = predicted)) +
  geom_line(color = "lightgreen", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "lightgreen", alpha = 0.2) +
  theme_classic() +
  labs(x = "Total Tools", y = "Predicted Probability of Run") +
  ggtitle("K. Effect of Total Tools on Probability of\n Running Departure (Unidentified Bears)")  +
  ylim(0.6, 0.9) + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
K

#Get a legend
LegPlot <- plot_summs(GLMMACAtt_1, GLMMACAtt_1, GLMMACAtt_1, 
                      GLMMACAtt_1,GLMMACAtt_1,
                      GLMMACAtt_1, GLMMACAtt_1,
                      GLMMACAtt_1, GLMMACAtt_1, GLMMACAtt_1,
                      colors = c("#b40e38", "#ff004d", "#e68195",
                                 "#0082A2","#00aedb", 
                                 "#ffc425", "#ffeba1",
                                 "#007c3e","#00b159","lightgreen"),
                      point.size = 8,
                      point.shape = c(16,17,15,
                                      16,17,
                                      16,17,
                                      16,17,15),
                      model.names = c("Context (AC-Responsive Bears)",
                                      "Context (AC-Tolerant Bears)",
                                      "Context (Unidentified Bears)",
                                      "Demography (AC-Responsive Bears)",
                                      "Demography (AC-Tolerant Bears)",
                                      "AC Exposure (AC-Responsive Bears)",
                                      "AC Exposure (AC-Tolerant Bears)",
                                      "AC Attributes (AC-Responsive Bears)",
                                      "AC Attributes (AC-Tolerant Bears)",
                                      "AC Attributes (Unidentified Bears)")) +
    theme(axis.title.x=element_blank(),
        axis.text.y = element_text(colour = "black", face = "plain", size = 12),
        legend.text = element_text(colour = "black", face = "plain", size = 12),
        legend.background = element_rect(color = "black", fill = "transparent"),
        legend.title = element_blank(),
        axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        panel.border = element_rect(colour = "black", fill=NA, size=1)) + 
  ggtitle("A. Predictors of Arrival Response") +
  geom_hline(yintercept = c(1.5, 4.5), linetype = "dashed", color = "black", size = 1.5) + 
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 3, byrow = TRUE),
         shape = guide_legend(nrow = 3, byrow = TRUE))
legend <- get_legend(LegPlot)


#Make a combined plot:
BC <- ggarrange(B, C, ncol = 2)
DE <- ggarrange(D, E, ncol = 2)
FG <- ggarrange(F, G, ncol = 2)
HI <- ggarrange(H, I, ncol = 2)
JK <- ggarrange(J, K, ncol = 2)
Marg_plots <- ggarrange(BC, DE, FG, HI, JK, ncol = 1)
RunRespPlot <- ggarrange (COEFPLOT, Marg_plots, ncol = 2, widths = c(3,4))
RunRespPlot2 <- ggarrange (RunRespPlot, legend, nrow = 2, heights = c(8,1))
#ggsave("Fig2.pdf", RunRespPlot2, width = 14, height = 14, dpi = 700,  bg = "white") 

#Try another colour scheme
COEFPLOT <- plot_summs(GLMM_context1,
                       GLMM_demog1, GLMM_demog2,
                       GLMMACExp_1, GLMMACExp_2,
                       GLMACAtt_1, GLMACAtt_2, GLMACAtt_3, GLMACAtt_4, GLMMACAtt_5,
                       GLMM_contextP1, GLMM_contextP2, GLMM_contextP3, GLMM_contextP4,
                       GLMM_demogP1, GLMM_demogP2,
                       GLMMACExpP_1, GLMMACExpP_2, GLMMACExpP_3,
                       GLMMACAttP_1, GLMMACAttP_2,
                       GLM_context1,
                       GLMACAtt_1, GLMACAtt_2, GLMACAtt_3, GLMACAtt_4,
                       colors = c("#b40e38",
                                  "#b40e38","#b40e38",
                                  "#b40e38", "#b40e38",
                                  "#b40e38","#b40e38","#b40e38","#b40e38","#b40e38",
                                  "#ffc425","#ffc425","#ffc425","#ffc425",
                                  "#ffc425","#ffc425",
                                  "#ffc425","#ffc425","#ffc425",
                                  "#ffc425","#ffc425",
                                  "#00aedb",
                                  "#00aedb","#00aedb","#00aedb","#00aedb"),
                        point.size = 8,
                       point.shape = c(16,16,16,16, 16, 16, 16, 16, 16, 16,
                                       17,17, 17, 17, 17, 17, 17,17,17,17,17,
                                       15, 15, 15, 15, 15),
                       coefs = c("Dist. Observer" = "DistObs",
                                 "Dist. Cover" = "DistCov",
                                 "Travelling" = "bear_activityTravelling",
                                 "Feeding" = "bear_activityFeeding",
                                 "Resting" = "bear_activityResting",
                                 "Location- Roadside" = "location_newRoadside",
                                 "Location- All Day" = "location_newAllDay",
                                 "Location- Day Use" = "location_newDiurnal",
                                 "Julian Date (linear)" = "JulDate",
                                 "Julian Date (quadratic)" = "I(JulDate^2)",
                                 "Cub(s) present (year)" = "cubpresent_yearY",
                                 "Cub(s) present (event)" = "cubpresentY",
                                 "Immature" = "AgeClassImmature",
                                 "Age (linear)" = "Age",
                                 "Age (quadratic)" = "I(Age^2)",
                                 "Prev. AC Complexity" = "PrevAcIntensity",
                                 "No. AC in last 7 days" = "count7N",
                                 "No. AC in last 14 days" = "count14N",
                                 "No. AC in last 120 days" = "count120N",
                                 "Total Tools" = "Total_Tools",
                                 "Noise" = "Noise1",
                                 "Approach" = "Approach1",
                                 "Non-Contact Projectile(s)" = "NCProj1",
                                 "Contact Projectile(s)" = "ConProj1",
                                 "Pursuit" = "Pursuit1"
                       )) +
  theme(legend.position = "none",
        axis.title.x=element_blank(),
        axis.text.y = element_text(colour = "black", face = "plain", size = 12),
        axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        panel.border = element_rect(colour = "black", fill=NA, size=1)) + 
  ggtitle("A. Predictors of Departure at Run") +
  geom_hline(yintercept = c(6.5, 10.5, 15.5), linetype = "dashed", color = "black", size = 1.5)



#Make marginal plots of specific effects:
#DATE: resistant and responsive
#AGE : resistant and responsive
#Pregv AC complexity + last 14 days (resistant)
#last 120 days (resposive)
#Total tools for all three groups
Bpreds <- ggpredict(GLMM_context1_unscaled, terms = "JulDate [all]")
B <- ggplot(Bpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Run") +
  ggtitle("B. Effect of Julian Date on Probability of\n Running Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
B

Cpreds <- ggpredict(GLMM_contextP4_unscaled, terms = "JulDate [all]")
C <- ggplot(Cpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Run") +
  ggtitle("C. Effect of Julian Date on Probability of\n Running Departure (Resistant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
C

Dpreds <- ggpredict(GLMM_demog2_unscaled, terms = "Age [all]")
D <- ggplot(Dpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "Age (years)", y = "Predicted Probability of Run") +
  ggtitle("D. Effect of Age on Probability of\n Running Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
D

Epreds <- ggpredict(GLMM_demogP1_unscaled, terms = "Age [all]")
E <- ggplot(Epreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "Age (years)", y = "Predicted Probability of Run") +
  ggtitle("E. Effect of Age on Probability of\n Running Departure (Resistant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
E

Fpreds <- ggpredict(GLMMACExp_1_unscaled, terms = "count14N [all]")
F <- ggplot(Fpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. AC events in last 14 Days", y = "Predicted Probability of Run") +
  ggtitle("F. Effect of AC Exposure on Probability of\n Running Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
F

Gpreds <- ggpredict(GLMMACExp_1_unscaled, terms = "PrevAcIntensity [all]")
G <- ggplot(Gpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "Complexity of Previous AC Event", y = "Predicted Probability of Run") +
  ggtitle("G. Effect of Complexity on Probability of\n Running Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
G

Hpreds <- ggpredict(GLMMACExpP_1_unscaled, terms = "count120N [all]")
H <- ggplot(Hpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. AC events in last 120 Days", y = "Predicted Probability of Run") +
  ggtitle("H. Effect of AC Exposure on Probability of\n Running Departure (Resistant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
H

Ipreds <- ggpredict(GLMMACAtt_1_unscaled, terms = "Total_Tools [all]")
I <- ggplot(Ipreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "Total Tools", y = "Predicted Probability of Run") +
  ggtitle("I. Effect of Total Tools on Probability of\n Running Departure (Responsive Bears)") +
  ylim(0.6, 0.9)  + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
I

Jpreds <- ggpredict(GLMMACAttP_1unscaled, terms = "Total_Tools [all]")
J <- ggplot(Jpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "Total Tools", y = "Predicted Probability of Run") +
  ggtitle("J. Effect of Total Tools on Probability of\n Running Departure (Resistant Bears)")  +
  ylim(0.6, 0.9) + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
J

Kpreds <- ggpredict(GLMACAtt_1_unscaled, terms = "Total_Tools [all]")
K <- ggplot(Kpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#00aedb", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#00aedb", alpha = 0.2) +
  theme_classic() +
  labs(x = "Total Tools", y = "Predicted Probability of Run") +
  ggtitle("K. Effect of Total Tools on Probability of\n Running Departure (Unidentified Bears)")  +
  ylim(0.6, 0.9) + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
K

#Get a legend
LegPlot <- plot_summs(GLMMACAtt_1, GLMMACAtt_1, GLMMACAtt_1, 
                      colors = c("#b40e38", "#ffc425","#00aedb"),
                      point.size = 8,
                      point.shape = c(16,17,15),
                      model.names = c("AC-Responsive Bears",
                                      "AC-Resistant Bears",
                                      "Unidentified Bears")) +
  theme(axis.title.x=element_blank(),
        axis.text.y = element_text(colour = "black", face = "plain", size = 12),
        legend.text = element_text(colour = "black", face = "plain", size = 12),
        legend.background = element_rect(color = "black", fill = "transparent"),
        legend.title = element_blank(),
        axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        panel.border = element_rect(colour = "black", fill=NA, size=1)) + 
  ggtitle("A. Predictors of Arrival Response") +
  geom_hline(yintercept = c(1.5, 4.5), linetype = "dashed", color = "black", size = 1.5) + 
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 1, byrow = TRUE),
         shape = guide_legend(nrow = 1, byrow = TRUE))
legend <- get_legend(LegPlot)


#Make a combined plot:
BC <- ggarrange(B, C, ncol = 2)
DE <- ggarrange(D, E, ncol = 2)
FG <- ggarrange(F, G, ncol = 2)
HI <- ggarrange(H, I, ncol = 2)
JK <- ggarrange(J, K, ncol = 2)
Marg_plots <- ggarrange(BC, DE, FG, HI, JK, ncol = 1)
RunRespPlot <- ggarrange (COEFPLOT, Marg_plots, ncol = 2, widths = c(3,4))
RunRespPlot2 <- ggarrange (RunRespPlot, legend, nrow = 2, heights = c(8,1))
#ggsave("Fig2_August_colour_option2.png", RunRespPlot2, width = 14, height = 14, dpi = 700,  bg = "white") 



rm(list = setdiff(ls(), "Data"))


#High-intensity Stimulus analysis-----------------------------
#Predictors of bears needing high stimulus (pursuit or contact projectile) to leave
#I think whether or not each tool occured (rather than count tool) is more important
Data$Noise <- "0"
Data$Approach <- "0"
Data$NCProj <- "0"
Data$ConProj <- "0"
Data$Pursuit <- "0"

Data$Noise <- ifelse(Data$Sum_Noise > 0, "1", "0")
Data$Approach <- ifelse(Data$Sum_Approach > 0, "1", "0")
Data$NCProj <- ifelse(Data$Sum_NC_Projectile > 0, "1", "0")
Data$ConProj <- ifelse(Data$Sum_Con_Projectile > 0, "1", "0")
Data$Pursuit <- ifelse(Data$Sum_Pursuit > 0, "1", "0")

Data$Noise <- factor(Data$Noise, levels = c(0,1))
Data$Approach <- factor(Data$Approach, levels = c(0,1))
Data$NCProj <- factor(Data$NCProj, levels = c(0,1))
Data$ConProj <- factor(Data$ConProj, levels = c(0,1))
Data$Pursuit <- factor(Data$Pursuit, levels = c(0,1))

data <- Data %>%
  dplyr::select(bear_id, AgeClass, Sex, DistCov, DistObs, vehicle_mark,
                bear_activity, cubpresent, cubpresent_year, location_new,
                Unaware, Aware, Run, Walk, UnkRetreat, Approach, StandGround,
                Charge, JulDate, Age, Days_since_last_AC, day_sequence,
                count7N, count14N, count30N, count60N, count120N, Total_Tools,
                Noise, Approach, NCProj, ConProj,
                Pursuit, PrevAcIntensity, EventResp_Binary, Problem)
#remove events in which bear didnt leave
data <- data %>%
  dplyr::filter(EventResp_Binary == 1) %>%
  dplyr::select(-(EventResp_Binary))


#Develop event response column; desirable = 1 = leave without extra stim
data$Event_Stim <- "TBD"
data$Event_Stim <- ifelse(data$ConProj == 1, 0, data$Event_Stim)
data$Event_Stim <- ifelse(data$Pursuit == 1, 0, data$Event_Stim)
data$Event_Stim <- ifelse(data$Event_Stim != 0, 1, data$Event_Stim)
unique(data$Event_Stim)
data$Event_Stim <- factor(data$Event_Stim, levels = c(0,1))

#Get final counts for each
data %>% group_by(Event_Stim) %>% summarise(n=n())

#refine dataset
data1 <- data %>%
  dplyr::select(bear_id, AgeClass, Sex, DistCov, DistObs, vehicle_mark, bear_activity,
                cubpresent, cubpresent_year, location_new, JulDate, Age, Days_since_last_AC,
                day_sequence, count7N, count14N, count30N, count60N, count120N, Total_Tools,
                PrevAcIntensity, Event_Stim, Problem)


data1$AgeClass <- ifelse(data1$AgeClass == "Unknown", NA, data1$AgeClass)
data1$AgeClass <- factor(data1$AgeClass, levels = c("Adult", "Immature"))

data1$Sex <- ifelse(data1$Sex == "Unknown", NA, data1$Sex)
data1$Sex <- factor(data1$Sex, levels = c("Male", "Female"))

#Split into groups of bears
data2 <- data1 %>% dplyr::filter(bear_id != "Unknown") %>% dplyr::filter(Problem != "Problem")
data3 <- data1 %>% dplyr::filter(bear_id == "Unknown")
data4 <- data1 %>% dplyr::filter(bear_id != "Unknown") %>% dplyr::filter(Problem == "Problem")


#Scale and center numeric variables
data2_unscaled <- data2
data3_unscaled <- data3
data4_unscaled <- data4

data2[, sapply(data2, is.numeric)] <- scale(data2[, sapply(data2, is.numeric)])
data3[, sapply(data3, is.numeric)] <- scale(data3[, sapply(data3, is.numeric)])
data4[, sapply(data4, is.numeric)] <- scale(data4[, sapply(data4, is.numeric)])

data2 <- as.data.frame(data2)
data3 <- as.data.frame(data3)
data4 <- as.data.frame(data4)

#remove what you can
remove(data1)
remove(data)


#Complete univariate modelling for responsive bears
Context <- list()
for(i in c(1:6)) {
  if(i==1){StimResp <- ("DistCov")}
  if(i==2){StimResp <- ("DistObs")}
  if(i==3){StimResp <- ("vehicle_mark")} #singular fit!
  if(i==4){StimResp <- ("bear_activity")}
  if(i==5){StimResp <- ("location_new")}
  if(i==6){StimResp <- ("JulDate")}
  
  
  # Create a data frame to store the results from all the models.
  Context[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(StimResp)){
    
    model <- glmer(Event_Stim ~ data2[,j] + (1|bear_id), # Create the predictive model
                   data=data2, family = binomial)
    
    Context[[i]][j,1] <- j # First column is the predictor
    Context[[i]][j,2] <- AIC(model) # Second column is AIC
    Context[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    Context[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    Context[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    Context[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    Context[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    Context[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    Context[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(Context[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                              "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                              "Marg_R2", "CondR2", "sample_size")
}
Context <- dplyr::bind_rows(Context)

Context <- Context %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)

#Model a few of these independently
mod1 <- glmer(Event_Stim ~(1|bear_id) + bear_activity,
              data=data2, family = binomial)
summary(mod1)
confint(mod1, method = "Wald")
r2_nakagawa(mod1)
remove(mod1)

mod2 <- glmer(Event_Stim ~(1|bear_id) + location_new,
              data=data2, family = binomial)
summary(mod2)
confint(mod2, method = "Wald")
r2_nakagawa(mod2)
remove(mod2)

mod3 <- glmer(Event_Stim ~(1|bear_id) + JulDate + I(JulDate^2),
              data=data2, family = binomial)
summary(mod3)
confint(mod3, method = "Wald")
r2_nakagawa(mod3)
remove(mod3)


#Proceed with Dmeography
Demog <- list()
for(i in c(1:5)) {
  if(i==1){StimResp <- ("AgeClass")} #singular fit!!
  if(i==2){StimResp <- ("Sex")}
  if(i==3){StimResp <- ("cubpresent")}
  if(i==4){StimResp <- ("cubpresent_year")}
  if(i==5){StimResp <- ("Age")}
  
  
  # Create a data frame to store the results from all the models.
  Demog[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(StimResp)){
    
    model <- glmer(Event_Stim ~ data2[,j] + (1|bear_id), # Create the predictive model
                   data=data2, family = binomial)
    
    Demog[[i]][j,1] <- j # First column is the predictor
    Demog[[i]][j,2] <- AIC(model) # Second column is AIC
    Demog[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    Demog[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    Demog[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    Demog[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    Demog[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    Demog[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    Demog[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(Demog[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                            "Marg_R2", "CondR2", "sample_size")
}
Demog <- dplyr::bind_rows(Demog)

Demog <- Demog %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)


mod7 <- glmer(Event_Stim ~(1|bear_id) + Age + I(Age^2),
              data=data2, family = binomial)
summary(mod7)
confint(mod7, method = "Wald")
r2_nakagawa(mod7)
remove(mod7)

#Next do AC exposure
ACExp <- list()
for(i in c(1:8)) {
  if(i==1){StimResp <- ("Days_since_last_AC")}
  if(i==2){StimResp <- ("day_sequence")}
  if(i==3){StimResp <- ("count7N")}
  if(i==4){StimResp <- ("count14N")}
  if(i==5){StimResp <- ("count30N")}
  if(i==6){StimResp <- ("count60N")}
  if(i==7){StimResp <- ("count120N")}
  if(i==8){StimResp <- ("PrevAcIntensity")}
  
  
  # Create a data frame to store the results from all the models.
  ACExp[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(StimResp)){
    
    model <- glmer(Event_Stim ~ data2[,j] + (1|bear_id), # Create the predictive model
                   data=data2, family = binomial)
    
    ACExp[[i]][j,1] <- j # First column is the predictor
    ACExp[[i]][j,2] <- AIC(model) # Second column is AIC
    ACExp[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    ACExp[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    ACExp[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    ACExp[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    ACExp[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    ACExp[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    ACExp[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(ACExp[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                            "Marg_R2", "CondR2", "sample_size")
}
ACExp <- dplyr::bind_rows(ACExp)

ACExp <- ACExp %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)


#Finally AC attributes
ACAtt <- list()
for(i in c(1:1)) {
  if(i==1){StimResp <- ("Total_Tools")}
  
  
  # Create a data frame to store the results from all the models.
  ACAtt[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(StimResp)){
    
    model <- glmer(Event_Stim ~ data2[,j] + (1|bear_id), # Create the predictive model
                   data=data2, family = binomial)
    
    ACAtt[[i]][j,1] <- j # First column is the predictor
    ACAtt[[i]][j,2] <- AIC(model) # Second column is AIC
    ACAtt[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    ACAtt[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    ACAtt[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    ACAtt[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    ACAtt[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    ACAtt[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    ACAtt[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(ACAtt[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                            "Marg_R2", "CondR2", "sample_size")
}
ACAtt <- dplyr::bind_rows(ACAtt)

ACAtt <- ACAtt %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)

#Bind these four tables
GLMM_Analysis2b_Univariates_responsive <- rbind(Context, Demog, ACExp, ACAtt)

#Write to CSV
#write.csv(GLMM_Analysis2b_Univariates_responsive, file = "GLMM_Analysis2b_Univariates_Responsive.csv")
remove(GLMM_Analysis2b_Univariates_responsive)
remove(ACAtt)
remove(ACExp)
remove(Context)
remove(Demog)
remove(i)
remove(j)
remove(StimResp)
remove(model)



#Repeat for AC resistant bears (i.e., use data4)
#Complete univariate modelling for responsive bears
Context <- list()
for(i in c(1:6)) {
  if(i==1){StimResp <- ("DistCov")}
  if(i==2){StimResp <- ("DistObs")}
  if(i==3){StimResp <- ("vehicle_mark")} #singular fit!
  if(i==4){StimResp <- ("bear_activity")}
  if(i==5){StimResp <- ("location_new")}
  if(i==6){StimResp <- ("JulDate")}
  
  
  # Create a data frame to store the results from all the models.
  Context[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(StimResp)){
    
    model <- glmer(Event_Stim ~ data4[,j] + (1|bear_id), # Create the predictive model
                   data=data4, family = binomial)
    
    Context[[i]][j,1] <- j # First column is the predictor
    Context[[i]][j,2] <- AIC(model) # Second column is AIC
    Context[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    Context[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    Context[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    Context[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    Context[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    Context[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    Context[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(Context[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                              "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                              "Marg_R2", "CondR2", "sample_size")
}
Context <- dplyr::bind_rows(Context)

Context <- Context %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)

#Model a few of these independently
mod1 <- glmer(Event_Stim ~(1|bear_id) + bear_activity,
              data=data4, family = binomial)
summary(mod1)
confint(mod1, method = "Wald")
r2_nakagawa(mod1)
remove(mod1)

mod2 <- glmer(Event_Stim ~(1|bear_id) + location_new,
              data=data4, family = binomial)
summary(mod2)
confint(mod2, method = "Wald")
r2_nakagawa(mod2)
remove(mod2)

mod3 <- glmer(Event_Stim ~(1|bear_id) + JulDate + I(JulDate^2),
              data=data4, family = binomial)
summary(mod3)
confint(mod3, method = "Wald")
r2_nakagawa(mod3)
remove(mod3)


#Proceed with Dmeography
Demog <- list()
for(i in c(1:4)) {
  if(i==1){StimResp <- ("AgeClass")} #singular fit!!
 # if(i==2){StimResp <- ("Sex")}
  if(i==3){StimResp <- ("cubpresent")}
  if(i==4){StimResp <- ("cubpresent_year")}
  if(i==5){StimResp <- ("Age")}
  
  
  # Create a data frame to store the results from all the models.
  Demog[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(StimResp)){
    
    model <- glmer(Event_Stim ~ data4[,j] + (1|bear_id), # Create the predictive model
                   data=data4, family = binomial)
    
    Demog[[i]][j,1] <- j # First column is the predictor
    Demog[[i]][j,2] <- AIC(model) # Second column is AIC
    Demog[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    Demog[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    Demog[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    Demog[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    Demog[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    Demog[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    Demog[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(Demog[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                            "Marg_R2", "CondR2", "sample_size")
}
Demog <- dplyr::bind_rows(Demog)

Demog <- Demog %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)


mod7 <- glmer(Event_Stim ~(1|bear_id) + Age + I(Age^2),
              data=data4, family = binomial)
summary(mod7)
confint(mod7, method = "Wald")
r2_nakagawa(mod7)
remove(mod7)

#Next do AC exposure
ACExp <- list()
for(i in c(1:8)) {
  if(i==1){StimResp <- ("Days_since_last_AC")}
  if(i==2){StimResp <- ("day_sequence")}
  if(i==3){StimResp <- ("count7N")}
  if(i==4){StimResp <- ("count14N")}
  if(i==5){StimResp <- ("count30N")}
  if(i==6){StimResp <- ("count60N")}
  if(i==7){StimResp <- ("count120N")}
  if(i==8){StimResp <- ("PrevAcIntensity")}
  
  
  # Create a data frame to store the results from all the models.
  ACExp[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(StimResp)){
    
    model <- glmer(Event_Stim ~ data4[,j] + (1|bear_id), # Create the predictive model
                   data=data4, family = binomial)
    
    ACExp[[i]][j,1] <- j # First column is the predictor
    ACExp[[i]][j,2] <- AIC(model) # Second column is AIC
    ACExp[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    ACExp[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    ACExp[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    ACExp[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    ACExp[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    ACExp[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    ACExp[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(ACExp[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                            "Marg_R2", "CondR2", "sample_size")
}
ACExp <- dplyr::bind_rows(ACExp)

ACExp <- ACExp %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)


#Finally AC attributes
ACAtt <- list()
for(i in c(1:1)) {
  if(i==1){StimResp <- ("Total_Tools")}
  
  
  # Create a data frame to store the results from all the models.
  ACAtt[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(StimResp)){
    
    model <- glmer(Event_Stim ~ data4[,j] + (1|bear_id), # Create the predictive model
                   data=data4, family = binomial)
    
    ACAtt[[i]][j,1] <- j # First column is the predictor
    ACAtt[[i]][j,2] <- AIC(model) # Second column is AIC
    ACAtt[[i]][j,3:4] <- (summary(model))$coef[1:2] # thirs and fourth column are beta for intercept and predictor
    ACAtt[[i]][j,5:6] <- (summary(model))$coef[7:8] # fifth and sixth column are p values for intercept and predictor
    ACAtt[[i]][j,7] <- (confint(model, method = "Wald"))[3,1] # 7 is lower CI
    ACAtt[[i]][j,8] <- (confint(model, method = "Wald"))[3,2] # 8 is upper CI
    ACAtt[[i]][j,9] <- (r2_nakagawa(model))$R2_marginal # 11 is marginal R2
    ACAtt[[i]][j,10] <- (r2_nakagawa(model))$R2_conditional # 12 is conditional R2
    ACAtt[[i]][j,11] <- nobs(model) # 13 is n
    
  }
  
  colnames(ACAtt[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "LowerCI", "UpperCI",
                            "Marg_R2", "CondR2", "sample_size")
}
ACAtt <- dplyr::bind_rows(ACAtt)

ACAtt <- ACAtt %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, LowerCI,
                UpperCI, Marg_R2, CondR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval)

#Bind these four tables
GLMM_Analysis2b_Univariates_resistant <- rbind(Context, Demog, ACExp, ACAtt)

#Write to CSV
#write.csv(GLMM_Analysis2b_Univariates_resistant, file = "GLMM_Analysis2b_Univariates_Resistant.csv")
remove(GLMM_Analysis2b_Univariates_resistant)
remove(ACAtt)
remove(ACExp)
remove(Context)
remove(Demog)
remove(i)
remove(j)
remove(StimResp)
remove(model)

#Create dataframe containing relevant variables
#Start with responsive bears (data2)
#Make df for context
data2_context <- data2 %>%
  dplyr::select(bear_id, Event_Stim, bear_activity,
                location_new, JulDate)

#Make df for dmeography
data2_demog <- data2 %>%
  dplyr::select(bear_id, Event_Stim, AgeClass, Age, Sex)

#Make df for prev AC
data2_ACExp <- data2 %>%
  dplyr::select(bear_id, Event_Stim, Days_since_last_AC,
                day_sequence, count7N, count14N, count30N, 
                count60N, count120N, PrevAcIntensity)

#Make df for AC event attributes
data2_ACAtt <- data2 %>%
  dplyr::select(bear_id, Event_Stim, Total_Tools)

#Fix things that are broken in here:
#Replace NAs with mean for dist obs
#AGE in demography dataframe
#AGE
data2_demog <- data2_demog %>%
  group_by(Event_Stim) %>%
  mutate(Age = ifelse(is.na(Age) & Event_Stim == 1, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data2_demog <- data2_demog %>%
  group_by(Event_Stim) %>%
  mutate(Age = ifelse(is.na(Age) & Event_Stim == 0, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

#Unscaled
data2_unscaled <- data2_unscaled %>%
  group_by(Event_Stim) %>%
  mutate(Age = ifelse(is.na(Age) & Event_Stim == 1, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data2_unscaled <- data2_unscaled %>%
  group_by(Event_Stim) %>%
  mutate(Age = ifelse(is.na(Age) & Event_Stim == 0, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

#And remove entries with NAs in AC datasets (i.e., 'real NAs')
data2_ACExp <- na.omit(data2_ACExp)
data2_ACAtt <- na.omit(data2_ACAtt)


#Create dataframe containing relevant variables
#Now do resistant bears (data4)
#Make df for context
data4_context <- data4 %>%
  dplyr::select(bear_id, Event_Stim, bear_activity,
                location_new, JulDate)

#Make df for dmeography
data4_demog <- data4 %>%
  dplyr::select(bear_id, Event_Stim, AgeClass, Age, cubpresent, cubpresent_year)

#Make df for prev AC
data4_ACExp <- data4 %>%
  dplyr::select(bear_id, Event_Stim, Days_since_last_AC,
                day_sequence, count7N, count14N, count30N, 
                count60N, count120N, PrevAcIntensity)

#Make df for AC event attributes
data4_ACAtt <- data4 %>%
  dplyr::select(bear_id, Event_Stim, Total_Tools)

#Fix things that are broken in here:
#AGE in demography dataframe
#AGE
data4_demog <- data4_demog %>%
  group_by(Event_Stim) %>%
  mutate(Age = ifelse(is.na(Age) & Event_Stim == 1, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data4_demog <- data4_demog %>%
  group_by(Event_Stim) %>%
  mutate(Age = ifelse(is.na(Age) & Event_Stim == 0, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

#Unscaled
data4_unscaled <- data4_unscaled %>%
  group_by(Event_Stim) %>%
  mutate(Age = ifelse(is.na(Age) & Event_Stim == 1, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data4_unscaled <- data4_unscaled %>%
  group_by(Event_Stim) %>%
  mutate(Age = ifelse(is.na(Age) & Event_Stim == 0, mean(Age, na.rm = TRUE), Age)) %>%
  ungroup()

data4_demog$cubpresent_year[is.na(data4_demog$cubpresent_year)] <- "N"
data4_unscaled$cubpresent_year[is.na(data4_unscaled$cubpresent_year)] <- "N"


#And remove entries with NAs in AC datasets (i.e., 'real NAs')
data4_ACExp <- na.omit(data4_ACExp)
data4_ACAtt <- na.omit(data4_ACAtt)


#Begin all subsets modelling
#Start with known, responsive individuals

#Proceed with all subsets modelling for context
#Check for correlation
cor(data2_context[sapply(data2_context, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#No concerns

# fit model with all parameters
Context<-glmer(Event_Stim ~ (1|bear_id) + bear_activity + 
                 location_new + JulDate + I(JulDate^2), 
               data = data2_context, 
               family = binomial, 
               na.action = "na.fail",
               control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
Contextresults<-dredge(Context, trace = 2)
Contextresults #top 3!

GLMM_context1 <- get.models(Contextresults, 2)[[1]]
GLMM_context2 <- get.models(Contextresults, 3)[[1]]
GLMM_context3 <- get.models(Contextresults, 4)[[1]]

GLMM_context1 <- glmer(Event_Stim ~ bear_activity + location_new + (1 | bear_id),
                       family = binomial,
                       data = data2_context,
                       control = glmerControl(optimizer = "bobyqa"))

GLMM_context2 <- glmer(Event_Stim ~ bear_activity + JulDate + I(JulDate^2) + location_new + (1 | bear_id),
                       family = binomial,
                       data = data2_context,
                       control = glmerControl(optimizer = "bobyqa"))

GLMM_context3 <- glmer(Event_Stim ~ bear_activity + JulDate + location_new + (1 | bear_id),
                       family = binomial,
                       data = data2_context,
                       control = glmerControl(optimizer = "bobyqa"))


#Model average them
GLMM_contextAvg <- model.avg(GLMM_context1, GLMM_context2, GLMM_context3)
summary(GLMM_contextAvg)
confint(GLMM_contextAvg)

#OR for non continuous variables
exp(GLMM_contextAvg$coefficients)
exp(confint(GLMM_contextAvg))

#Repeat with unscaled
GLMM_context1_unscaled <- glmer(Event_Stim ~ bear_activity + location_new + (1 | bear_id),
                       family = binomial,
                       data = data2_unscaled,
                       control = glmerControl(optimizer = "bobyqa"))

GLMM_context2_unscaled <- glmer(Event_Stim ~ bear_activity + JulDate + I(JulDate^2) + location_new + (1 | bear_id),
                       family = binomial,
                       data = data2_unscaled,
                       control = glmerControl(optimizer = "bobyqa"))

GLMM_context3_unscaled <- glmer(Event_Stim ~ bear_activity + JulDate + location_new + (1 | bear_id),
                       family = binomial,
                       data = data2_unscaled,
                       control = glmerControl(optimizer = "bobyqa"))


#Model average them
GLMM_contextAvg_unscaled <- model.avg(GLMM_context1_unscaled,
                                      GLMM_context2_unscaled,
                                      GLMM_context3_unscaled)

#OR for  continuous variables
exp(GLMM_contextAvg_unscaled$coefficients)
exp(confint(GLMM_contextAvg_unscaled))
remove(Context)
remove(Contextresults)

#Get model performance metrics
check_collinearity(GLMM_context1) #1.02
check_collinearity(GLMM_context2) #1.07
check_collinearity(GLMM_context3) #1.07

#ROC AUC
roc.1 <- roc(data2_context$Event_Stim~fitted(GLMM_context1))
auc(roc.1) #0.718

roc.2 <- roc(data2_context$Event_Stim~fitted(GLMM_context2))
auc(roc.2) #0.718

roc.2 <- roc(data2_context$Event_Stim~fitted(GLMM_context3))
auc(roc.2) #0.716

remove(roc.1)
remove(roc.2)

#R2
r2_nakagawa(GLMM_context1)
r2_nakagawa(GLMM_context2)
r2_nakagawa(GLMM_context3)


ContextNull <- glmer(Event_Stim ~  (1 | bear_id),
                     data = data2_context,
                     family = "binomial",
                     control = glmerControl(optimizer = "bobyqa"))

anova(ContextNull, GLMM_context1, test = "Chisq") #P < 0.001
anova(ContextNull, GLMM_context2, test = "Chisq") #P < 0.001
anova(ContextNull, GLMM_context3, test = "Chisq") #P < 0.001

remove(ContextNull)

#Proceed with all subsets modelling for demography
#Check for correlation
cor(data2_demog[sapply(data2_demog, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#No concerns

#Use multiple imputation to populate age class
#Impute missing 'Age' values using mice
imputed_data <- mice(data2_demog, method = "pmm", m = 5)

#Complete the dataset
data2_demog <- complete(imputed_data)
remove(imputed_data)

#Impute missing values using mice
data2_demog_unscaled <- data2_unscaled %>%
  dplyr::select(bear_id, AgeClass, Sex, cubpresent, Age, Event_Stim)
imputed_data <- mice(data2_demog_unscaled, method = "pmm", m = 5)

#Complete the dataset
data2_demog_unscaled <- complete(imputed_data)
remove(imputed_data)

# fit model with all parameters
Demog<-glmer(Event_Stim ~ (1|bear_id) + Sex + AgeClass +
               Age, 
             data = data2_demog, 
             family = binomial, 
             na.action = "na.fail",
             control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
Demogresults<-dredge(Demog, trace = 2)
Demogresults #1 top models
GLMM_demog1 <- get.models(Demogresults, 1)[[1]]

GLMM_demog1 <- glmer(Event_Stim ~ Age + AgeClass + Sex + 
                       (1 | bear_id), family = "binomial",
                     data = data2_demog,
                     control = glmerControl(optimizer = "bobyqa"))

#Repeat with unscaled
GLMM_demog1_unscaled <- glmer(Event_Stim ~ Age + AgeClass + Sex + 
                                (1 | bear_id), family = "binomial",
                              data = data2_demog_unscaled,
                              control = glmerControl(optimizer = "bobyqa"))


#Get summary
summary(GLMM_demog1)
confint(GLMM_demog1, method = "Wald")

exp(fixef(GLMM_demog1))
exp(confint(GLMM_demog1, method = "Wald"))

#repeart for continuous variable
exp(fixef(GLMM_demog1_unscaled))
exp(confint(GLMM_demog1_unscaled, method = "Wald"))


remove(Demog)
remove(Demogresults)

#Get model performance metrics
check_collinearity(GLMM_demog1) #1.13


#ROC AUC
roc.1 <- roc(data2_demog$Event_Stim~fitted(GLMM_demog1))
auc(roc.1) #0.6689

remove(roc.1)


#R2
r2_nakagawa(GLMM_demog1)

DemogNull <- glmer(Event_Stim ~  (1 | bear_id),
                   data = data2_demog,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

anova(DemogNull, GLMM_demog1, test = "Chisq") #P < 0.001

remove(DemogNull)


#Proceed with all subsets modelling for Previous AC Exposure
#Check for correlation
cor(data2_ACExp[sapply(data2_ACExp, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#correlation exists!
#7 and 14
#7 and 30
#7 and 60
#14 and 30
#14 and 60
#30 and 60
#30 and 120
#60 and 120

#Make subset term
subset1 <- expression(!(count7N && count14N) + 
                        (count7N && count30N) +
                        (count7N && count60N) +
                        (count14N && count30N) +
                        (count14N && count60N) + 
                        (count30N && count60N) +
                        (count30N && count120N) +
                        (count60N && count120N))


# fit model with all parameters
ACExp<-glmer(Event_Stim ~ (1|bear_id) + day_sequence + count7N + count14N + count30N + 
               count60N + count120N + PrevAcIntensity, 
             data = data2_ACExp, 
             family = binomial, 
             na.action = "na.fail",
             control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
ACExpresults<-dredge(ACExp, trace = 2, subset = subset1)
ACExpresults #6 models :(

GLMMACExp_1 <- get.models(ACExpresults, 1)[[1]]
GLMMACExp_2 <- get.models(ACExpresults, 2)[[1]]
GLMMACExp_3 <- get.models(ACExpresults, 3)[[1]]
GLMMACExp_4 <- get.models(ACExpresults, 4)[[1]]
GLMMACExp_5 <- get.models(ACExpresults, 5)[[1]]
GLMMACExp_6 <- get.models(ACExpresults, 6)[[1]]

GLMMACExp_1 <- glmer(Event_Stim ~ count60N + day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExp_2 <- glmer(Event_Stim ~ day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExp_3 <- glmer(Event_Stim ~ count120N + day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExp_4 <- glmer(Event_Stim ~ count14N + day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExp_5 <- glmer(Event_Stim ~ count7N + day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExp_6 <- glmer(Event_Stim ~ count120N + count14N + day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

#Model average
GLMM_ACExpAvg <- model.avg(GLMMACExp_1, GLMMACExp_2, GLMMACExp_3,
                           GLMMACExp_4, GLMMACExp_5, GLMMACExp_6)
summary(GLMM_ACExpAvg)
confint(GLMM_ACExpAvg)


#Create unscaled versions
GLMMACExp_1_unscaled <- glmer(Event_Stim ~ count60N + day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExp_2_unscaled <- glmer(Event_Stim ~ day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExp_3_unscaled <- glmer(Event_Stim ~ count120N + day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExp_4_unscaled <- glmer(Event_Stim ~ count14N + day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExp_5_unscaled <- glmer(Event_Stim ~ count7N + day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExp_6_unscaled <- glmer(Event_Stim ~ count120N + count14N + day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))
#Model average
GLMM_ACExpAvg_unscaled <- model.avg(GLMMACExp_1_unscaled,
                                    GLMMACExp_2_unscaled,
                                    GLMMACExp_3_unscaled,
                                    GLMMACExp_4_unscaled,
                                    GLMMACExp_5_unscaled,
                                    GLMMACExp_6_unscaled)
exp(GLMM_ACExpAvg_unscaled$coefficients)
exp(confint(GLMM_ACExpAvg_unscaled))

remove(ACExp)
remove(ACExpresults)

#Get model performance metrics
check_collinearity(GLMMACExp_1) #1.02
check_collinearity(GLMMACExp_2) #1.00
check_collinearity(GLMMACExp_3) #1.02
check_collinearity(GLMMACExp_4) #1.10
check_collinearity(GLMMACExp_5) #1.26
check_collinearity(GLMMACExp_6) #1.38


#ROC AUC
roc.1 <- roc(data2_ACExp$Event_Stim~fitted(GLMMACExp_1))
auc(roc.1) #0.6904

roc.2 <- roc(data2_ACExp$Event_Stim~fitted(GLMMACExp_2))
auc(roc.2) #0.6917

roc.2 <- roc(data2_ACExp$Event_Stim~fitted(GLMMACExp_3))
auc(roc.2) #0.691

roc.2 <- roc(data2_ACExp$Event_Stim~fitted(GLMMACExp_4))
auc(roc.2) #0.692

roc.2 <- roc(data2_ACExp$Event_Stim~fitted(GLMMACExp_5))
auc(roc.2) #0.6915

roc.2 <- roc(data2_ACExp$Event_Stim~fitted(GLMMACExp_6))
auc(roc.2) #0.6914


remove(roc.1)
remove(roc.2)


#R2
r2_nakagawa(GLMMACExp_1)
r2_nakagawa(GLMMACExp_2)
r2_nakagawa(GLMMACExp_3)
r2_nakagawa(GLMMACExp_4)
r2_nakagawa(GLMMACExp_5)
r2_nakagawa(GLMMACExp_6)


ACExpNull <- glmer(Event_Stim ~  (1 | bear_id),
                   data = data2_ACExp,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

anova(ACExpNull, GLMMACExp_1, test = "Chisq") #P < 0.001
anova(ACExpNull, GLMMACExp_2, test = "Chisq") #P < 0.001
anova(ACExpNull, GLMMACExp_3, test = "Chisq") #P < 0.001
anova(ACExpNull, GLMMACExp_4, test = "Chisq") #P < 0.001
anova(ACExpNull, GLMMACExp_5, test = "Chisq") #P < 0.001
anova(ACExpNull, GLMMACExp_6, test = "Chisq") #P < 0.001


#Proceed with all subsets modelling for Previous AC Exposure
#Check for correlation
cor(data2_ACAtt[sapply(data2_ACAtt, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")

# fit model with all parameters
ACAtt<-glmer(Event_Stim ~ (1|bear_id) + Total_Tools, 
             data = data2_ACAtt, 
             family = binomial, 
             na.action = "na.fail",
             control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
ACAttresults<-dredge(ACAtt, trace = 2)
ACAttresults

GLMMACAtt_1 <- get.models(ACAttresults, 1)[[1]]


GLMMACAtt_1 <- glmer(Event_Stim ~ Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data2_ACAtt,
                     control = glmerControl(optimizer = "bobyqa"))

summary(GLMMACAtt_1)
confint(GLMMACAtt_1, method = "Wald")

exp(fixef(GLMMACAtt_1))
exp(confint(GLMMACAtt_1, method = "Wald"))

#Create unscaled versions
GLMMACAtt_1_unscaled <- glmer(Event_Stim ~ Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data2_unscaled,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACAtt_1_unscaled
exp(fixef(GLMMACAtt_1_unscaled))
exp(confint(GLMMACAtt_1_unscaled, method = "Wald"))

remove(ACAtt)
remove(ACAttresults)
remove(subset1)

#Get model performance metrics
#NA

#ROC AUC
roc.1 <- roc(data2_ACAtt$Event_Stim~fitted(GLMMACAtt_1))
auc(roc.1) #0.8076

remove(roc.1)


#R2
r2_nakagawa(GLMMACAtt_1)

ACAttNull <- glmer(Event_Stim ~  (1 | bear_id),
                   data = data2_ACAtt,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

anova(ACAttNull, GLMMACAtt_1, test = "Chisq") #P < 0.001

remove(ACAttNull)

#Repeat this modelling approach for AC-resistant bears

#Check for correlation
cor(data4_context[sapply(data4_context, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#No concerns

# fit model with all parameters
ContextP<-glmer(Event_Stim ~ (1|bear_id) + bear_activity + 
                 location_new + JulDate + I(JulDate^2), 
               data = data4_context, 
               family = binomial, 
               na.action = "na.fail",
               control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
ContextPresults<-dredge(ContextP, trace = 2)
ContextPresults #1 top model

GLMM_contextP1 <- get.models(ContextPresults, 1)[[1]]

GLMM_contextP1 <- glmer(Event_Stim ~ bear_activity + JulDate + I(JulDate^2) + location_new + (1 | bear_id),
                       family = binomial,
                       data = data4_context,
                       control = glmerControl(optimizer = "bobyqa"))

GLMM_contextP1_unscaled <- glmer(Event_Stim ~ bear_activity + JulDate + I(JulDate^2) + location_new + (1 | bear_id),
                        family = binomial,
                        data = data4_unscaled,
                        control = glmerControl(optimizer = "bobyqa"))

summary(GLMM_contextP1)
confint(GLMM_contextP1, method = "Wald")
exp(fixef(GLMM_contextP1))
exp(confint(GLMM_contextP1, method = "Wald"))

exp(fixef(GLMM_contextP1_unscaled))
exp(confint(GLMM_contextP1_unscaled, method = "Wald"))

#Get model performance metrics
check_collinearity(GLMM_contextP1) #1.06

#ROC AUC
roc.1 <- roc(data4_context$Event_Stim~fitted(GLMM_contextP1))
auc(roc.1) #0.666

remove(roc.1)

#R2
r2_nakagawa(GLMM_contextP1)


ContextNullP <- glmer(Event_Stim ~  (1 | bear_id),
                     data = data4_context,
                     family = "binomial",
                     control = glmerControl(optimizer = "bobyqa"))

anova(ContextNullP, GLMM_contextP1, test = "Chisq") #P < 0.001
remove(ContextNullP)

#Proceed with all subsets modelling for demography
#Check for correlation
cor(data4_demog[sapply(data4_demog, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#No concerns

#Use multiple imputation to populate age class
#Impute missing 'Age' values using mice
imputed_data <- mice(data4_demog, method = "pmm", m = 5)

#Complete the dataset
data4_demog <- complete(imputed_data)
remove(imputed_data)

#Impute missing values using mice
data4_demog_unscaled <- data4_unscaled %>%
  dplyr::select(bear_id, AgeClass, Sex, cubpresent, Age, Event_Stim)
imputed_data <- mice(data4_demog_unscaled, method = "pmm", m = 5)

#Complete the dataset
data4_demog_unscaled <- complete(imputed_data)
remove(imputed_data)

# fit model with all parameters
DemogP<-glmer(Event_Stim ~ (1|bear_id) + AgeClass +
               Age + I(Age^2) + cubpresent_year + cubpresent, 
             data = data4_demog, 
             family = binomial, 
             na.action = "na.fail",
             control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
DemogPresults<-dredge(DemogP, trace = 2)
DemogPresults #4 top models
GLMM_demogP1 <- get.models(DemogPresults, 1)[[1]]
GLMM_demogP2 <- get.models(DemogPresults, 2)[[1]]
GLMM_demogP3 <- get.models(DemogPresults, 3)[[1]]
GLMM_demogP4 <- get.models(DemogPresults, 4)[[1]]

GLMM_demogP1 <- glmer(Event_Stim ~ Age + I(Age^2) + cubpresent_year + 
                       (1 | bear_id), family = "binomial",
                     data = data4_demog,
                     control = glmerControl(optimizer = "bobyqa"))

GLMM_demogP2 <- glmer(Event_Stim ~ Age + AgeClass + cubpresent_year + 
                        (1 | bear_id), family = "binomial",
                      data = data4_demog,
                      control = glmerControl(optimizer = "bobyqa"))

GLMM_demogP3 <- glmer(Event_Stim ~ Age + I(Age^2) + AgeClass + cubpresent_year + 
                        (1 | bear_id), family = "binomial",
                      data = data4_demog,
                      control = glmerControl(optimizer = "bobyqa"))

GLMM_demogP4 <- glmer(Event_Stim ~ Age + I(Age^2) + cubpresent + cubpresent_year + 
                        (1 | bear_id), family = "binomial",
                      data = data4_demog,
                      control = glmerControl(optimizer = "bobyqa"))


#Repeat with unscaled
GLMM_demogP1_unscaled <- glmer(Event_Stim ~ Age + I(Age^2) + cubpresent_year + 
                        (1 | bear_id), family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

GLMM_demogP2_unscaled <- glmer(Event_Stim ~ Age + AgeClass + cubpresent_year + 
                        (1 | bear_id), family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

GLMM_demogP3_unscaled <- glmer(Event_Stim ~ Age + I(Age^2) + AgeClass + cubpresent_year + 
                        (1 | bear_id), family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

GLMM_demogP4_unscaled <- glmer(Event_Stim ~ Age + I(Age^2) + cubpresent + cubpresent_year + 
                        (1 | bear_id), family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

#Average
GLMMdemogPAvg <- model.avg(GLMM_demogP1,
                           GLMM_demogP2,
                           GLMM_demogP3,
                           GLMM_demogP4)

GLMMdemogPAvg_unscaled <- model.avg(GLMM_demogP1_unscaled,
                            GLMM_demogP4_unscaled)

#Get summary
summary(GLMMdemogPAvg)
confint(GLMMdemogPAvg)

exp(GLMMdemogPAvg$coefficients)
exp(confint(GLMMdemogPAvg))

#repeart for continuous variable
exp(GLMMdemogPAvg_unscaled$coefficients)
exp(confint(GLMMdemogPAvg_unscaled))

remove(DemogP)
remove(DemogPresults)

#Get model performance metrics
check_collinearity(GLMM_demogP1) #1.26
check_collinearity(GLMM_demogP2) #1.35
check_collinearity(GLMM_demogP3) #1.51
check_collinearity(GLMM_demogP4) #1.39


#ROC AUC
roc.1 <- roc(data4_demog$Event_Stim~fitted(GLMM_demogP1))
auc(roc.1) #0.6421

roc.1 <- roc(data4_demog$Event_Stim~fitted(GLMM_demogP2))
auc(roc.1) #0.64

roc.1 <- roc(data4_demog$Event_Stim~fitted(GLMM_demogP3))
auc(roc.1) #0.6406

roc.1 <- roc(data4_demog$Event_Stim~fitted(GLMM_demogP4))
auc(roc.1) #0.6423

remove(roc.1)


#R2
r2_nakagawa(GLMM_demogP1)
r2_nakagawa(GLMM_demogP2)
r2_nakagawa(GLMM_demogP3)
r2_nakagawa(GLMM_demogP4)

DemogPNull <- glmer(Event_Stim ~  (1 | bear_id),
                   data = data4_demog,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

anova(DemogPNull, GLMM_demogP1, test = "Chisq") #P = 0.001
anova(DemogPNull, GLMM_demogP2, test = "Chisq") #P = 0.001
anova(DemogPNull, GLMM_demogP3, test = "Chisq") #P = 0.001
anova(DemogPNull, GLMM_demogP4, test = "Chisq") #P = 0.001

remove(DemogPNull)


#Proceed with all subsets modelling for Previous AC Exposure
#Check for correlation
cor(data4_ACExp[sapply(data4_ACExp, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#correlation exists!
#7 and 14
#7 and 30
#14 and 30
#14 and 60
#30 and 60
#30 and 120
#60 and 120

#Make subset term
subset1 <- expression(!(count7N && count14N) + 
                        (count7N && count30N) +
                        (count14N && count30N) +
                        (count14N && count60N) + 
                        (count30N && count60N) +
                        (count30N && count120N) +
                        (count60N && count120N))


# fit model with all parameters
ACExpP<-glmer(Event_Stim ~ (1|bear_id) + day_sequence + count7N + count14N + count30N + 
               count60N + count120N + PrevAcIntensity, 
             data = data4_ACExp, 
             family = binomial, 
             na.action = "na.fail",
             control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
ACExpPresults<-dredge(ACExpP, trace = 2, subset = subset1)
ACExpPresults #3 models :(

GLMMACExpP_1 <- get.models(ACExpPresults, 1)[[1]]
GLMMACExpP_2 <- get.models(ACExpPresults, 2)[[1]]
GLMMACExpP_3 <- get.models(ACExpPresults, 3)[[1]]


GLMMACExpP_1 <- glmer(Event_Stim ~ count60N + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data4_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExpP_2 <- glmer(Event_Stim ~ count60N + day_sequence + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data4_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

GLMMACExpP_3 <- glmer(Event_Stim ~ count60N + count7N + PrevAcIntensity + (1 | bear_id),
                     family = "binomial",
                     data = data4_ACExp,
                     control = glmerControl(optimizer = "bobyqa"))

#repeat for unscaled
GLMMACExpP_1_unscaled <- glmer(Event_Stim ~ count60N + PrevAcIntensity + (1 | bear_id),
                      family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

GLMMACExpP_2_unscaled <- glmer(Event_Stim ~ count60N + day_sequence + PrevAcIntensity + (1 | bear_id),
                      family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

GLMMACExpP_3_unscaled <- glmer(Event_Stim ~ count60N + count7N + PrevAcIntensity + (1 | bear_id),
                      family = "binomial",
                      data = data4_unscaled,
                      control = glmerControl(optimizer = "bobyqa"))

#Model average
GLMM_ACExpPAvg <- model.avg(GLMMACExpP_1, GLMMACExpP_2, GLMMACExpP_3)
GLMM_ACExpPAvg_unscaled <- model.avg(GLMMACExpP_1_unscaled,
                                     GLMMACExpP_2_unscaled, 
                                     GLMMACExpP_3_unscaled)

summary(GLMM_ACExpPAvg)
confint(GLMM_ACExpPAvg)

exp(GLMM_ACExpPAvg_unscaled$coefficients)
exp(confint(GLMM_ACExpPAvg_unscaled))

remove(ACExpP)
remove(ACExpPresults)

#Get model performance metrics
check_collinearity(GLMMACExpP_1) #1.01
check_collinearity(GLMMACExpP_2) #1.06
check_collinearity(GLMMACExpP_3) #1.39


#ROC AUC
roc.1 <- roc(data4_ACExp$Event_Stim~fitted(GLMMACExpP_1))
auc(roc.1) #0.6904

roc.2 <- roc(data4_ACExp$Event_Stim~fitted(GLMMACExpP_2))
auc(roc.2) #0.6917

roc.2 <- roc(data4_ACExp$Event_Stim~fitted(GLMMACExpP_3))
auc(roc.2) #0.691


remove(roc.1)
remove(roc.2)


#R2
r2_nakagawa(GLMMACExpP_1)
r2_nakagawa(GLMMACExpP_2)
r2_nakagawa(GLMMACExpP_3)


ACExpPNull <- glmer(Event_Stim ~  (1 | bear_id),
                   data = data4_ACExp,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

anova(ACExpPNull, GLMMACExpP_1, test = "Chisq") #P < 0.001
anova(ACExpPNull, GLMMACExpP_2, test = "Chisq") #P < 0.001
anova(ACExpPNull, GLMMACExpP_3, test = "Chisq") #P < 0.001
remove(ACExpPNull)

#Proceed with all subsets modelling for Previous AC Exposure
#Check for correlation
cor(data4_ACAtt[sapply(data4_ACAtt, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")

# fit model with all parameters
ACAtt<-glmer(Event_Stim ~ (1|bear_id) + Total_Tools, 
             data = data4_ACAtt, 
             family = binomial, 
             na.action = "na.fail",
             control = glmerControl(optimizer = "bobyqa"))

#Run all subsets
ACAttresults<-dredge(ACAtt, trace = 2)
ACAttresults

GLMMACAttP_1 <- get.models(ACAttresults, 1)[[1]]


GLMMACAttP_1 <- glmer(Event_Stim ~ Total_Tools + (1 | bear_id),
                     family = "binomial",
                     data = data4_ACAtt,
                     control = glmerControl(optimizer = "bobyqa"))

summary(GLMMACAttP_1)
confint(GLMMACAttP_1, method = "Wald")

#Create unscaled versions
GLMMACAttP_1_unscaled <- glmer(Event_Stim ~ Total_Tools + (1 | bear_id),
                              family = "binomial",
                              data = data4_unscaled,
                              control = glmerControl(optimizer = "bobyqa"))

exp(fixef(GLMMACAttP_1_unscaled))
exp(confint(GLMMACAttP_1_unscaled, method = "Wald"))

remove(ACAtt)
remove(ACAttresults)
remove(subset1)

#Get model performance metrics
#NA

#ROC AUC
roc.1 <- roc(data4_ACAtt$Event_Stim~fitted(GLMMACAttP_1))
auc(roc.1) #0.8076

remove(roc.1)


#R2
r2_nakagawa(GLMMACAttP_1)

ACAttNull <- glmer(Event_Stim ~  (1 | bear_id),
                   data = data4_ACAtt,
                   family = "binomial",
                   control = glmerControl(optimizer = "bobyqa"))

anova(ACAttNull, GLMMACAttP_1, test = "Chisq") #P < 0.001

remove(ACAttNull)

#Now move on to univariates for GLMs (unknown bears)
#
Context <- list()
for(i in c(1:6)) {
  if(i==1){StimResp <- ("DistCov")}
  if(i==2){StimResp <- ("DistObs")}
  if(i==3){StimResp <- ("vehicle_mark")}
  if(i==4){StimResp <- ("bear_activity")}
  if(i==5){StimResp <- ("location_new")}
  if(i==6){StimResp <- ("JulDate")}
  
  
  # Create a data frame to store the results from all the models.
  Context[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(StimResp)){
    
    model <- glm(Event_Stim ~ data3[,j], # Create the predictive model
                 data=data3, family = binomial)
    
    Context[[i]][j,1] <- j # First column is the predictor
    Context[[i]][j,2] <- AIC(model) # Second column is AIC
    Context[[i]][j,3:4] <- model$coefficients # thirs and fourth column are beta for intercept and predictor
    Context[[i]][j,5:6] <- coef(summary(model))[,4] # fifth and sixth column are p values for intercept and predictor
    Context[[i]][j,7:10] <- confint(model) # 7, 8, 9, and 10 are CIs
    Context[[i]][j,11] <- PseudoR2(model, which = "McFadden") # 11 is McFadden R2
    Context[[i]][j,12] <- PseudoR2(model, which = "Nagelkerke") # 12 is McFadden R2
    Context[[i]][j,13] <- nobs(model) # 13 is n
    
  }
  
  colnames(Context[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                              "Intercept_pval", "Predictor_pval", "Intercept_LowerCI", 
                              "Predictor_LowerCI", "Intercept_UpperCI", "Predictor_UpperCI",
                              "McFaddenR2", "NagelkerkeR2", "sample_size")
}
Context <- dplyr::bind_rows(Context)

Context <- Context %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, Predictor_LowerCI,
                Predictor_UpperCI, McFaddenR2, NagelkerkeR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval,
                "LowCI" = Predictor_LowerCI,
                "UppCI" = Predictor_UpperCI)

#Model a few of these independently
mod1 <- glm(Event_Stim ~ bear_activity,
            data=data3, family = binomial)
summary(mod1)
confint(mod1, method = "Wald")
PseudoR2(mod1, which = "McFadden")
PseudoR2(mod1, which = "Nagelkerke")
remove(mod1)

mod1 <- glm(Event_Stim ~ location_new,
            data=data3, family = binomial)
summary(mod1)
confint(mod1, method = "Wald")
PseudoR2(mod1, which = "McFadden")
PseudoR2(mod1, which = "Nagelkerke")
remove(mod1)

mod3 <- glm(Event_Stim ~ JulDate + I(JulDate^2),
            data=data3, family = binomial)
summary(mod3)
confint(mod3, method = "Wald")
PseudoR2(mod3, which = "McFadden")
PseudoR2(mod3, which = "Nagelkerke")
remove(mod3)


#Proceed with Dmeography
Demog <- list()
for(i in c(1:2)) {
  #if(i==1){StimResp <- ("AgeClass")} #singular fit!!
  if(i==1){StimResp <- ("Sex")}
  if(i==2){StimResp <- ("cubpresent")}
  
  
  # Create a data frame to store the results from all the models.
  Demog[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(StimResp)){
    
    model <- glm(Event_Stim ~ data3[,j], # Create the predictive model
                 data=data3, family = binomial)
    
    Demog[[i]][j,1] <- j # First column is the predictor
    Demog[[i]][j,2] <- AIC(model) # Second column is AIC
    Demog[[i]][j,3:4] <- model$coefficients # thirs and fourth column are beta for intercept and predictor
    Demog[[i]][j,5:6] <- coef(summary(model))[,4] # fifth and sixth column are p values for intercept and predictor
    Demog[[i]][j,7:10] <- confint(model) # 7, 8, 9, and 10 are CIs
    Demog[[i]][j,11] <- PseudoR2(model, which = "McFadden") # 11 is McFadden R2
    Demog[[i]][j,12] <- PseudoR2(model, which = "Nagelkerke") # 12 is McFadden R2
    Demog[[i]][j,13] <- nobs(model) # 13 is n
    
  }
  
  colnames(Demog[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                            "Intercept_pval", "Predictor_pval", "Intercept_LowerCI", 
                            "Predictor_LowerCI", "Intercept_UpperCI", "Predictor_UpperCI",
                            "McFaddenR2", "NagelkerkeR2", "sample_size")
}
Demog <- dplyr::bind_rows(Demog)

Demog <- Demog %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, Predictor_LowerCI,
                Predictor_UpperCI, McFaddenR2, NagelkerkeR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval,
                "LowCI" = Predictor_LowerCI,
                "UppCI" = Predictor_UpperCI)



#Finally AC attributes
AC <- list()
for(i in c(1:1)) {
  if(i==1){StimResp <- ("Total_Tools")}
  
  
  # Create a data frame to store the results from all the models.
  AC[[i]] <- data.frame()
  
  # For every variable you want to test:
  for(j in c(StimResp)){
    
    model <- glm(Event_Stim ~ data3[,j], # Create the predictive model
                 data=data3, family = binomial)
    
    AC[[i]][j,1] <- j # First column is the predictor
    AC[[i]][j,2] <- AIC(model) # Second column is AIC
    AC[[i]][j,3:4] <- model$coefficients # thirs and fourth column are beta for intercept and predictor
    AC[[i]][j,5:6] <- coef(summary(model))[,4] # fifth and sixth column are p values for intercept and predictor
    AC[[i]][j,7:10] <- confint(model) # 7, 8, 9, and 10 are CIs
    AC[[i]][j,11] <- PseudoR2(model, which = "McFadden") # 11 is McFadden R2
    AC[[i]][j,12] <- PseudoR2(model, which = "Nagelkerke") # 12 is McFadden R2
    AC[[i]][j,13] <- nobs(model) # 13 is n
    
  }
  
  colnames(AC[[i]]) <- c("predictor", "AIC", "Intercept_Beta", "Predictor_beta",
                         "Intercept_pval", "Predictor_pval", "Intercept_LowerCI", 
                         "Predictor_LowerCI", "Intercept_UpperCI", "Predictor_UpperCI",
                         "McFaddenR2", "NagelkerkeR2", "sample_size")
}
AC <- dplyr::bind_rows(AC)

AC <- AC %>%
  dplyr::select(predictor, AIC, Predictor_beta, Predictor_pval, Predictor_LowerCI,
                Predictor_UpperCI, McFaddenR2, NagelkerkeR2, sample_size) %>%
  dplyr::rename("Beta" = Predictor_beta,
                "pvalue" = Predictor_pval,
                "LowCI" = Predictor_LowerCI,
                "UppCI" = Predictor_UpperCI)

#Bind these three tables
GLM_Analysis2b_Univariates <- rbind(Context, Demog, AC)

#Write to CSV
#write.csv(GLM_Analysis2b_Univariates, file = "GLM_Analysis2b_Univariates.csv")
remove(GLM_Analysis2b_Univariates)
remove(AC)
remove(Context)
remove(Demog)
remove(i)
remove(j)
remove(StimResp)
remove(model)


#Now it is time to do the all subsets moelling approach for each of context and AC event

#For context, retain location, activity, and dist. observer
data3_context <- data3 %>%
  dplyr::select(Event_Stim, DistObs, bear_activity,
                location_new, JulDate)


#For demography, retaincub presence and sex
data3_demog <- data3 %>%
  dplyr::select(Event_Stim, cubpresent, Sex)


#For AC event, retain total tools
data3_ACAtt <- data3 %>%
  dplyr::select(Event_Stim, Total_Tools)

#Check for NA values
unique(data3_context$DistObs) #NAs

#Replace NAs with mean for dist obs
data3_context <- data3_context %>%
  group_by(Event_Stim) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Event_Stim == 1, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

data3_context <- data3_context %>%
  group_by(Event_Stim) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Event_Stim == 0, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

#Repeat for unscaled data
data3_unscaled <- data3_unscaled %>%
  group_by(Event_Stim) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Event_Stim == 1, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

data3_unscaled <- data3_unscaled %>%
  group_by(Event_Stim) %>%
  mutate(DistObs = ifelse(is.na(DistObs) & Event_Stim == 0, mean(DistObs, na.rm = TRUE), DistObs)) %>%
  ungroup()

#Proceed with all subsets modelling for context
#Check for correlation
cor(data3_context[sapply(data3_context, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#No concerns

# fit model with all parameters
Context<-glm(Event_Stim ~ DistObs + bear_activity + 
               location_new + JulDate + I(JulDate^2), 
             data = data3_context, 
             family = binomial, 
             na.action = "na.fail")

#Run all subsets
Contextresults<-dredge(Context, trace = 2)
Contextresults #1 top model

GLM_context1 <- get.models(Contextresults, 1)[[1]]

GLM_context1 <- glm(formula = Event_Stim ~ bear_activity + DistObs + location_new + 
                      1, family = binomial, data = data3_context, na.action = "na.fail")

GLM_context1_unscaled <- glm(formula = Event_Stim ~ bear_activity + DistObs + location_new + 
                      1, family = binomial, data = data3_unscaled, na.action = "na.fail")

summary(GLM_context1)
confint(GLM_context1)
exp(GLM_context1$coefficients)
exp(confint(GLM_context1))

exp(GLM_context1_unscaled$coefficients)
exp(confint(GLM_context1_unscaled))

#Get model performance metrics
check_collinearity(GLM_context1) #1.08

#ROC AUC
roc.1 <- roc(data3_context$Event_Stim~fitted(GLM_context1))
auc(roc.1) #0.6467

remove(roc.1)

#R2
PseudoR2(GLM_context1, which = "McFadden") #0.04250959  
PseudoR2(GLM_context1, which = "Nagelkerke") #0.06702254  

ContextNull <- glm(Event_Stim ~ 1,
                   data = data3_context,
                   family = "binomial")

anova(ContextNull, GLM_context1, test = "Chisq") #P < 0.001

remove(ContextNull)
remove(Context)
remove(Contextresults)

#Proceed with all subsets modelling for demography
#Impute missing values for SEX
imputed_data <- mice(data3_demog, method = "pmm", m = 5)
data3_demog <- complete(imputed_data)
remove(imputed_data)

# fit model with all parameters
Demog<-glm(Event_Stim ~ Sex + cubpresent, 
           data = data3_demog, 
           family = binomial, 
           na.action = "na.fail")

#Run all subsets
Demogresults<-dredge(Demog, trace = 2)
Demogresults #1 models

GLMdemog_1 <- get.models(Demogresults, 1)[[1]]

GLMdemog_1 <- glm(formula = Event_Stim ~ cubpresent + Sex + 1, family = binomial, 
                  data = data3_demog, na.action = "na.fail")

#
summary(GLMdemog_1)
confint(GLMdemog_1, method = "Wald")

exp(GLMdemog_1$coefficients)
exp(confint(GLMdemog_1))

remove(Demog)
remove(Demogresults)


#Get model performance metrics
check_collinearity(GLMdemog_1) #1.18


#ROC AUC
roc.1 <- roc(data3_demog$Event_Stim~fitted(GLMdemog_1))
auc(roc.1) #0.5795

remove(roc.1)

#R2
PseudoR2(GLMdemog_1, which = "McFadden") #0.02035481 
PseudoR2(GLMdemog_1, which = "Nagelkerke") #0.03246393  

DemogNull <- glm(Event_Stim ~  1,
                 data = data3_demog,
                 family = "binomial")

anova(DemogNull, GLMdemog_1, test = "Chisq") #P < 0.001
remove(DemogNull)


#Proceed with all subsets modelling for AC Event attributes
#Check for correlation
cor(data3_ACAtt[sapply(data3_ACAtt, is.numeric)], method = c("pearson"), use = "pairwise.complete.obs")
#No concerns

# fit model with all parameters
ACAtt<-glm(Event_Stim ~ Total_Tools, 
           data = data3_ACAtt, 
           family = binomial, 
           na.action = "na.fail")

#Run all subsets
ACAttresults<-dredge(ACAtt, trace = 2)
ACAttresults #1 model

GLMACAtt_1 <- get.models(ACAttresults, 1)[[1]]

GLMACAtt_1 <- glm(formula = Event_Stim ~ Total_Tools + 1, 
                  family = binomial, data = data3_ACAtt, na.action = "na.fail")


summary(GLMACAtt_1)
confint(GLMACAtt_1)

#Create unscaled versions
GLMACAtt_1_unscaled <- glm(formula = Event_Stim ~ Total_Tools + 1, 
                           family = binomial, data = data3_unscaled, na.action = "na.fail")


exp(GLMACAtt_1_unscaled$coefficients)
exp(confint(GLMACAtt_1_unscaled))

remove(ACAtt)
remove(ACAttresults)

#ROC AUC
roc.1 <- roc(data3_ACAtt$Event_Stim~fitted(GLMACAtt_1))
auc(roc.1) #0.7317

remove(roc.1)

#R2
PseudoR2(GLMACAtt_1, which = "McFadden") #0.1296979  
PseudoR2(GLMACAtt_1, which = "Nagelkerke") #0.195514 

ACAttNull <- glm(Event_Stim ~  1,
                 data = data3_ACAtt,
                 family = "binomial")

anova(ACAttNull, GLMACAtt_1, test = "Chisq") #P < 0.001

remove(ACAttNull)


#Now create relevant plots.--------------------------------- 
plot_summs(GLMM_context1, GLMM_context2, GLMM_context3,
                GLMM_contextP1,
                GLM_context1)

plot_summs(GLMM_demog1,
                GLMM_demogP1, GLMM_demogP2, GLMM_demogP3, GLMM_demogP4,
           GLMdemog_1)

plot_summs(GLMMACExp_1, GLMMACExp_2, GLMMACExp_3, GLMMACExp_4, GLMMACExp_5, GLMMACExp_6,
                GLMMACExpP_1, GLMMACExpP_2, GLMMACExpP_3,
           colors = c("blue", "blue", "blue",
                      "blue", "blue", "blue",
                      "blue", "blue", "blue"))

plot_summs(GLMMACAtt_1,
                GLMMACAttP_1,
                GLMACAtt_1)  


COEFPLOT <- plot_summs(GLMM_context1, GLMM_context2, GLMM_context3,
                       GLMM_demog1,
                       GLMMACExp_1, GLMMACExp_2, GLMMACExp_3, GLMMACExp_4, GLMMACExp_5, GLMMACExp_6,
                       GLMACAtt_1,
                       GLMM_contextP1, 
                       GLMM_demogP1, GLMM_demogP2, GLMM_demogP3, GLMM_demogP4,
                       GLMMACExpP_1, GLMMACExpP_2, GLMMACExpP_3,
                       GLMMACAttP_1,
                       GLM_context1,
                       GLMdemog_1,
                       GLMACAtt_1,
                       colors = c("#b40e38", "#b40e38", "#b40e38",
                                  "#0082A2",
                                  "#ffc425", "#ffc425","#ffc425", "#ffc425","#ffc425", "#ffc425",
                                  "#007c3e",
                                  "#ff004d", 
                                  "#00aedb", "#00aedb","#00aedb", "#00aedb",
                                  "#ffeba1", "#ffeba1","#ffeba1",
                                  "#00b159",
                                  "#e68195",
                                  "lightblue",
                                  "lightgreen"),
                                  point.size = 8,
                       point.shape = c(16,16,16,16, 16, 16, 16, 16, 16, 16, 16,
                                       17,17, 17, 17, 17, 17, 17,17,17,
                                       15, 15, 15),
                       coefs = c("Dist. Observer" = "DistObs",
                                 "Travelling" = "bear_activityTravelling",
                                 "Feeding" = "bear_activityFeeding",
                                 "Resting" = "bear_activityResting",
                                 "Location- Roadside" = "location_newRoadside",
                                 "Location- All Day" = "location_newAllDay",
                                 "Location- Day Use" = "location_newDiurnal",
                                 "Julian Date (linear)" = "JulDate",
                                 "Julian Date (quadratic)" = "I(JulDate^2)",
                                 "Cub(s) present (year)" = "cubpresent_yearY",
                                 "Cub(s) present (event)" = "cubpresentY",
                                 "Immature" = "AgeClassImmature",
                                 "Age (linear)" = "Age",
                                 "Age (quadratic)" = "I(Age^2)",
                                 "Female" = "SexFemale",
                                 "Prev. AC Complexity" = "PrevAcIntensity",
                                 "No. AC within day" = "day_sequence",
                                 "No. AC in last 7 days" = "count7N",
                                 "No. AC in last 14 days" = "count14N",
                                 "No. AC in last 60 days" = "count60N",
                                 "No. AC in last 120 days" = "count120N",
                                 "Total Tools" = "Total_Tools")) +
  theme(legend.position = "none",
        axis.title.x=element_blank(),
        axis.text.y = element_text(colour = "black", face = "plain", size = 12),
        axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        panel.border = element_rect(colour = "black", fill=NA, size=1)) + 
  ggtitle("A. Predictors of Departure without High-Intensity Stimuli") +
  geom_hline(yintercept = c(1.5, 7.5, 13.5), linetype = "dashed", color = "black", size = 1.5)

#Make marginal plots of specific effects:
#DATE: resistant and responsive
#AGE : resistant and responsive
#Pregv AC complexity (resistant + responsive)
#lATst 60 (resistant +responsive)
Bpreds <- ggpredict(GLMM_context2_unscaled, terms = "JulDate [all]")
B <- ggplot(Bpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Departure") +
  ggtitle("B. Effect of Julian Date on Probability of\n Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001)) +
xlim(120,320)
B


Cpreds <- ggpredict(GLMM_contextP1_unscaled, terms = "JulDate [all]")
C <- ggplot(Cpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ff004d", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ff004d", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Departure") +
  ggtitle("C. Effect of Julian Date on Probability of\n Departure (Tolerant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001)) +
  xlim(120,320)
C

Dpreds <- ggpredict(GLMM_demog1_unscaled, terms = "Age [all]")
D <- ggplot(Dpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#0082A2", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#0082A2", alpha = 0.2) +
  theme_classic() +
  labs(x = "Age (years)", y = "Predicted Probability of Departure") +
  ggtitle("D. Effect of Age on Probability of\n  Departure (Respponsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001)) +
  xlim(0,30)
D

Epreds <- ggpredict(GLMM_demogP2_unscaled, terms = "Age [all]")
E <- ggplot(Epreds, aes(x = x, y = predicted)) +
  geom_line(color = "#00aedb", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#00aedb", alpha = 0.2) +
  theme_classic() +
  labs(x = "Age (years)", y = "Predicted Probability of Departure") +
  ggtitle("E. Effect of Age on Probability of\n  Departure (Tolerant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))  +
  xlim(0,25)
E

Fpreds <- ggpredict(GLMMACExp_1_unscaled, terms = "PrevAcIntensity [all]")
F <- ggplot(Fpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "Complexity of Previous AC Event", y = "Predicted Probability of Departure") +
  ggtitle("F. Effect of Complexity on Probability of\n Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001)) +
  xlim(0,5)
F

Gpreds <- ggpredict(GLMMACExp_1_unscaled, terms = "count60N [all]")
G <- ggplot(Gpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. AC events in last 60 Days", y = "Predicted Probability of Departure") +
  ggtitle("G. Effect of AC Exposure on Probability of\n Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001)) +
  xlim(0,70)
G

Hpreds <- ggpredict(GLMMACExpP_1_unscaled, terms = "count60N [all]")
H <- ggplot(Hpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffeba1", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffeba1", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. AC events in last 60 Days", y = "Predicted Probability of Departure") +
  ggtitle("H. Effect of AC Exposure on Probability of\n Departure (Tolerant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
H

Ipreds <- ggpredict(GLMMACAttP_1_unscaled, terms = "Total_Tools[0:10 by=0.1]")
I <- ggplot(Ipreds, aes(x = x, y = predicted)) +
  geom_line(color = "#00b159", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#00b159", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. Tools Used", y = "Predicted Probability of Departure") +
  ggtitle("I. Effect of Tools Used on Probability of\n Departure (Resistant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
I

#Get a legend
LegPlot <- plot_summs(GLMMACAtt_1, GLMMACAtt_1, GLMMACAtt_1, 
                      GLMMACAtt_1,GLMMACAtt_1, GLMMACAtt_1,
                      GLMMACAtt_1, GLMMACAtt_1,
                      GLMMACAtt_1, GLMMACAtt_1, GLMMACAtt_1,
                      colors = c("#b40e38", "#ff004d", "#e68195",
                                 "#0082A2","#00aedb", "lightblue",
                                 "#ffc425", "#ffeba1",
                                 "#007c3e","#00b159","lightgreen"),
                      
                      point.size = 8,
                      point.shape = c(16,17,15,
                                      16,17, 15,
                                      16,17,
                                      16,17,15),
                      model.names = c("Context (AC-Responsive Bears)",
                                      "Context (AC-Tolerant Bears)",
                                      "Context (Unidentified Bears)",
                                      "Demography (AC-Responsive Bears)",
                                      "Demography (AC-Tolerant Bears)",
                                      "Demography (Unidentified Bears)",
                                      "AC Exposure (AC-Responsive Bears)",
                                      "AC Exposure (AC-Tolerant Bears)",
                                      "AC Attributes (AC-Responsive Bears)",
                                      "AC Attributes (AC-Tolerant Bears)",
                                      "AC Attributes (Unidentified Bears)")) +
  theme(axis.title.x=element_blank(),
        axis.text.y = element_text(colour = "black", face = "plain", size = 12),
        legend.text = element_text(colour = "black", face = "plain", size = 12),
        legend.background = element_rect(color = "black", fill = "transparent"),
        legend.title = element_blank(),
        axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        panel.border = element_rect(colour = "black", fill=NA, size=1)) + 
  ggtitle("A. Predictors of Arrival Response") +
  geom_hline(yintercept = c(1.5, 4.5), linetype = "dashed", color = "black", size = 1.5) + 
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 3, byrow = TRUE),
         shape = guide_legend(nrow = 3, byrow = TRUE))
legend <- get_legend(LegPlot)

#Make a combined plot:
BC <- ggarrange(B, C, ncol = 2)
DE <- ggarrange(D, E, ncol = 2)
FG <- ggarrange(F, G, ncol = 2)
HI <- ggarrange(H, I, ncol = 2)
Marg_plots <- ggarrange(BC, DE, FG, HI, ncol = 1)
StimRespPlot <- ggarrange (COEFPLOT, Marg_plots, ncol = 2, widths = c(3,4))
StimRespPlot2 <- ggarrange (StimRespPlot, legend, nrow = 2, heights = c(8,1))

#ggsave("Fig3.pdf", StimRespPlot2, width = 14, height = 14, dpi = 700,  bg = "white") 

#Try a different colour scheme
COEFPLOT <- plot_summs(GLMM_context1, GLMM_context2, GLMM_context3,
                       GLMM_demog1,
                       GLMMACExp_1, GLMMACExp_2, GLMMACExp_3, GLMMACExp_4, GLMMACExp_5, GLMMACExp_6,
                       GLMACAtt_1,
                       GLMM_contextP1, 
                       GLMM_demogP1, GLMM_demogP2, GLMM_demogP3, GLMM_demogP4,
                       GLMMACExpP_1, GLMMACExpP_2, GLMMACExpP_3,
                       GLMMACAttP_1,
                       GLM_context1,
                       GLMdemog_1,
                       GLMACAtt_1,
                       colors = c("#b40e38", "#b40e38", "#b40e38",
                                  "#b40e38",
                                  "#b40e38","#b40e38","#b40e38","#b40e38","#b40e38","#b40e38",
                                  "#b40e38",
                                  "#ffc425",
                                  "#ffc425","#ffc425","#ffc425","#ffc425",
                                  "#ffc425","#ffc425","#ffc425",
                                  "#ffc425",
                                  "#00aedb",
                                  "#00aedb",
                                  "#00aedb"),
                       point.size = 8,
                       point.shape = c(16,16,16,16, 16, 16, 16, 16, 16, 16, 16,
                                       17,17, 17, 17, 17, 17, 17,17,17,
                                       15, 15, 15),
                       coefs = c("Dist. Observer" = "DistObs",
                                 "Travelling" = "bear_activityTravelling",
                                 "Feeding" = "bear_activityFeeding",
                                 "Resting" = "bear_activityResting",
                                 "Location- Roadside" = "location_newRoadside",
                                 "Location- All Day" = "location_newAllDay",
                                 "Location- Day Use" = "location_newDiurnal",
                                 "Julian Date (linear)" = "JulDate",
                                 "Julian Date (quadratic)" = "I(JulDate^2)",
                                 "Cub(s) present (year)" = "cubpresent_yearY",
                                 "Cub(s) present (event)" = "cubpresentY",
                                 "Immature" = "AgeClassImmature",
                                 "Age (linear)" = "Age",
                                 "Age (quadratic)" = "I(Age^2)",
                                 "Female" = "SexFemale",
                                 "Prev. AC Complexity" = "PrevAcIntensity",
                                 "No. AC within day" = "day_sequence",
                                 "No. AC in last 7 days" = "count7N",
                                 "No. AC in last 14 days" = "count14N",
                                 "No. AC in last 60 days" = "count60N",
                                 "No. AC in last 120 days" = "count120N",
                                 "Total Tools" = "Total_Tools")) +
  theme(legend.position = "none",
        axis.title.x=element_blank(),
        axis.text.y = element_text(colour = "black", face = "plain", size = 12),
        axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        panel.border = element_rect(colour = "black", fill=NA, size=1)) + 
  ggtitle("A. Predictors of Departure without High-Intensity Stimuli") +
  geom_hline(yintercept = c(1.5, 7.5, 13.5), linetype = "dashed", color = "black", size = 1.5)

#Make marginal plots of specific effects:
#DATE: resistant and responsive
#AGE : resistant and responsive
#Pregv AC complexity (resistant + responsive)
#lATst 60 (resistant +responsive)
Bpreds <- ggpredict(GLMM_context2_unscaled, terms = "JulDate [all]")
B <- ggplot(Bpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Departure") +
  ggtitle("B. Effect of Julian Date on Probability of\n Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001)) +
  xlim(120,320)
B


Cpreds <- ggpredict(GLMM_contextP1_unscaled, terms = "JulDate [all]")
C <- ggplot(Cpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "Julian Date", y = "Predicted Probability of Departure") +
  ggtitle("C. Effect of Julian Date on Probability of\n Departure (Resistant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001)) +
  xlim(120,320)
C

Dpreds <- ggpredict(GLMM_demog1_unscaled, terms = "Age [all]")
D <- ggplot(Dpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "Age (years)", y = "Predicted Probability of Departure") +
  ggtitle("D. Effect of Age on Probability of\n  Departure (Respponsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001)) +
  xlim(0,30)
D

Epreds <- ggpredict(GLMM_demogP2_unscaled, terms = "Age [all]")
E <- ggplot(Epreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "Age (years)", y = "Predicted Probability of Departure") +
  ggtitle("E. Effect of Age on Probability of\n  Departure (Resistant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))  +
  xlim(0,25)
E

Fpreds <- ggpredict(GLMMACExp_1_unscaled, terms = "PrevAcIntensity [all]")
F <- ggplot(Fpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "Complexity of Previous AC Event", y = "Predicted Probability of Departure") +
  ggtitle("F. Effect of Complexity on Probability of\n Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001)) +
  xlim(0,5)
F

Gpreds <- ggpredict(GLMMACExp_1_unscaled, terms = "count60N [all]")
G <- ggplot(Gpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#b40e38", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#b40e38", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. AC events in last 60 Days", y = "Predicted Probability of Departure") +
  ggtitle("G. Effect of AC Exposure on Probability of\n Departure (Responsive Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001)) +
  xlim(0,70)
G

Hpreds <- ggpredict(GLMMACExpP_1_unscaled, terms = "count60N [all]")
H <- ggplot(Hpreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. AC events in last 60 Days", y = "Predicted Probability of Departure") +
  ggtitle("H. Effect of AC Exposure on Probability of\n Departure (Resistant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
H

Ipreds <- ggpredict(GLMMACAttP_1_unscaled, terms = "Total_Tools[0:10 by=0.1]")
I <- ggplot(Ipreds, aes(x = x, y = predicted)) +
  geom_line(color = "#ffc425", size = 2) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "#ffc425", alpha = 0.2) +
  theme_classic() +
  labs(x = "No. Tools Used", y = "Predicted Probability of Departure") +
  ggtitle("I. Effect of Tools Used on Probability of\n Departure (Resistant Bears)") + 
  scale_y_continuous(labels = scales::label_number(accuracy = 0.001))
I

#Get a legend
LegPlot <- plot_summs(GLMMACAtt_1, GLMMACAtt_1, GLMMACAtt_1,
                      colors = c("#b40e38", "#ffc425", "#00aedb"),
                      point.size = 8,
                      point.shape = c(16,17,15),
                      model.names = c("AC-Responsive Bears",
                                      "AC-Resistant Bears",
                                      "Unidentified Bears")) +
  theme(axis.title.x=element_blank(),
        axis.text.y = element_text(colour = "black", face = "plain", size = 12),
        legend.text = element_text(colour = "black", face = "plain", size = 12),
        legend.background = element_rect(color = "black", fill = "transparent"),
        legend.title = element_blank(),
        axis.text.x = element_text(colour = "black", face = "plain", size = 12),
        panel.border = element_rect(colour = "black", fill=NA, size=1)) + 
  ggtitle("A. Predictors of Arrival Response") +
  geom_hline(yintercept = c(1.5, 4.5), linetype = "dashed", color = "black", size = 1.5) + 
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 1, byrow = TRUE),
         shape = guide_legend(nrow = 1, byrow = TRUE))
legend <- get_legend(LegPlot)

#Make a combined plot:
BC <- ggarrange(B, C, ncol = 2)
DE <- ggarrange(D, E, ncol = 2)
FG <- ggarrange(F, G, ncol = 2)
HI <- ggarrange(H, I, ncol = 2)
Marg_plots <- ggarrange(BC, DE, FG, HI, ncol = 1)
StimRespPlot <- ggarrange (COEFPLOT, Marg_plots, ncol = 2, widths = c(3,4))
StimRespPlot2 <- ggarrange (StimRespPlot, legend, nrow = 2, heights = c(8,1))

#ggsave("Fig3_August_colour_option2.png", StimRespPlot2, width = 14, height = 14, dpi = 700,  bg = "white") 


rm(list = setdiff(ls(), "Data"))

#Summarise no tools-----------------------------------------
Data$Total_Tools[is.na(Data$Total_Tools)] <- 0


sum(Data$Total_Tools) #18792
mean(Data$Total_Tools) #2.184862
sd(Data$Total_Tools) #0.9323681

sum(Data$Sum_Noise) #9120
sum(Data$Sum_Approach) #4826
sum(Data$Sum_NC_Projectile) #2700
sum(Data$Sum_Con_Projectile) #1329
sum(Data$Sum_Pursuit) #813

