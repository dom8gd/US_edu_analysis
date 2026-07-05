#EDA
library(dplyr)
library(ggplot2)


districtcost <- read_csv("DistrictCostDatabase_2025.csv")
districtcost <- na.omit(districtcost[,1:15])
stateindic <- read_csv("StateIndicatorsDatabase_2025.csv")
stateindic <- na.omit(stateindic)

## regions
# northeast
northeast <- stateindic %>% filter(region4 == "Northeast")
northeastdem <- districtcost %>% filter(stabbr =="CT" |
                                          stabbr == "ME" |
                                          stabbr == "MA" | 
                                          stabbr == "NH" | 
                                          stabbr == "NJ" | 
                                          stabbr == "NY" | 
                                          stabbr == "PA" | 
                                          stabbr == "RI" | 
                                          stabbr == "VT")


# south - North Carolina, Georgia, Florida
south <- stateindic %>% filter(region4 == "South")
southdem <- districtcost %>% filter(stabbr =="AL" |
                                      stabbr == "AR" |
                                      stabbr == "DE" | 
                                      stabbr == "DC" | 
                                      stabbr == "FL" | 
                                      stabbr == "GA" | 
                                      stabbr == "KY" | 
                                      stabbr == "LA" | 
                                      stabbr == "MD" |
                                      stabbr == "MS" |
                                      stabbr == "NC" |
                                      stabbr == "OK" |
                                      stabbr == "SC" |
                                      stabbr == "TN" |
                                      stabbr == "TX" |
                                      stabbr == "VA" |
                                      stabbr == "WV")

# mid-west
midwest <- stateindic %>% filter(region4 == "Midwest")
midwestdem <- districtcost %>% filter(stabbr =="IL" |
                                        stabbr == "IN" |
                                        stabbr == "IA" | 
                                        stabbr == "KS" | 
                                        stabbr == "MI" | 
                                        stabbr == "MN" | 
                                        stabbr == "MO" | 
                                        stabbr == "NE" | 
                                        stabbr == "ND" |
                                        stabbr == "OH" |
                                        stabbr == "SD" |
                                        stabbr == "WI" )


# west
west <- stateindic %>% filter(region4 == "West")
westdem <- districtcost %>% filter(stabbr =="AK" |
                                     stabbr == "AZ" |
                                     stabbr == "CA" | 
                                     stabbr == "CO" | 
                                     stabbr == "HI" | 
                                     stabbr == "ID" | 
                                     stabbr == "MT" | 
                                     stabbr == "NV" | 
                                     stabbr == "NM" |
                                     stabbr == "OR" |
                                     stabbr == "UT" |
                                     stabbr == "WA" |
                                     stabbr == "WY")


# distribution of response variables
ggplot(districtcost)+
  aes(x=ppcstot)+
  geom_density()+ geom_vline(xintercept=mean(districtcost$ppcstot),
                             colour="red",linetype="longdash")+
  labs(title = "Actual Spending", x = "Spending per Student")


ggplot(stateindic)+
  aes(x=necm_ppcstot_state)+
  geom_density()+ geom_vline(xintercept=mean(stateindic$necm_ppcstot_state),
                             colour="red",linetype="longdash")+
  labs(title = "Adequate Spending", x = "Actual District Spending")


ggplot(
  data=westdem, aes(fundinggap, black))+
  geom_point()+
  labs(title = "West")

ggplot(
  data=westdem, aes(fundinggap, hisp))+
  geom_point()+
  labs(title = "West")

ggplot(
  data=midwestdem, aes(fundinggap, black))+
  geom_point()+
  labs(title = "Midwest")

ggplot(
  data=midwestdem, aes(fundinggap, hisp))+
  geom_point()+
  labs(title = "Midwest")

ggplot(
  data=southdem, aes(fundinggap, black))+
  geom_point()+
  labs(title = "South")

ggplot(
  data=southdem, aes(fundinggap, hisp))+
  geom_point()+
  labs(title = "South")


ggplot(
  data=northeastdem, aes(fundinggap, black))+
  geom_point()+
  labs(title = "Northeast")

ggplot(
  data=northeastdem, aes(fundinggap, hisp))+
  geom_point()+
  labs(title = "Northeast")


