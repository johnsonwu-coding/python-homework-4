#Homewrok 4 instruction 3 
library(tidyverse)
#read in the 3 csv files 
population=read_csv("C:/sqlite/county_pop_arcos.csv", col_types=cols(countyfips=col_character()))
annual=read_csv("C:/sqlite/county_annual.csv", col_types=cols(countyfips=col_character()))
land=read_csv("C:/sqlite/land_area.csv", col_types=cols(STCOU=col_character()))
# col_types=cols(countyfips=col_character()) keeps the countyfip column in their string fromat to keep leading zero
population=population %>% select(-1)
# %>% passes population to the function select(), -1 means remove the first column
annual=annual %>% select(-1)
head(population)
#Repair the Montgomery County code, then remove remaining missing IDs
montgomery=which(annual$BUYER_STATE=="AR" & annual$BUYER_COUNTY=="MONTGOMERY")
annual$countyfips[montgomery]='05097'
annual=annual %>% filter(!is.na(BUYER_COUNTY), !is.na(countyfips))
#select the only neede land columns and rename STCOU to countyfips
land_area=land %>% select(Areaname, countyfips=STCOU, LND110210D)
county_info=left_join(population, land_area, by="countyfips")
county_info$density=county_info$population / county_info$LND110210D
#creating filtering rural or urban by density and population column, and also create the pills and pills_per_capita columns
county_info$rural_urban=case_when(county_info$density>=500 ~ "Urban", county_info$density<500 | county_info$population<2500 ~ "Rural")
join_keys=c("countyfips","year","BUYER_COUNTY","BUYER_STATE")
opioid=left_join(annual, county_info, by=join_keys)
opioid=opioid %>% filter(!is.na(STATE))
#organize opioid using groupby
opioid$pills_millions=opioid$DOSAGE_UNIT/1000000
opioid$pills_per_capita=opioid$DOSAGE_UNIT / opioid$population
print(nrow(opioid))
#check the number of rows to know if the modification above is successful 
yearly=opioid %>% group_by(year, rural_urban) %>% summarize(pills_millions=mean(pills_millions), pills_per_capita=mean(pills_per_capita), .groups="drop")
#organize opioid using groupby year and rural_urban and average the pills and pills per capita 
print(yearly, n=18)
#check if the groupby function and average function is operated successfully
raw_plot=ggplot(data=yearly, aes(x=year, y=pills_millions, color=rural_urban))+geom_point()+labs(x="Years", y="Mean pills shipped per county (millions)", color="County type")
per_capita_plot=ggplot(data=yearly, aes(x=year, y=pills_per_capita, color=rural_urban))+geom_point()+labs(x="Years", y="Mean county pills shipped per person", color="County type")
#the 2 code lines above draw the 2 plots
#geom_point() indicate it is a scattered point plot 
#labs() accounts for design of axis 
ggsave("opioid_R_raw.png", raw_plot, width=7, height=4)
ggsave("opioid_R_per_capita.png", per_capita_plot, width=7, height=4)
#ggsave help you save the file 