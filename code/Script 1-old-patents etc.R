library(here)
library(dplyr)
library(data.table)
library(readr)
library(readxl)
library(gghighlight)
library(plotly)
library(tidyverse)
library(gghighlight)


#open PNRR data
PNRR_data <- read.csv(file= here("data/merged dataset right encoding.csv.gz"))
PNRR_data <- as.data.table(PNRR_data)

#open patents data

patents_data <- read.csv(file = here("data/Patents by Province.csv"), sep = ";")

# #open n_students data
# stud_uni <- read.csv(file = here("data/DCIS_ISCRITTI_COM_A_08052024112813621.csv"))
# stud_grouped <- stud_uni%>%
#   group_by(Territorio) %>%
#   summarise(n_students =sum(Value)) %>%
#   select(Provincia=Territorio, n_students)
# stud_grouped$Provincia <- toupper(stud_grouped$Provincia)
# stud_grouped <- as.data.table(stud_grouped)

#open territorial data
#terr_data <- read.csv(file = here("data/aggregati territoirali 2020-23.csv"))
#terr_data$Territorio <- toupper(terr_data$Territorio)
#terr_data <- as.data.table(terr_data)
#colnames(terr_data)[colnames(terr_data)=="Territorio"] <- "Provincia"

#terr_data <- terr_data %>%
 # pivot_wider(id_cols = Provincia,
  #  names_from =Tipo.aggregato,
   #           values_from = Value,
   # values_fn =function(x) mean(x, na.rm = TRUE))
#


#open data on pop
pop_prov<- read.csv(file=here("data/DCIS_POPRES1_08052024114642908.csv"))
Pop_grouped <- pop_prov %>%
  filter(Sesso=="totale", Età=="totale") %>%
  group_by(Territorio)%>%
  select(Provincia=Territorio, pop=Value)%>%
  unique()
Pop_grouped$Provincia <- toupper(Pop_grouped$Provincia)
Pop_grouped <- as.data.table(Pop_grouped)

# open data on added value pc by Prov.
added_value0 <- read.csv(file = here("data/added value per capita 2021(csv).csv"))
# added_value <- added_value0 %>%
#   select(Provincia=Territorio, ad_Value=Value) %>%
#   mutate(Provincia=toupper(Provincia))
# added_value <- as.data.table(added_value)

#3 rows for valle d'aosta, keep the one that is most recent one (column "Edizione")
added_value0 <- added_value0%>%
  filter(!ITTER107=="ITC2")
added_value <- added_value0 %>%
  select(Provincia=Territorio, ad_Value=Value) %>%
  mutate(Provincia=toupper(Provincia))
added_value <- as.data.table(added_value)


#how much money to each province?

by_province_PNRR <- PNRR_data %>%
  group_by(Descrizione.Provincia) %>%
  mutate(Finanziamento.PNRR=sum(Finanziamento.Totale)) %>%
  select(Descrizione.Provincia, Descrizione.Regione, Finanziamento.PNRR) %>%
  unique()


colnames(by_province_PNRR)[colnames(by_province_PNRR) == 'Descrizione.Provincia'] <- 'Provincia'
colnames(by_province_PNRR)[colnames(by_province_PNRR) == 'Descrizione.Regione'] <- 'Regione'

by_province_PNRR <- as.data.table(by_province_PNRR)

#how much money to each region?

by_region_PNRR <- PNRR_data %>%
  group_by(Descrizione.Regione) %>%
  summarise(Finanziamento.PNRR=sum(Finanziamento.Totale))

by_region_PNRR <- as.data.table(by_region_PNRR)


#tidy patents data

patents_data$Provincia <- toupper(patents_data$Provincia)
patents_data$Provincia

#filter 2014-2024
patents_data_14_24 <- patents_data %>%
  filter(anno.deposito %in% c(2014:2024)) %>%
  group_by(Provincia) %>%
  summarise(n_patents=sum(quantita))
patents_data_14_24 <- as.data.table(patents_data_14_24)


#merge with Province as ID

#check ID mismatch
setdiff(by_province_PNRR$Provincia, patents_data_14_24$Provincia)
setdiff(patents_data_14_24$Provincia, by_province_PNRR$Provincia)
#change FORLI'-Cesena
patents_data_14_24[36,1] <- "FORLI'-CESENA"
patents_data_14_24[36,1]
by_province_PNRR[Provincia %like% "FORL"]

#merge again
patents_PNRR <- by_province_PNRR[, n_patents := patents_data_14_24[.SD, on = c("Provincia"), x.n_patents]]
unique(patents_data$Provincia)
patents_PNRR[is.na(n_patents) & !(Provincia %like% "TUTTE LE PROVINCE"|
                                   Provincia=="AMBITO NAZIONALE"), Provincia]

#NA in valle d'aosta, there is no data there about patents; remove NAs relative to values of Provincia that are not actually provinces

patents_PNRR <- patents_PNRR[!(Provincia %like% "TUTTE LE PROVINCE"|
                                                    Provincia=="AMBITO NAZIONALE")]
patents_PNRR

patents_PNRR[is.na(n_patents), Provincia]

#fix messy provinces

#CARBONIA IGLESIAS and MEDIO CAMPIDANO are now part of the province of SUD SARDEGNA, sum the relative data to SUD SARDEGNA

# patents_PNRR[Provincia=="MEDIO CAMPIDANO" | Provincia=="CARBONIA-IGLESIAS", .(sum(Finanziamento.PNRR), sum(n_patents))] #=1630033 =25
# patents_PNRR[Provincia=="SUD SARDEGNA", Finanziamento.PNRR]
# patents_PNRR[Provincia=="SUD SARDEGNA", Finanziamento.PNRR:=Finanziamento.PNRR+1630033]
# patents_PNRR[Provincia=="SUD SARDEGNA", Finanziamento.PNRR]
# 
# patents_PNRR[Provincia=="SUD SARDEGNA", n_patents:=n_patents+25]
# 
# patents_PNRR <- patents_PNRR[!(Provincia=="MEDIO CAMPIDANO" | Provincia=="CARBONIA-IGLESIAS")]
# 
# ##OGLIASTRA is now a comune of the province of NUORO, sum the relative data to NUORO
# 
# # patents_PNRR[Provincia=="NUORO", Finanziamento.PNRR:=Finanziamento.PNRR+
# #                patents_PNRR[Provincia=="OGLIASTRA", Finanziamento.PNRR]]
# # 
# # patents_PNRR[Provincia=="NUORO", n_patents:=n_patents+
# #                patents_PNRR[Provincia=="OGLIASTRA", n_patents]]
# patents_PNRR[Provincia=="NUORO", n_patents]
# 
# patents_PNRR <- patents_PNRR[!Provincia=="OGLIASTRA"]
# 
# ##OLBIA TEMPIO now part of the province of SASSARI, sum relative data to SASSARI
# patents_PNRR[Provincia=="SASSARI", Finanziamento.PNRR:=Finanziamento.PNRR+
#                patents_PNRR[Provincia=="OLBIA-TEMPIO", Finanziamento.PNRR]]
# 
# patents_PNRR[Provincia=="SASSARI", n_patents:=n_patents+
#                patents_PNRR[Provincia=="OLBIA-TEMPIO", n_patents]]
# patents_PNRR[Provincia=="SASSARI", n_patents]
# 
# patents_PNRR <- patents_PNRR[!Provincia=="OLBIA-TEMPIO"]
# 
# 
# #merge with n_students
# #patents_PNRR_stud <- patents_PNRR[, n_students := stud_grouped[.SD, on = c("Provincia"), x.n_students]]
#mismatch
#"VERBANO-CUSIO-OSSOLA"  "VIBO VALENTIA"        
#3] "SUD SARDEGNA"          "FORLI'-CESENA"        
#[5] "BARLETTA-ANDRIA-TRANI" "BELLUNO"              
#[7] "PESARO E URBINO"       "MONZA E DELLA BRIANZA"
#[9] "MASSA-CARRARA"         "OLBIAdata:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAACgAAAAkCAYAAAD7PHgWAAAA00lEQVR42mNgGAWjYBQMUxAauorZLL452TyhZQUtMMhs47QGLrIdaJ7QmtSyeP+5fTc//N98+e1/agGQWSvOvPqfNGHnRbO4lnjyHRjfvHzvzff/Zx5+/r9x60OqORBkFgg3bHnw1yy+ZQkFIdiyAuRbmIHUdiAIg+wYdeCoA0cdOOrAUQdSyYG0wKMOHHUgOQ6kNGOMOhCXpaMOHHXgiHTgSmDva9A6ENRvTejfcYFWDkzs33kBZAfZDvTMncQO6huDup+06rhbhvZxjg6RjILBDgAZYqbbTdtPRgAAAABJRU5ErkJggg==-TEMPIO"         
#[11] "OGLIASTRA"             "MEDIO CAMPIDANO"      
#[13] "CARBONIA-IGLESIAS"   

#merge w/ pop

#fix (complicated situations in sardegna on provinces)
Pop_grouped[Provincia=="BOLZANO / BOZEN", Provincia:="BOLZANO/BOZEN"]
Pop_grouped[Provincia=="FORLÌ-CESENA", Provincia:="FORLI'-CESENA"]
Pop_grouped[Provincia=="VALLE D'AOSTA / VALLÉE D'AOSTE", Provincia:="VALLE D'AOSTA/VALLÉE D'AOSTE"]

patents_PNRR[, pop := Pop_grouped[.SD, on = c("Provincia"), x.pop]]
patents_PNRR[is.na(patents_PNRR$pop), Provincia]

#funding pro capite by province
patents_PNRR <- patents_PNRR %>%
  mutate(fin.PNRR.pc = Finanziamento.PNRR/pop)

cor.test(patents_PNRR$fin.PNRR.pc, patents_PNRR$n_patents)
#no correlation at the general level pro capite

library(DT)
datatable(patents_PNRR)
###among the top 10 provinces (pro capite) 7 are from the south


#fin pro capite by region
patents_PNRR_reg <- patents_PNRR %>%
  group_by(Regione) %>%
  reframe(pop_reg=sum(pop),
            fin_reg=sum(Finanziamento.PNRR),
            fin_pc_reg=fin_reg/pop_reg,
          patents_reg=sum(n_patents))
patents_PNRR_reg


# open GDP_PC (2021)
GDP_PC <- readxl::read_xlsx("data/GDP per capita by province.xlsx", sheet = "Sheet 1")
head(GDP_PC)
GDP_PC2 <- GDP_PC[-c(1:9),c(1,2)]
GDP_PC2$...2 <- as.numeric(GDP_PC2$...2)
GDP_PC2$...2
colnames(GDP_PC2)<-c("Provincia", "gdp_pc")
GDP_PC2$Provincia <- toupper(GDP_PC2$Provincia)
GDP_PC2 <- as.data.table(GDP_PC2)

# merge GDP_PC2 w/ patents pnrr

GDP_PC2[Provincia=="REGGIO NELL’EMILIA", Provincia:="REGGIO NELL'EMILIA"]
GDP_PC2[Provincia=="BOLZANO-BOZEN", Provincia:="BOLZANO/BOZEN"]
GDP_PC2[Provincia=="L’AQUILA", Provincia:="L'AQUILA"]
GDP_PC2[Provincia=="VALLE D’AOSTA/VALLÉE D’AOSTE", Provincia:="VALLE D'AOSTA/VALLÉE D'AOSTE"]
GDP_PC2[Provincia=="FORLÌ-CESENA", Provincia:="FORLI'-CESENA"]
GDP_PC2[Provincia=="REGGIO CALABRIA", Provincia:="REGGIO DI CALABRIA"]

patents_PNRR[, gdp_pc :=GDP_PC2[.SD, on=c("Provincia"), x.gdp_pc]]
patents_PNRR[is.na(gdp_pc), Provincia]

datatable(patents_PNRR)

# incidence of gdp on funding

patents_PNRR <- patents_PNRR %>%
  mutate(inc=fin.PNRR.pc/gdp_pc)

#merge w/added value

# patents_PNRR[,add_value:=added_value[.SD, on="Provincia", x.ad_Value]]
# patents_PNRR[is.na(patents_PNRR$add_value), Provincia]
# setdiff(patents_PNRR$Provincia, added_value$Provincia)
# "VALLE D'AOSTA/VALLÉE D'AOSTE"
# "BOLZANO/BOZEN"               
# "FORLI'-CESENA" 
added_value[Provincia=="BOLZANO / BOZEN", Provincia:="BOLZANO/BOZEN"]
added_value[Provincia=="FORLÌ-CESENA", Provincia:="FORLI'-CESENA"]
added_value[Provincia=="VALLE D'AOSTA / VALLÉE D'AOSTE", Provincia:="VALLE D'AOSTA/VALLÉE D'AOSTE"]
patents_PNRR[,add_value:=added_value[.SD, on="Provincia", x.ad_Value]]


#correlations w/GDP and added value per capita
cor.test(patents_PNRR$Finanziamento.PNRR, patents_PNRR$gdp_pc) 
cor.test(patents_PNRR$fin.PNRR.pc, patents_PNRR$add_value)
#no correlation at national level

#let's facet regionally to find the correlation
no_outliers<- patents_PNRR %>%
  filter(!Provincia %in% outliers_prov$Provincia)

no_outliers %>% #no outliers to see better
  ggplot(aes(x=gdp_pc, y=fin.PNRR.pc))+
  geom_point()+
  facet_wrap(vars(Regione))+
  geom_smooth(method = "lm", se=F)
# by looking at it:
# Toscana
# Campania
# Friuli
# Abruzzo
# Marche
# Puglia
Puglia <- no_outliers %>%
  filter(Regione =="PUGLIA")
cor.test(Puglia$gdp_pc, Puglia$fin.PNRR.pc)

TC_prov <- patents_PNRR %>%
  filter(Regione=="TOSCANA")
cor.test(TC_prov$fin.PNRR.pc, TC_prov$gdp_pc)
#p value not okay , same for the other potential correlations, 
# it looks like the funding is not correlated with these indicators...

no_outliers %>%
  ggplot(aes(x=, y=fin.PNRR.pc))+
  geom_point()+
  # facet_wrap(vars(Regione))+
  geom_smooth(method = "lm", se=F)






# distribution of funding pro capite

#histogram
patents_PNRR %>%
  ggplot(aes(x=fin.PNRR.pc, colour = Provincia))+
  geom_histogram(bins = 70, binwidth = 200, width=0.1)+
  scale_y_continuous(breaks= seq(0,12,1),
                     labels = c(0:12))+
  scale_x_continuous(breaks = seq(0,17000, 1000),
                     labels = seq(0,17000, 1000))+
  theme(legend.position = "none")

#boxplot
patents_PNRR %>%
  ggplot(aes(x=fin.PNRR.pc)) +
  geom_boxplot()
  facet_wrap(vars(patents_PNRR$Regione))

#identify ouliers
# Calculate the IQR for mpg
Q1 <- quantile(patents_PNRR$fin.PNRR.pc, 0.25)
Q3 <- quantile(patents_PNRR$fin.PNRR.pc, 0.75)
IQR <- Q3 - Q1

# Define the upper and lower bounds for outliers
upper_bound <- Q3 + 1.5 * IQR
lower_bound <- Q1 - 1.5 * IQR

# Identify outliers
outliers <- 
  patents_PNRR$fin.PNRR.pc[patents_PNRR$fin.PNRR.pc > upper_bound | 
                                       patents_PNRR$fin.PNRR.pc < lower_bound]

# Print the outliers
outliers_prov <- patents_PNRR[fin.PNRR.pc %in% outliers]
outliers_prov <- outliers_prov %>%
  arrange(-fin.PNRR.pc)
outliers_prov

# why they are outliers? what's going on?

# are they outliers also at a regional level?
patents_PNRR %>%
  ggplot(aes(x=fin.PNRR.pc)) +
  geom_histogram()+
facet_wrap(vars(patents_PNRR$Regione))
# # INTERESTING INSIGHTS
# # - The two provinces of Basilicata are outliers at the national level
# #   while obtaining almost the same finding pro capite
# 
# # - Lecce is a massive outlier (15k) in also in Puglia, all the other prov in puglia get funding per capita
# #   2K-5K
# 
# #  - Chieti, eventhough is not an outlier at regional level, it 
# #    it gets 6591 per capita, roughly 1600 more than l'Aquila, the second in the region, 
# #    the range (excluding Chieti) is 1500-4000
# 
# #  - Benevento is also an outlier at regional level (7500 vs the range excluding benevento 2000-2900)
# 
# #  - Torino is also an outlier at regional level (11000 vs the range excluding Torino 880-4200)
# 
# #  - Compobasso in Molise is an outlier, 13k vs 3k of Isernia

# what is happening in the outliers provinces?
Lecce_proj<- PNRR_data %>%
  filter(Descrizione.Provincia=="LECCE") %>%
  select(-colnames(PNRR_data)[colnames(PNRR_data) %like% "CUP"]) %>%
  mutate(tot_all=sum(Finanziamento.Totale))%>%
  group_by(Descrizione.Misura) %>%
  mutate(tot_misura=sum(Finanziamento.Totale))%>%
  mutate(perc=round(100*tot_misura/tot_all, digits = 2))%>%
  select(Descrizione.Misura, tot_misura, perc) %>%
  unique() %>%
  arrange(-perc)
Lecce_proj
# Lecce uses 90% of its fund for a project related to the empowering of railway
#system and public transportation in general (10.701.352.587 euro)


#########################################################################

library(ggplot2)
##ranking provinces by number of patents
patents_PNRR %>%
  ggplot(aes(x=reorder(Provincia, n_patents), y=n_patents))+
  coord_flip() +
  geom_col() +
  theme(axis.text.y = element_text(size = 4))

#ranking provinces by total funding
patents_PNRR %>%
  ggplot(aes(x=reorder(Provincia, Finanziamento.PNRR), 
             y=Finanziamento.PNRR))+
  coord_flip() +
  geom_col(fill= "blue", alpha=0.5) +
  theme(axis.text.y = element_text(size = 4))

#ranking regions by number of patents
patents_PNRR %>%
  group_by(Regione) %>%
  summarise(tot_patents=sum(n_patents)) %>%
  arrange(-tot_patents) %>%
  ggplot(aes(x=reorder(Regione, tot_patents), y=tot_patents))+
  coord_flip() +
  geom_col() +
  theme(axis.text.y = element_text(size = 4)) +
  geom_hline(yintercept = 24275.26)
  
  mean(reg_pat_rank$tot)
  
#ranking regions on number of students
  

#ranking regions by total funding
patents_PNRR %>%
  ggplot(aes(x=reorder(Regione, Finanziamento.PNRR), 
             y=Finanziamento.PNRR))+
  coord_flip() +
  geom_col(fill= "blue", alpha=0.5) +
  theme(axis.text.y = element_text(size = 4))


scatterplot1 <- patents_PNRR %>%
  ggplot(aes(x=Finanziamento.PNRR, y=n_patents))+
  geom_smooth(method = "loess",color= "salmon") +
  geom_point(size=3, position = position_jitter(), color="salmon", alpha=0.5)+
  theme_classic()
  ylab("Log of the number of patents by province") +
  xlab("Log of total PNRR funding by province") +
  annotate("text", label="PCC = 0.6341772\np-value = 1.026e-13", 
           x=7,y=4) +
  theme(legend.position = "none")

scatterplot1

ggsave("plots/Scatterplot1.png",
       dpi = 600,
       height = 10,
       width = 15, 
       units = "cm")



#faceting by region, most innovative regions 
patents_PNRR %>%
  filter(Regione %in% c( "LOMBARDIA", "LAZIO","PIEMONTE","VENETO", "EMILIA-ROMAGNA")) %>%
  ggplot(aes(x=log(Finanziamento.PNRR), y=log(n_patents)))+
  geom_smooth(method = "lm") +
  geom_point(position = position_jitter(), alpha=0.5)+
  facet_wrap(vars(Regione))+
  theme_classic()
  
#cor tests
  
ER_prov <- patents_PNRR %>%
  filter(Regione=="EMILIA-ROMAGNA")
cor.test(ER_prov$Finanziamento.PNRR, ER_prov$n_patents)
#pcc=0.8604766 , p-value=0.002907

LZ_prov <- patents_PNRR %>%
  filter(Regione=="LAZIO")
cor.test(LZ_prov$Finanziamento.PNRR, LZ_prov$n_patents)
#pcc=0.9998443 , p-value=2.332e-06

VE_PROV2 <- patents_PNRR %>%
  filter(Regione=="VENETO")
cor.test(VE_PROV2$Finanziamento.PNRR, VE_PROV2$n_patents)
#pcc=0.8847301 , p-value=0.008135

PM_prov <- patents_PNRR %>%
  filter(Regione=="PIEMONTE")
cor.test(PM_prov$Finanziamento.PNRR, PM_prov$n_patents)
#pcc=0.9827233 , p-value=1.273e-05

LM_prov <- patents_PNRR %>%
  filter(Regione=="LOMBARDIA")
cor.test(LM_prov$Finanziamento.PNRR, LM_prov$n_patents)
#pcc=0.8226583 , p-value=0.001017

##correlation is stronger among provinces of 5 top regions for innovation.

#correlation w

#density plot
patents_PNRR %>%
  ggplot(aes(x=log10(Finanziamento.PNRR))) +
  geom_density(color="blue", fill="blue", alpha=0.5) +
  geom_density(aes(x=log10(n_patents)), color="salmon", fill= "salmon", alpha=0.5)

patents_PNRR %>%
  ggplot(aes(x=log10(n_patents))) +
  geom_density()

#hp_provinces
hp_provinces <- patents_PNRR %>%
  filter(log10(Finanziamento.PNRR)>8)
cor.test(hp_provinces$Finanziamento.PNRR, hp_provinces$n_patents)
hp_provinces %>%
  ggplot(aes(x=log10(Finanziamento.PNRR), y=log10(n_patents)))+
  geom_smooth(se=F)+
  geom_point(alpha=0.5, color="salmon")

#province veneto
PRov_venezia <- c("VENEZIA", "VICENZA", "VERONA", "PADOVA", "TREVISO",
                  "BELLUNO", "ROVIGO")
VE_prov <- patents_PNRR %>%
  filter(Provincia %in% PRov_venezia)
is.data.frame(VE_prov)

#evidenziate
scatterplot2 <-patents_PNRR %>%
ggplot(aes(x=log10(Finanziamento.PNRR), y=log10(n_patents)))+
  geom_point(size=2, position = position_jitter(), color="gray57", alpha=0.6)+
  geom_point(data = VE_prov,
    aes(x=log10(Finanziamento.PNRR), y=log10(n_patents), 
                 col=Provincia), size=2, alpha=0.6)+
  geom_smooth(method = "loess",color= "gray57", alpha=0.3, se=T)+
  theme_classic()+
  ylab("Log of the number of patents by province") +
  xlab("Log of total PNRR funding by province") +
  annotate("text", label="PCC = 0.6341772\np-value = 1.026e-13", 
           x=7,y=4) +
  theme(legend.position = "right", 
        legend.title = element_blank())

ggsave("plots/Scatterplot Prov VENETO.png",
       dpi = 600,
       height = 10,
       width = 15, 
       units = "cm")



scatterplot1_veneto <- VE_prov %>%
  ggplot(aes(x=log10(Finanziamento.PNRR), y=log10(n_patents), col=Provincia))+
  geom_point(size=3, alpha=0.7)+
  theme_classic() +
  geom_smooth(method = "glm", se=F, alpha=0.7, color= "grey")+
  ylab("Log of the number of patents by province") +
  xlab("Log of total PNRR funding by province") +
  annotate("text", label="PCC = 0.8847301 \np-value = 0.008135", 
           x=9.4,y=2.5) +
  theme(legend.position = "right")
scatterplot1_veneto

ggsave("plots/Scatterplot Veneto.png",
       dpi = 600,
       height = 10,
       width = 15, 
       units = "cm")

cor.test(VE_prov$Finanziamento.PNRR, VE_prov$n_patents)


#merge regional innovation index

colnames(ii_data)[colnames(ii_data) == 'Country'] <- 'Descrizione.Regione'

colnames(ii_data)[colnames(ii_data) == 'European Innovation Index'] <- 'Innovation.Index'

by_region_PNRR[, European.Innovation.Index:=ii_data[.SD, 
                                                    on=c("Descrizione.Regione"), 
                                                    x.Innovation.Index]]
cor.test(by_region_PNRR$Finanziamento.PNRR, by_region_PNRR$European.Innovation.Index)

gg <- by_region_PNRR %>%
  filter(!Descrizione.Regione %in% c("TRENTINO-ALTO ADIGE/SÜDTIROL - TUTTE LE PROVINCE",
                                   "PROVINCIA AUTONOMA BOLZANO/BOZEN",
                                   "PROVINCIA AUTONOMA BOLZANO/BOZEN"))
cor.test(by_region_PNRR$Finanziamento.PNRR, by_region_PNRR$European.Innovation.Index)
p<- by_region_PNRR %>%
  ggplot(aes(x=log10(Finanziamento.PNRR), 
             y=European.Innovation.Index, 
             col = Descrizione.Regione))+
  geom_point(alpha=0.8, size=3, shape=8) +
  theme_classic()+
  theme(legend.position = "none",
        panel.grid.major = element_line(colour = "grey",
                                        linetype = 1,
                                        linewidth = 0.1))+
  geom_text(aes(label=Descrizione.Regione), size=2.35, hjust=-0.1) +
  xlab("log10 PNRR funding by region")+
  ylab("European Innovation Index")
p

ggsave("plots/Innovation index and PNRR funding per region.png",
       width = 35,
       height = 11, 
       units = "cm")
ggplotly(p)

Abruzzo<- toupper(c("L'Aquila", "Teramo", "Pescara", "Chieti"))







