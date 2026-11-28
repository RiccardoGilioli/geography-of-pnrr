# load libraries
library(gghighlight)
library(plotly)
library(tidyverse)
library(gghighlight)
library(here)
library(data.table)
library(DT)
library(ggplot2)
library(purrr)
options(scipen = 999)
options("device" = "RStudioGD")

### data wrangling ####
# open PNRR data
PNRR_data <- read.csv(file= here("data/merged dataset right encoding.csv.gz"))
PNRR_data <- as.data.table(PNRR_data)

# PROBLEM: ambito nazionale and tutte le province.
# there are projects  in which the variable "Descrizione.Provincia" is 
# "AMBITO NAZIONALE" or "NAME OF THE REGION - TUTTE LE PROVINCE".
# "AMBITO NAZIONALE" projects are almost impossible to localize, 
# but "NAME OF THE REGION - TUTTE LE PROVINCE" (32%of total funding)
# can be dealt  with when considering the distribution of per capita funding
# in nuts 1 areas. I will divide this kind of funding among provinces of the region 
# in the analysis by province (further explanation in the relative portion of code)

tot_tutte_le_prov <- PNRR_data%>% filter(Descrizione.Provincia %like% "TUTTE LE") %>%
  summarise(tot=sum(Finanziamento.Totale))

tot_italy <- PNRR_data %>% summarise(sum(Finanziamento.Totale))
100*tot_tutte_le_prov/tot_italy

# Fix messy provinces in Sardegna

#CARBONIA IGLESIAS and MEDIO CAMPIDANO are now part of the province of SUD SARDEGNA

PNRR_data[Descrizione.Provincia=="MEDIO CAMPIDANO" | Descrizione.Provincia=="CARBONIA-IGLESIAS", 
          Descrizione.Provincia:="SUD SARDEGNA"]

##OGLIASTRA is now a comune of the province of NUORO, sum the relative data to NUORO
PNRR_data[Descrizione.Provincia=="OGLIASTRA", 
          Descrizione.Provincia:="NUORO"]

##OLBIA TEMPIO now part of the province of SASSARI, sum relative data to SASSARI
PNRR_data[Descrizione.Provincia=="OLBIA-TEMPIO", 
          Descrizione.Provincia:="SASSARI"]

# save modified dataset
# write.csv(PNRR_data, file = gzfile("data/merged dataset Sardegna fixed.csv.gz"))


# missioni and componenti
unique(PNRR_data$Descrizione.Componente)
unique(PNRR_data$Descrizione.Missione)
# note that in the datasets there are no projects under the missione "RecoverEU". 
# which is counted as one of missione by the offical website of PNRR, Italiadomani.

miss_comp <- PNRR_data %>%
  select(Descrizione.Missione, Descrizione.Componente) %>%
  group_by(Descrizione.Missione) %>%
  unique()%>%
  arrange(Descrizione.Missione)

# translate missioni in English
PNRR_data[Descrizione.Missione=="Inclusione e coesione", 
          Descrizione.Missione:="Inclusion and cohesion"]

PNRR_data[Descrizione.Missione=="Istruzione e ricerca", 
          Descrizione.Missione:="Education and research"]

PNRR_data[Descrizione.Missione=="Rivoluzione verde e transizione ecologica", 
          Descrizione.Missione:="Green revolution and ecologic transition"]

PNRR_data[Descrizione.Missione=="Salute", 
          Descrizione.Missione:="Healthcare"]

PNRR_data[Descrizione.Missione=="Digitalizzazione, innovazione, competitività e cultura", 
          Descrizione.Missione:="Digitalisation, innovation, competitiveness and culture"]

PNRR_data[Descrizione.Missione=="Infrastrutture per una mobilità sostenibile", 
          Descrizione.Missione:="Infrastructures for sustainable mobility"]
### how much money are located so far? the PNRR amounts at  euros 191.5 billion##
sum(PNRR_data$Finanziamento.Totale) #318.870.969.212 
#data not reliable because of projects that cover many territories repeating

### disribution of funding per capita among missioni by nuts 1. ####

# group by missioni and nuts1 (first group by regions)
missioni_reg <- PNRR_data %>%
  group_by(Descrizione.Missione,Descrizione.Regione)%>%
  summarise(tot_missione=sum(Finanziamento.Totale)) %>%
  as.data.table()
datatable(missioni_reg)

# add info on nuts 1 (groups of regions)
missioni_reg <- missioni_reg %>%
  mutate(nuts1=case_when(Descrizione.Regione %in% c("PIEMONTE", "LIGURIA", "LOMBARDIA", "VALLE D'AOSTA/VALLÉE D'AOSTE")
                         ~"NORD OVEST",
                         Descrizione.Regione %in% c("TRENTINO-ALTO ADIGE/SÜDTIROL", "VENETO", "FRIULI-VENEZIA GIULIA",
                                                    "EMILIA-ROMAGNA")
                         ~"NORD EST",
                         Descrizione.Regione %in% c("TOSCANA", "UMBRIA", "LAZIO", "MARCHE")
                         ~"CENTRO",
                         Descrizione.Regione %in% c("ABRUZZO", "MOLISE", "CAMPANIA", "PUGLIA", "BASILICATA", "CALABRIA")
                         ~"SUD",
                         Descrizione.Regione %in% c("SICILIA", "SARDEGNA")
                         ~"ISOLE"), .after = Descrizione.Regione)
# "AMBITO NAZIONALE" labeled as NA. Change NA to "AMBITO NAZIONALE"
missioni_reg[is.na(nuts1), nuts1:="AMBITO NAZIONALE"]

#add population to compute pro capite

pop_prov<- read.csv(file=here("data/DCIS_POPRES1_08052024114642908.csv"))
Pop_grouped0 <- pop_prov %>%
  filter(Sesso=="totale", Età=="totale") %>%
  group_by(Territorio)%>%
  select(Descrizione.Regione=Territorio, pop=Value)%>%
  unique() %>%
  as.data.table()
Pop_grouped0$Descrizione.Regione <- toupper(Pop_grouped0$Descrizione.Regione)
# fix id mismatch
setdiff(missioni_reg$Descrizione.Regione, Pop_grouped0$Descrizione.Regione)
Pop_grouped0[Descrizione.Regione=="VALLE D'AOSTA / VALLÉE D'AOSTE", Descrizione.Regione:="VALLE D'AOSTA/VALLÉE D'AOSTE"]
Pop_grouped0[Descrizione.Regione=="ITALIA", Descrizione.Regione:="AMBITO NAZIONALE"]
Pop_grouped0[Descrizione.Regione=="TRENTINO ALTO ADIGE / SÜDTIROL", Descrizione.Regione:="TRENTINO-ALTO ADIGE/SÜDTIROL"]
# merge
missioni_reg[, pop:=Pop_grouped0[.SD, on=c("Descrizione.Regione"),
                                 x.pop]]

# compute pro capite by nuts 1 and missioni

missioni_nuts1 <- missioni_reg %>%
  group_by(Descrizione.Missione, nuts1) %>%
  summarise(fin_m_PC = sum(tot_missione)/sum(pop)) %>%
  as.data.table()
datatable(missioni_nuts1)
unique(missioni_nuts1$nuts1)

#plot  total funding per capita by nuts1

#translate in english nuts1
missioni_nuts1[nuts1=="NORD EST", nuts1:="NORTH EAST"]
missioni_nuts1[nuts1=="NORD OVEST", nuts1:="NORTH WEST"]
missioni_nuts1[nuts1=="SUD", nuts1:="SOUTH"]
missioni_nuts1[nuts1=="CENTRO", nuts1:="CENTER"]
missioni_nuts1[nuts1=="ISOLE", nuts1:="ISLANDS"]

tot_nut1_PC <- missioni_nuts1 %>%
  group_by(nuts1)%>%
  summarise(tot=sum(fin_m_PC)) %>%
  arrange(-tot)%>%
  filter(!nuts1=="AMBITO NAZIONALE")

# SOUTH      6661
# NORTH WEST 5650
# ISLANDS    5341
# CENTER     4415
# NORTH EAST 3700
#more monwy in the south and in the north

tot_nut1_PC$nuts1 <- str_wrap(tot_nut1_PC$nuts1, width = 5)
  
ggplot(data = tot_nut1_PC,
    aes(x=reorder(nuts1, tot), y=tot))+
  geom_col(fill = "#E66100")+
  ylab(NULL)+
  xlab(NULL)+
  scale_y_continuous(limits = c(0,8000), 
                     expand = c(0,0))+
  geom_text(aes(label = paste(format(round(tot, digits = 0), big.mark=" "), "€")), vjust=-.5,
            family="noto",
            size = 4)+
  theme_minimal()+
  scale_x_discrete(labels=NULL)+
  theme(axis.ticks.length = unit(0, "mm"),
        axis.title = element_blank(),
        # axis.line.y.left = element_line(color = "black", linewidth = 2),
        axis.text.y = element_blank(),
        plot.title = element_text(size = 40, family = "rob"),
        panel.grid.major.x =element_blank(),
        plot.background = element_rect(color = my_background_facet, 
                                       fill = my_background_facet))+
  geom_text(aes(x=reorder(nuts1, tot),900, 
                label = reorder(nuts1, tot)),
            hjust = 0.5,
            nudge_x = 0,
            colour = "white",
            size = 3.5, family="rob")+
  geom_hline(yintercept = 0, color="black", linewidth=1)+
  theme(plot.caption = element_text(size=8, vjust = -2),
        plot.title = element_text(face = "bold",
                                  size = 15,
                                  family = "rob"))+
labs(title = "PNRR funding across Italy",
     subtitle = "Per capita values",
     caption = "Source: Italian Government webportal ItaliaDomani")

font_add_google("Noto Sans", "noto")
showtext.auto(enable = T)
showtext.opts(dpi=600)

ggsave("plots/barplot nuts1.png", dpi = 600, width = 10, height = 8, units = "cm")


# plot by missioni and nuts1

missioni_nuts1_plot <- missioni_nuts1 %>%
  mutate(label = paste(round(fin_m_PC,digits = 0), "€"),
         LabelPosition = ifelse(fin_m_PC > 2000, fin_m_PC - 600, fin_m_PC + 600), # Modifica la soglia come necessario
         LabelColor = ifelse(fin_m_PC > 2000, "white", "black")) %>%
  mutate(fill_color = ifelse(Descrizione.Missione == "Healthcare", "purple", "#E66100")) %>%
  mutate(nuts1 = factor(nuts1, levels = c("NORTH EAST","CENTER", "ISLANDS", "NORTH WEST", "SOUTH")))

library(stringr)
missioni_nuts1_plot$Descrizione.Missione <- str_wrap(missioni_nuts1_plot$Descrizione.Missione, width = 30)

# plot appearence
my_background_facet <- "#fffcfa"

my_theme <- theme(plot.title = element_text(color = "black", size = 20, face = "bold",
                                            hjust = 2.38, family="rob"),
                  plot.subtitle = element_text(size = 14, hjust = -0.2825),
                  axis.title = element_blank(),
                  axis.text.y = element_text(color="black", size = 12, family="rob_cond"),
                  strip.text.x = element_text(face = "bold"),
                  plot.background = element_rect(color = my_background_facet, 
                                                 fill = my_background_facet),
                  panel.grid.major.y = element_blank(),
                  legend.position = "none",
                  plot.caption = element_text(hjust = 1),
                  plot.title.position = "panel")

# A lot of money for the green transition, just a little for healthcare
# In very part of Italy the PNRR ivestment is healthcare is ridicoulsy small
my_labels <- labs(title = 'A lot of money for the green transition, just a little for healthcare',
                  subtitle = 'Per capita PNRR funding by mission and macroarea',
                  caption = 'Source: Italian Goverment webportal ItaliaDomani')
# plot
facet_missioni <- missioni_nuts1_plot %>%
  filter(!nuts1=="AMBITO NAZIONALE")%>%
  ggplot(aes(x=reorder(Descrizione.Missione,fin_m_PC) , y=fin_m_PC))+
  geom_col(aes(fill = fill_color),width = 0.7)+
  coord_flip(clip = "off")+
  facet_wrap(vars(nuts1), nrow = 1)+
  geom_segment(aes(y=0, yend=0, x=0.35, xend=Inf), color = "black") +
  geom_text(aes(label = label, y = LabelPosition, color = LabelColor), 
            size = 3.75)+
  scale_color_identity() +
  scale_fill_identity()+
  scale_y_continuous(expand = c(0,0),
                     limits = c(0,3600),
                     labels = NULL)+
  xlab(NULL)+
  ylab(NULL)+
  theme_minimal()+
  my_theme+
  my_labels
facet_missioni



ggsave(plot = facet_missioni,"plots/faceting nuts1 by missione.png", dpi = 600, 
       width = 25, height = 10, units = "cm")

library(showtext)
font_add_google("Montserrat", family = "mont")
theme_set(theme_minimal(base_family = "Montserrat", base_size = 10))
showtext_auto(enable = TRUE)

font_add_google("Roboto Condensed", family = "rob_cond")
font_add_google("Roboto", family = "rob")
showtext_auto(enable = TRUE)

showtext_opts(dpi=600)

font_add_google("Merriweather", family = "mr")
showtext_auto(enable = TRUE)
font.add.google("Gudea", family = "gud")

#percentages mission
datatable(missioni_nuts1)
perc_m<- missioni_nuts1%>%
  group_by(nuts1)%>%
  mutate(perc_missione=100*fin_m_PC/sum(fin_m_PC))
#53% infrastructure in the south
#46% infrastructure in the islands

#general situation mission
PNRR_data %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE")%>%
  group_by(Descrizione.Missione)%>%
  reframe(v=sum(Finanziamento.Totale))%>%
  arrange(-v)


### Group by missioni and regions (mission_reg from before) and correlation with hospital beds and innovation index ####

datatable(missioni_reg)

# compute pro capite by region

missioni_regions <- missioni_reg %>%
  group_by(Descrizione.Missione, Descrizione.Regione) %>%
  mutate(fin_m_PC=tot_missione/pop) %>%
  as.data.table()
datatable(missioni_regions)

# pro capite only by region

regions_all <- missioni_regions %>%
  group_by(Descrizione.Regione) %>%
  mutate(fin_PC=sum(fin_m_PC),
            fin_tot=sum(tot_missione)) %>%
  arrange(-fin_PC, -fin_tot) %>%
  as.data.table()
datatable(regions_all)

# distribution

regions_all %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  ggplot() +
  geom_histogram(aes(x=fin_PC), bins = 60)
  geom_density(aes(x=fin_PC)) 
# at regional level the distribution is right skewed: a lot of region get way less
# money than a small group of them.
  
 # plot it (barplot by regions)
  regions_all %>%
    filter(!Descrizione.Regione=="AMBITO NAZIONALE")%>%
    # filter(Descrizione.Missione=="Education and research")%>%
    ggplot() +
    geom_col(aes(x=reorder(Descrizione.Regione, fin_PC), y=fin_m_PC))+
    coord_flip()
  
unique(regions_all$Descrizione.Missione)

# corr with innovation index

ii_data <- read.csv(file = here("data/0-summary-innovation-ind 2.csv"), 
                    sep = ";",
                    row.names = NULL)
ii_data <-as.data.table(ii_data)
ii_data$Value <- as.numeric(gsub(",", ".", ii_data$Value))


#fix row names

ii_data$Country<- toupper(gsub("^IT([A-Z][0-9]) - ", "", ii_data$Country))
ii_data[Country=="IT - ITALY", Country:= "AMBITO NAZIONALE"]
print(ii_data$Country)

colnames(ii_data)[colnames(ii_data)=="Country"] <- "Descrizione.Regione"


# merge

regions_all_copy <- regions_all[, ii:= ii_data[.SD, on=c("Descrizione.Regione"), x.Value]]
datatable(regions_all_copy)



# look for correlations

mean(regions_all_copy$ii, na.rm = T) #94.4445
median(regions_all_copy$fin_PC) 

regions_all_copy %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  ggplot(aes(x=ii, y=fin_PC))+
  geom_point()+
  geom_smooth(method = "lm") +
  geom_vline(xintercept = 94.4445)+
  geom_hline(yintercept = 4734.29)+
  geom_text(aes(label=Descrizione.Regione), size=2) 

cor.test(regions_all_copy$fin_m_PC, regions_all_copy$ii) #moderate correlation

#moderate correlation

# t = -5.6648, df = 118, p-value = 0.0000001056
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   -0.5925259 -0.3087401
# sample estimates:
#   cor 
# -0.4623931 

# correlations by missione

regions_all_copyi <- regions_all_copy %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  filter(Descrizione.Missione=="Digitalisation, innovation, competitiveness and culture")
cor.test(regions_all_copyi$fin_m_PC, regions_all_copyi$ii) #weak correlation 
#  between innovation and pro capite dunding in innovation and dig.

regions_all_copy2 <- regions_all_copy %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  filter(Descrizione.Missione=="Education and research")
cor.test(regions_all_copy2$fin_m_PC, regions_all_copy2$ii) #no correlation 
# between innovation and pro capite funding in Education and research

regions_all_copy3 <- regions_all_copy %>%
filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  filter(Descrizione.Missione=="Inclusion and cohesion")
cor.test(regions_all_copy3$fin_m_PC, regions_all_copy3$ii) #no correlation 
# between innovation and pro capite funding in inclusion and cohesion

regions_all_copy4 <- regions_all_copy %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  filter(Descrizione.Missione=="Green revolution and ecologic transition")
cor.test(regions_all_copy4$fin_m_PC, regions_all_copy4$ii) #no correlation 
# between innovation and pro capite funding in Green revolution and ecologic transition

regions_all_copy5 <- regions_all_copy %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  filter(Descrizione.Missione=="Infrastructures for sustainable mobility") 
cor.test(regions_all_copy5$fin_m_PC, regions_all_copy5$ii) #moderate correlation 
# between innovation and pro capite funding in Infrastructures for sustainable mobility

regions_all_copy5 %>%
  ggplot(aes(x=ii, y=fin_m_PC))+
  geom_point(size=5, alpha=0.5)+
  geom_smooth(method="lm")
  # geom_text(aes(label = Descrizione.Regione), size=3)


regions_all_copy6 <- regions_all_copy %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  filter(Descrizione.Missione=="Healthcare") 
cor.test(regions_all_copy6$fin_m_PC, regions_all_copy6$ii) #no correlation 
# between innovation and pro capite funding in healthcare

regions_all_copy6 %>%
  ggplot(aes(x=ii, y=fin_m_PC))+
  geom_point(size=5, alpha=0.5)+
  geom_text(aes(label = Descrizione.Regione), size=3)

######  correlation with health data!!!!!!!!!!!!!!

# open health data (posti letto ogni mille abitanti)

health <- read.csv(file = here("data/health.csv"))
health <- health %>%
  filter(Area.di.specializzazione.clinica=="totale") %>%
  as.data.table()

health$Territorio <- toupper(health$Territorio)
setdiff(regions_all_copy$Descrizione.Regione, health$Territorio)


colnames(health)

health[Territorio=="VALLE D'AOSTA / VALLÉE D'AOSTE", Territorio:="VALLE D'AOSTA/VALLÉE D'AOSTE"]
health[Territorio=="TRENTINO ALTO ADIGE / SÜDTIROL", Territorio:="TRENTINO-ALTO ADIGE/SÜDTIROL"]

colnames(health)[colnames(health)=="Territorio"] <- 'Descrizione.Regione'

# merge
regions_all_copy_health <- regions_all_copy6[, hos_bed := health[.SD, on =c("Descrizione.Regione"), 
                                                                 x.Value]]
datatable(regions_all_copy_health)

cor.test(regions_all_copy_health$hos_bed, regions_all_copy_health$fin_m_PC) 
#no correlation btw hospital beds every 1000 inhabitants ans PNRR per capita in Healthcare

### Group by Provinces #####

PNRR_data2 <- read.csv(file= here("data/merged dataset Sardegna fixed.csv.gz"))
PNRR_data2 <- as.data.table(PNRR_data2)
PC_prov <- PNRR_data2 %>%
  group_by(Descrizione.Provincia) %>%
  mutate(tot=sum(Finanziamento.Totale)) %>%
  select(Descrizione.Provincia, Descrizione.Regione, tot) %>%
  distinct()

# Function to divide the funding of the projects that cover all the provinces of
# a region equally between its provinces. It is very unlikely that funding
# in these cases is actually equally divided between region's provinces, but there 
# is no information available about the share of funding assigned to each province, 
# so I think the best way to take these kinds of funding into account is dividing
# them equally between provinces.
distribute_pc <- function(PC_prov) {
  regions <- unique(PC_prov$Descrizione.Regione)
  
  for (region in regions) {
    total_pc_region <- PC_prov %>%
      filter(Descrizione.Provincia == paste(region, "- TUTTE LE PROVINCE")) %>%
      select(tot) %>%
      pull()
    
    if (length(total_pc_region) == 0) next  
    
    num_provinces_region <- PC_prov %>%
      filter(Descrizione.Regione == region, Descrizione.Provincia != paste(region, "- TUTTE LE PROVINCE")) %>%
      nrow()
    
    if (num_provinces_region == 0) next  
    
    distributed_pc <- total_pc_region / num_provinces_region
    
    PC_prov <- PC_prov %>%
      mutate(tot = if_else(Descrizione.Regione == region & Descrizione.Provincia != paste(region, "- TUTTE LE PROVINCE"),
                           tot + distributed_pc,
                           tot))
    
    PC_prov <- PC_prov %>%
      filter(Descrizione.Provincia != paste(region, "- TUTTE LE PROVINCE"))
  }
  
  return(PC_prov)
}
PC_prov2 <- distribute_pc(PC_prov)
PC_prov2 <- as.data.table(PC_prov2)

colnames(PC_prov2)[colnames(PC_prov2)=="Descrizione.Provincia"]<-"Provincia"

#add population to compute pro capite funding
pop_prov<- read.csv(file=here("data/DCIS_POPRES1_08052024114642908.csv"))
Pop_grouped <- pop_prov %>%
  filter(Sesso=="totale", Età=="totale") %>%
  group_by(Territorio)%>%
  select(Provincia=Territorio, pop=Value)%>%
  unique()
Pop_grouped$Provincia <- toupper(Pop_grouped$Provincia)
Pop_grouped <- as.data.table(Pop_grouped)

Pop_grouped[Provincia=="BOLZANO / BOZEN", Provincia:="BOLZANO/BOZEN"]
Pop_grouped[Provincia=="FORLÌ-CESENA", Provincia:="FORLI'-CESENA"]
Pop_grouped[Provincia=="VALLE D'AOSTA / VALLÉE D'AOSTE", Provincia:="VALLE D'AOSTA/VALLÉE D'AOSTE"]


PC_prov2[, pop := Pop_grouped[.SD, on = c("Provincia"), x.pop]]

PC_prov2 <- PC_prov2 %>%
  mutate(PC=tot/pop)

#  histogram to see the distribution

# add nuts 1 classification to facilitate visualization of patterns
PC_prov2_nuts1 <- PC_prov2 %>%
  mutate(nuts1=case_when(Descrizione.Regione %in% c("PIEMONTE", "LIGURIA", "LOMBARDIA", "VALLE D'AOSTA/VALLÉE D'AOSTE")
                         ~"NORD OVEST",
                         Descrizione.Regione %in% c("TRENTINO-ALTO ADIGE/SÜDTIROL", "VENETO", "FRIULI-VENEZIA GIULIA", 
                                                    "EMILIA-ROMAGNA")
                         ~"NORD EST",
                         Descrizione.Regione %in% c("TOSCANA", "UMBRIA", "LAZIO", "MARCHE")
                         ~"CENTRO",
                         Descrizione.Regione %in% c("ABRUZZO", "MOLISE", "CAMPANIA", "PUGLIA", "BASILICATA", "CALABRIA")
                         ~"SUD/ISOLE",
                         Descrizione.Regione %in% c("SICILIA", "SARDEGNA")
                         ~"SUD/ISOLE"), .after = Descrizione.Regione)

histogram_prov_nuts1 <- PC_prov2_nuts1 %>%
  ggplot(aes(x=PC, fill = nuts1)) +
  geom_histogram(color="white")+
  scale_x_continuous(limits = c(0,20000), breaks = seq(0,20000, 2500))+
  theme_minimal()+
  theme(axis.text.x = element_text(size=5),
        legend.title=element_blank(),
        axis.title = element_text(size=6))+
  xlab("Per capita PNRR funding by Province")+
  ylab("Number of Provinces")
histogram_prov_nuts1

showtext_opts(dpi=600)

ggsave(plot = histogram_prov_nuts1, "plots/histogram total per capita funding by province.png",
       width = 10, height = 7, units = "cm", dpi = 600)

# boxplot to find outliers
PC_prov2 %>%
  ggplot(aes(x=PC)) +
  geom_boxplot(color="blue", fill="white") +
  scale_x_continuous(limits = c(0,20000), breaks = seq(0,20000, 2500))+
  theme_minimal()+
  theme(axis.text.x = element_text(size=5))

summary(PC_prov2$PC)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max.    NA's 
# 1662    3489    5172    6199    7147   19553       1 

# Look for outliers
outliers <- boxplot(PC_prov2$PC, plot = F)$out
sort(outliers)

out_prov <- PC_prov2_nuts1 %>%
  filter(PC %in% outliers) %>%
  select(PC, Provincia, nuts1) %>%
  arrange(-PC)
out_prov

# Right skewed distribution: the 50 % of provinces gets a PC funding
# between 3489 and 7147. There are 9 provinces (outliers) that receive
# much higher funding than the others, between 13152 and 13152. 5 are located in 
#the south/islands and 4 in the North West. So there are significant 
#regional disparities.

# PC                            Provincia      nuts1
# 1: 19552.62                   CAMPOBASSO  SUD/ISOLE
# 2: 19552.50                      ISERNIA  SUD/ISOLE
# 3: 17245.53                      IMPERIA NORD OVEST
# 4: 17135.54                        LECCE  SUD/ISOLE
# 5: 16862.35                    BENEVENTO  SUD/ISOLE
# 6: 15508.38 VALLE D'AOSTA/VALLÉE D'AOSTE NORD OVEST
# 7: 14924.62                       MATERA  SUD/ISOLE
# 8: 13769.08                    LA SPEZIA NORD OVEST
# 9: 13151.56                     VERCELLI NORD OVEST

# look if these provinces have something in common in the composition of the 
# funding 

iii<-PNRR_data2%>%
  filter(Descrizione.Provincia %in% c(out_prov$Provincia))

  unique(iii$Descrizione.Provincia)

iii<-iii %>%
  filter(!Descrizione.Provincia %like% "TUTTE LE")%>%
  group_by(Descrizione.Provincia, Descrizione.Missione)%>%
  summarise(tot_m=sum(Finanziamento.Totale))%>%
  mutate(perc_m_=100*tot_m/sum(tot_m))%>%
  as.data.table()

# these provinces get a significant share of their funding for the 
# green mobility and the green transition, and this is not unusual among
# italian provinces

#pro capite by province and missione
colnames(iii)[colnames(iii)=="Descrizione.Provincia"] <- 'Provincia'

pop_prov<- read.csv(file=here("data/DCIS_POPRES1_08052024114642908.csv"))
Pop_grouped <- pop_prov %>%
  filter(Sesso=="totale", Età=="totale") %>%
  group_by(Territorio)%>%
  select(Provincia=Territorio, pop=Value)%>%
  unique()
Pop_grouped$Provincia <- toupper(Pop_grouped$Provincia)
Pop_grouped <- as.data.table(Pop_grouped)

Pop_grouped[Provincia=="BOLZANO / BOZEN", Provincia:="BOLZANO/BOZEN"]
Pop_grouped[Provincia=="FORLÌ-CESENA", Provincia:="FORLI'-CESENA"]
Pop_grouped[Provincia=="VALLE D'AOSTA / VALLÉE D'AOSTE", Provincia:="VALLE D'AOSTA/VALLÉE D'AOSTE"]


iii[, pop := Pop_grouped[.SD, on = c("Provincia"), x.pop]]

iii <- iii%>%
  mutate(PC=tot_m/pop)

#look if these 9 provinces are influenced by the funding for 
# all the provinces of the region

### Group by provinces: relation w/ unemp rate ####

##open unemp rate data
unemp_rate <- read.csv(file = here("data/unemp_rate_prov.csv"))
unemp_rate <- unemp_rate %>%
  select(-ITTER107, -TIPO_DATO_FOL, -Tipo.dato, -TIPO_DATO_FOL,
         -SEXISTAT1, -Sesso, -Classe.di.età, -Flag.Codes, -Flags, 
         -Seleziona.periodo, -ETA1)
unemp_rate <- unemp_rate %>%
  filter(TIME %in% c("2021", "2022", "2023", "2018", "2019", "2020"))
#group
unemp_rate_gr<- unemp_rate %>%
  group_by(Territorio) %>%
  summarise(Value=mean(Value))
unemp_rate_gr$Territorio <- toupper(unemp_rate_gr$Territorio)
unemp_rate_gr <- as.data.table(unemp_rate_gr)
colnames(unemp_rate_gr)[colnames(unemp_rate_gr)=="Territorio"] <- "Provincia"

#merge
unemp_rate_gr[Provincia=="BOLZANO / BOZEN", Provincia:="BOLZANO/BOZEN"]
unemp_rate_gr[Provincia=="FORLÌ-CESENA", Provincia:="FORLI'-CESENA"]
unemp_rate_gr[Provincia=="SUD SARDEGNA", Provincia:="CARBONIA-IGLESIAS"]
PC_prov2_nuts1[,unemp_rate:=unemp_rate_gr[.SD, on="Provincia",x.Value]]

#cor.test
cor.test(PC_prov2_nuts1$PC, PC_prov2_nuts1$unemp_rate)                                                                  

median(PC_prov2_nuts1$unemp_rate, na.rm = T)

#csatterplot
PC_prov2_nuts1%>%
  ggplot(aes(x=PC, y=unemp_rate, colour = nuts1))+
  geom_point(size=3) +
  geom_hline(yintercept =8.254227)

### Group by provinces: relation w/ gdp per capita ####

# open GDP_PC (2021)
GDP_PC <- readxl::read_xlsx("data/GDP per capita by province.xlsx", sheet = "Sheet 1")
head(GDP_PC)
GDP_PC2 <- GDP_PC[-c(1:9),c(1,2)]
GDP_PC2$...2 <- as.numeric(GDP_PC2$...2)
GDP_PC2$...2
colnames(GDP_PC2)<-c("Provincia", "gdp_pc")
GDP_PC2$Provincia <- toupper(GDP_PC2$Provincia)
GDP_PC2 <- as.data.table(GDP_PC2)

# merge GDP_PC2 w/ PC_prov2

GDP_PC2[Provincia=="REGGIO NELL’EMILIA", Provincia:="REGGIO NELL'EMILIA"]
GDP_PC2[Provincia=="BOLZANO-BOZEN", Provincia:="BOLZANO/BOZEN"]
GDP_PC2[Provincia=="L’AQUILA", Provincia:="L'AQUILA"]
GDP_PC2[Provincia=="VALLE D’AOSTA/VALLÉE D’AOSTE", Provincia:="VALLE D'AOSTA/VALLÉE D'AOSTE"]
GDP_PC2[Provincia=="FORLÌ-CESENA", Provincia:="FORLI'-CESENA"]
GDP_PC2[Provincia=="REGGIO CALABRIA", Provincia:="REGGIO DI CALABRIA"]

PC_prov2_nuts1[, gdp_pc :=GDP_PC2[.SD, on=c("Provincia"), x.gdp_pc]]
cor.test(PC_prov2_nuts1$PC, PC_prov2_nuts1$gdp_pc) # p-value = 0.001386,
#cor=-0.3052819 #weak negative correlation with gdp

PC_prov2_nuts1 %>%
  # filter(nuts1=="SUD/ISOLE")%>%
  ggplot()+
  geom_density(aes(x=PC))
# the distribution in the south/islands is similar to the distribution
# in the whole country

PC_prov2_nuts1%>%
  ggplot(aes(x=PC, y=gdp_pc, colour  = nuts1))+
  geom_point(position = position_jitter(), size=4)+
  geom_hline(yintercept =  28080.37)
mean(PC_prov2_nuts1$gdp_pc, na.rm = T)

### Old code (pivots ecc.)#######
# by "missioni"
missioni_PNRR <- PNRR_data %>%
  select(Descrizione.Provincia, Descrizione.Regione, 
         Descrizione.Missione, Finanziamento.Totale)%>%
  group_by(Descrizione.Missione, Descrizione.Provincia, Descrizione.Regione)%>%
  summarise(tot_missione=sum(Finanziamento.Totale))
datatable(missioni_PNRR)

# add percentage "missione"

missioni_PNRR_perc <-  missioni_PNRR %>%
  group_by(Descrizione.Provincia) %>%
  mutate(perc_miss=100*tot_missione/sum(tot_missione))
# check  
eg <- missioni_PNRR_perc %>%
  filter(Descrizione.Provincia=="POTENZA")
sum(eg$perc_miss)
datatable(missioni_PNRR_perc)

# pivot so we have province as ID column

by_missioni<- missioni_PNRR_perc %>%
  pivot_wider(names_from = Descrizione.Missione, 
              values_from = c(perc_miss, tot_missione),
              id_cols = c(Descrizione.Provincia, Descrizione.Regione))%>%
  as.data.table()

# replace NAs with 0s
by_missioni <- by_missioni %>%
  replace(is.na(.), 0) %>%
  rename(Provincia=Descrizione.Provincia,
         Regione=Descrizione.Regione)

# add data about population in order to comupter per capita fin
# (data on pop tidied in script 1, called "pop_grouped")

pop_prov<- read.csv(file=here("data/DCIS_POPRES1_08052024114642908.csv"))
Pop_grouped <- pop_prov %>%
  filter(Sesso=="totale", Età=="totale") %>%
  group_by(Territorio)%>%
  select(Provincia=Territorio, pop=Value)%>%
  unique()
Pop_grouped$Provincia <- toupper(Pop_grouped$Provincia)
Pop_grouped <- as.data.table(Pop_grouped)

Pop_grouped[Provincia=="BOLZANO / BOZEN", Provincia:="BOLZANO/BOZEN"]
Pop_grouped[Provincia=="FORLÌ-CESENA", Provincia:="FORLI'-CESENA"]
Pop_grouped[Provincia=="VALLE D'AOSTA / VALLÉE D'AOSTE", Provincia:="VALLE D'AOSTA/VALLÉE D'AOSTE"]


by_missioni[, pop := Pop_grouped[.SD, on = c("Provincia"), x.pop]]
by_missioni[is.na(pop) & !Provincia %like% "TUTTE", Provincia]

# remove "REGIONE - TUTTE LE PROVINCE" because those projects are already presents in the single province
by_missioni <- by_missioni %>% filter(!Provincia=="AMBITO NAZIONALE" & !Provincia %like% "TUTTE")

# again messy situation in sardinia
# "AMBITO NAZIONALE"  "CARBONIA-IGLESIAS"
# "MEDIO CAMPIDANO"   "OGLIASTRA"        
# "OLBIA-TEMPIO"
# go back to the original data and modify it as done in script one

#replace total funding w/pro capite funding
# tot_columns <- grep("tot", colnames(by_missioni), value = TRUE)
# by_missioni_pc <- by_missioni %>%
#   mutate(vars(tot_columns), ~ . / pop) %>%
#   select(!pop)

# add pro capite funding

by_missioni_pc <- by_missioni %>%
  mutate("PC_missione_Digitalizzazione, innovazione, competitività e cultura"=
           `tot_missione_Digitalizzazione, innovazione, competitività e cultura`/pop, 
         .after = `tot_missione_Digitalizzazione, innovazione, competitività e cultura`) %>%
  mutate("PC_missione_Inclusione e coesione"=`tot_missione_Inclusione e coesione`/pop,
         .after = `tot_missione_Inclusione e coesione`)%>%
  mutate("PC_missione_Infrastrutture per una mobilità sostenibile"=`tot_missione_Infrastrutture per una mobilità sostenibile`/pop,
         .after = `tot_missione_Infrastrutture per una mobilità sostenibile`) %>%
  mutate("PC_tot_missione_Istruzione e ricerca"=`tot_missione_Istruzione e ricerca`/pop,
         .after = `tot_missione_Istruzione e ricerca`) %>%
  mutate("PC_tot_missione_Rivoluzione verde e transizione ecologica"=`tot_missione_Rivoluzione verde e transizione ecologica`/pop,
         .after = `tot_missione_Rivoluzione verde e transizione ecologica`) %>%
  mutate("PC_missione_Salute"=tot_missione_Salute/pop,
         .after = tot_missione_Salute)
datatable(by_missioni_pc)

#  add info about macro area NUTS 1 (gruppi di regioni)

def_data <- by_missioni_pc %>%
  mutate(nuts1=case_when(Regione %in% c("PIEMONTE", "LIGURIA", "LOMBARDIA", "VALLE D'AOSTA/VALLÉE D'AOSTE")
                   ~"NORD OVEST",
                   Regione %in% c("TRENTINO-ALTO ADIGE/SÜDTIROL", "VENETO", "FRIULI-VENEZIA GIULIA", 
                                  "EMILIA-ROMAGNA")
                   ~"NORD EST",
                   Regione %in% c("TOSCANA", "UMBRIA", "LAZIO", "MARCHE")
                   ~"CENTRO",
                   Regione %in% c("ABRUZZO", "MOLISE", "CAMPANIA", "PUGLIA", "BASILICATA", "CALABRIA")
                   ~"SUD",
                   Regione %in% c("SICILIA", "SARDEGNA")
                   ~"ISOLE"), .after = Regione) %>%
  mutate("tot_all_missioni"= rowSums(select(.,`tot_missione_Digitalizzazione, innovazione, competitività e cultura`,
                                            `tot_missione_Inclusione e coesione`,
                                            `tot_missione_Infrastrutture per una mobilità sostenibile`, 
                                            `tot_missione_Istruzione e ricerca`,
                                            `tot_missione_Rivoluzione verde e transizione ecologica`,
                                            tot_missione_Salute)), .after = pop) %>%
  mutate("PC_tot_all_missioni"=tot_all_missioni/pop)

datatable(def_data)

# plot by nuts1

all <- def_data %>%
  group_by(nuts1) %>%
  summarise(PC=sum(tot_all_missioni)/sum(pop)) %>%
  ggplot(aes(x=reorder(nuts1, PC), y=PC)) +
  geom_col()
all
#plot by nuts 1 for each "missione"
m1 <- def_data %>%
  group_by(nuts1) %>%
  summarise(PC=sum(`tot_missione_Digitalizzazione, innovazione, competitività e cultura`)/sum(pop)) %>%
  ggplot(aes(x=reorder(nuts1, PC), y=PC)) +
  geom_col() +
  labs(title = "Digitalizzazione, innovazione, competitività e cultura")+
  ylab(NULL)+
  xlab(NULL)
  
m1

m2 <- def_data %>%
  group_by(nuts1) %>%
  summarise(PC=sum(`tot_missione_Inclusione e coesione`)/sum(pop)) %>%
  ggplot(aes(x=reorder(nuts1, PC), y=PC)) +
  geom_col() +
  labs(title = "Inclusione e coesione")+
  ylab(NULL)+
  xlab(NULL)
m2

m3 <- def_data %>%
  group_by(nuts1) %>%
  summarise(PC=sum(`tot_missione_Infrastrutture per una mobilità sostenibile`)/sum(pop)) %>%
  ggplot(aes(x=reorder(nuts1, PC), y=PC)) +
  geom_col()+
  labs(title = "Infrastrutture per una mobilità sostenibile")+
  ylab(NULL)+
  xlab(NULL)
m3

m4 <- def_data %>%
  group_by(nuts1) %>%
  summarise(PC=sum(`tot_missione_Istruzione e ricerca`)/sum(pop)) %>%
  ggplot(aes(x=reorder(nuts1, PC), y=PC)) +
  geom_col() +
  labs(title = "Istruzione e ricerca")+
  ylab(NULL)+
  xlab(NULL)
m4

m5<- def_data %>%
  group_by(nuts1) %>%
  summarise(PC=sum(`tot_missione_Rivoluzione verde e transizione ecologica`)/sum(pop)) %>%
  ggplot(aes(x=reorder(nuts1, PC), y=PC)) +
  geom_col() +
  labs(title = "Rivoluzione verde e transizione ecologica")+
  ylab(NULL)+
  xlab(NULL)
m5

m6 <- def_data %>%
  group_by(nuts1) %>%
  summarise(PC=sum(tot_missione_Salute)/sum(pop)) %>%
  ggplot(aes(x=reorder(nuts1, PC), y=PC)) +
  geom_col() +
  labs(title = "Salute")+
  ylab(NULL)+
  xlab(NULL)
m6

library(gridExtra)
grid.arrange(m1, m2, m3, m4, m5, m6, ncol=3)

#facet by nuts1 (to see if the computation done from the longer table are right)
to_plot3 <- def_data %>%
  group_by(nuts1) %>%
  summarise(across(starts_with("tot_"), ~ sum(.x) / sum(pop), .names = "PC_{col}"))


# let's try the faceting starting from the dataframe before pivoting
#  add nuts1
missioni_PNRR_plot <- missioni_PNRR %>%
  rename(Regione=Descrizione.Regione, Provincia=Descrizione.Provincia) %>%
  mutate(nuts1=case_when(Regione %in% c("PIEMONTE", "LIGURIA", "LOMBARDIA", "VALLE D'AOSTA/VALLÉE D'AOSTE")
                         ~"NORD OVEST",
                         Regione %in% c("TRENTINO-ALTO ADIGE/SÜDTIROL", "VENETO", "FRIULI-VENEZIA GIULIA", 
                                        "EMILIA-ROMAGNA")
                         ~"NORD EST",
                         Regione %in% c("TOSCANA", "UMBRIA", "LAZIO", "MARCHE")
                         ~"CENTRO",
                         Regione %in% c("ABRUZZO", "MOLISE", "CAMPANIA", "PUGLIA", "BASILICATA", "CALABRIA")
                         ~"SUD",
                         Regione %in% c("SICILIA", "SARDEGNA")
                         ~"ISOLE"), .after = Regione)
datatable(missioni_PNRR_plot)

# pivot to longer
pivot_def <- def_data %>%
select(!starts_with("perc"))%>%
  pivot_longer(cols=`tot_missione_Digitalizzazione, innovazione, competitività e cultura`:PC_missione_Salute,
               names_to = "missione", values_to = "value")
datatable(pivot_def)

#faceting by missione
to_plot <- pivot_def %>%
  filter(missione %like% "tot_") %>%
  group_by(nuts1, missione) %>%
  summarise(PC=sum(value)/sum(pop))


to_plot %>%
  ggplot(aes(x=reorder(nuts1, PC), y=PC)) +
  geom_col()+
  facet_wrap(vars(missione))
ggsave("plots/draft.png", dpi = 300, width=15, height = 10, units = "cm")
 
# faceting by nuts1
to_plot2 <- pivot_def %>%
  filter(missione %like% "tot_",!missione %like% "PC" ) %>%
  group_by(nuts1, missione) %>%
  summarise(PC=sum(value)/sum(pop)) %>%
  group_by(nuts1)

library(stringr)
to_plot2$missione <- str_wrap(to_plot2$missione, width = 20)
to_plot2$missione <- gsub("tot_missione_", "", to_plot2$missione)

library(ggcharts)
plot_missioni_by_nuts1 <- 
  to_plot2 %>%
  ggplot(aes(x=reorder(missione, PC), y=PC)) +
  geom_col(width = 0.9, fill="lightblue")+
  coord_flip(clip = "off")+
  facet_wrap(vars(nuts1), nrow = 1)+
  geom_text(aes(label = paste(round(PC,digits = 0), "€"), 
                hjust = -0.1), size = 3) +
    scale_y_continuous(expand = c(0,0),
                       limits = c(0,2800),
                       labels = NULL)+
    xlab(NULL)+
    ylab(NULL)+
    theme_minimal()

plot_missioni_by_nuts1 

my_background <- "#F4F5F1"

my_theme <- theme(plot.title = element_text(color = "black", size = 18, face = "bold"),
        axis.title = element_blank(),
        axis.text = element_text(color = "black", size = 8.5),
        strip.text.x = element_text(face = "bold"),
        plot.background = element_rect(color = my_background, 
                                       fill = my_background),
        panel.grid.major.y = element_blank())

plot_missioni_by_nuts1 + my_theme

my_labels <- labs(title = 'A lot of money for the green transition, just a little for healthcare',
                  subtitle = 'Per capita PNRR funding',
                  caption = 'Source: Italia domani')

plot_missioni_by_nuts1 + my_theme + my_labels

positions <- to_plot2 %>%
  group_by(nuts1) %>%
  summarize(y = max(PC) * 1.05)

# Add vertical lines

plot_missioni_by_nuts1 + my_theme + my_labels+
  geom_segment(aes(y=0, yend=0, x=0.35, xend=Inf), color = "grey")
plot_missioni_by_nuts1

#plot by region

def_data %>%
  group_by(Regione) %>%
  summarise(PC=sum(tot_all_missioni)/sum(pop)) %>%
  ggplot(aes(x=reorder(Regione, PC), y=PC)) +
  geom_col()

# by Province
PC_prov <- def_data %>%
  group_by(Provincia) %>%
  summarise(PC=sum(tot_all_missioni)/sum(pop))
datatable(PC_prov)
PC_prov <- as.data.table(PC_prov)



