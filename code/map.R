##map

library(sf)
library(ggmap)
library(viridis)
library(classInt)
library(data.table)
options(scipen = 999999)
options(device = "RStudioGD")
library(ggrepel)
library(shadowtext)
# install.packages("devtools")

devtools::install_github("yutannihilation/ggsflabel")

### prova #####
# 
# # # it_prov2 <- st_read("data/ProvCM01012024_g_WGS84.shp")
# # # class(it_prov2)
# # # it_prov2$DEN_PROV <- toupper(it_prov2$DEN_PROV)
# # # 
# # # it_prov_map <- ggplot(data = it_prov2) +
# # #   geom_sf(aes(geometry = geometry), fill = "white", color = "black") +
# # #   labs(x = "Longitude (meters)",
# # #        y = "Latitude (meters)",
# # #        title = "Italian Map - UTM Coordinate System",
# # #        subtitle = "WGS84 Datum, Units: Meters") +
# # #   theme_nothing()
# # 
# # it_prov <- st_read("data/ProvCM01012021_g_WGS84.shp")
# # class(it_prov)
# # it_prov$DEN_PROV <- toupper(it_prov$DEN_PROV)
# # 
# # it_prov_map <- ggplot(data = it_prov) +
# #   geom_sf(aes(geometry = geometry), fill = "white", color = "black") +
# #   labs(x = "Longitude (meters)",
# #        y = "Latitude (meters)",
# #        title = "Italian Map - UTM Coordinate System",
# #        subtitle = "WGS84 Datum, Units: Meters") +
# #   theme_nothing()
# # 
# # it_prov_map
# # 
# # #merge
# # it_prov_dt <- as.data.table(it_prov)
# # colnames(it_prov_dt)[colnames(it_prov_dt)=="DEN_PROV"] <- 'Provincia'
# # 
# # 
# # # setdiff(it_prov_dt$Provincia, patents_PNRR$Provincia)
# # it_prov_dt[Provincia=="MASSA CARRARA", Provincia:="MASSA-CARRARA"]
# # it_prov_dt[Provincia=="BOLZANO", Provincia:="BOLZANO/BOZEN"]
# # it_prov_dt[Provincia=="-", Provincia:=toupper(DEN_CM)]
# # it_prov_dt$Provincia
# # 
# # #BOLZANO/BOZEN
# # #MASSA-CARRARA
# # it_prov_dt[, fin_PNRR:=patents_PNRR[.SD, on=c("Provincia"), 
# #                                     x.Finanziamento.PNRR]]
# # #bins
# # range_measure <- range(na.omit(c(it_prov_dt$fin_PNRR)))
# # #identify the bins to discretize the measure of criminality
# # zz = ceiling(seq(from=range_measure[1], to= range_measure[2], length.out = 12)*10)/10
# # it_prov_dt$binned_fin_PNRR <- as.factor(cut(it_prov_dt$fin_PNRR, zz, include.lowest = T))
# # it_prov_dt$binned_fin_PNRR
# # it_prov_dt[!(is.na(binned_fin_PNRR)), .(Provincia, binned_fin_PNRR, fin_PNRR)]
# # it_prov_dt <- it_prov_dt[!Provincia=="ROMA"]
# # it_prov_dt[Provincia=="ROMA"]
# # ##remove rome beacuse too high
# # unique(it_prov_dt$Provincia)
# # sort(patents_PNRR$Finanziamento.PNRR)
# # ###map it
# # library(showtext)
# # font_add_google("Roboto", family = "Roboto",
# #                 regular.wt = 400,
# #                 bold.wt = 700)
# # theme_set(theme_minimal(base_size = 25, base_family = "Roboto"))
# # showtext_auto(enable = TRUE)
# # 
# # #histogram to understand the distribution
# # library(scales)
# # patents_PNRR %>%
# #   ggplot(aes(x=Finanziamento.PNRR)) +
# #   geom_histogram(bins = 100)
# # 
# # ggplot() +
# #   geom_sf(data = it_prov_dt, aes(geometry = geometry, fill = binned_fin_PNRR), color = "black")+
# #   scale_fill_viridis(option="mako", discrete = T, direction = -1, na.value="gray48")+
# #   labs(fill="PNRR funding")+
# #   theme_nothing(legend = T)
# #   scale_fill_discrete(labels = scales::number_format(scale = 1e-12, suffix = "T€", accuracy = 0.1))
# # 
# # ggplot() +
# #   geom_sf(data = it_prov_dt, aes(geometry = geometry, fill = fin_PNRR), color = "black")+
# #   scale_fill_viridis(option="mako", direction = -1, na.value="gray48",
# #                      labels = scales::number_format(scale = 1e-09, suffix = " mld €", accuracy = 1))+
# #   labs(fill="PNRR funding per Province",
# #        title = "The geography of PNRR")+
# #   theme_nothing(legend = T)+
# #   theme(legend.position = "left",
# #         legend.text = element_text(size = 50),
# #         plot.margin = margin(1,0,0,0, "cm"),
# #         legend.title = element_text(size=50, margin = margin(b = 6)),
# #         plot.title = element_text(size=80, face = "bold", hjust = 0.5),
# #         legend.margin = margin(t=0, r=-3, b=0, l= -2, unit = "cm"),
# #         plot.title.position = "panel")
# # ggsave("plots/geography of PNRR.png", dpi=600, width = 16, height = 17, units = "cm")
# 
### Incidence of funding over GDP per capita ####
# not useful at the end since it is hard to understand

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
  ggplot(aes(x=PC, y=gdp_pc, colour  = nuts1))+
  geom_point(position = position_jitter(), size=4)
  geom_text(aes(label = Provincia), size=0.5, position = position_jitter())

  
#opne spatial data
# it_prov <- st_read("data/ProvCM01012021_g_WGS84.shp")
# class(it_prov)
# it_prov$DEN_PROV <- toupper(it_prov$DEN_PROV)
# 
# it_prov_map <- ggplot(data = it_prov) +
#   geom_sf(aes(geometry = geometry), fill = "white", color = "black") +
#   labs(x = "Longitude (meters)",
#        y = "Latitude (meters)",
#        title = "Italian Map - UTM Coordinate System",
#        subtitle = "WGS84 Datum, Units: Meters") +
#   theme_nothing()
# 
# it_prov_map
# 
# #merge
# it_prov_dt <- as.data.table(it_prov)
# colnames(it_prov_dt)[colnames(it_prov_dt)=="DEN_PROV"] <- 'Provincia'
# 
# 
# setdiff(it_prov_dt$Provincia, patents_PNRR$Provincia)
# it_prov_dt[Provincia=="MASSA CARRARA", Provincia:="MASSA-CARRARA"]
# it_prov_dt[Provincia=="BOLZANO", Provincia:="BOLZANO/BOZEN"]
# it_prov_dt[Provincia=="AOSTA", Provincia:="VALLE D'AOSTA/VALLÉE D'AOSTE"]
# 
# it_prov_dt[Provincia=="-", Provincia:=toupper(DEN_CM)]
# it_prov_dt$Provincia
# 
# it_prov_dt[, incidence_fun_gdp:=patents_PNRR[.SD, on=c("Provincia"),
#                                     x.inc]]
# it_prov_dt[, n_patents:=patents_PNRR[.SD, on=c("Provincia"),
#                                        x.n_patents]]
# 
# 
# # map it
# 
# ggplot() +
#   geom_sf(data = it_prov_dt, aes(geometry = geometry, fill = incidence_fun_gdp), color = "black")+
#   scale_fill_viridis(option="viridis", direction = -1, na.value="gray48")
#   labs(fill="PNRR funding")+
#   theme_nothing(legend = T)
# scale_fill_discrete(labels = scales::number_format(scale = 1e-12, suffix = "T€", accuracy = 0.1))
# 
# # ggplot() +
# #   geom_sf(data = it_prov_dt, aes(geometry = geometry, fill = n_patents), color = "black")+
# #   scale_fill_viridis(option="mako", direction = -1, na.value="gray48")
# #                      #labels = scales::number_format(scale = 1e-09, suffix = " mld €", accuracy = 1))+
# #   labs(fill="PNRR funding per Province",
# #        title = "The geography of PNRR")+
# #   theme_nothing(legend = T)+
# #   theme(legend.position = "left",
# #         legend.text = element_text(size = 50),
# #         plot.margin = margin(1,0,0,0, "cm"),
# #         legend.title = element_text(size=50, margin = margin(b = 6)),
# #         plot.title = element_text(size=80, face = "bold", hjust = 0.5),
# #         legend.margin = margin(t=0, r=-3, b=0, l= -2, unit = "cm"),
# #         plot.title.position = "panel")
# 
# # breakpoints
# breaks <- c(0.02, 0.06, 0.08, 0.1, 0.15, 0.20, 0.25, 0.30, 0.40, 0.85)
# 
# # Crea etichette per i livelli del fattore
# labels <- c("0.02 - 0.06", "0.06 - 0.08", "0.08 - 0.10", "0.10 - 0.15", "0.15 - 0.20", 
#             "0.20 - 0.25", "0.25 - 0.30", "0.30 - 0.40", "0.40 - 0.85")
# 
# # labs
# categorize_fun <- function(x, breaks, labels) {
#   cut(x, breaks = breaks, labels = labels, include.lowest = TRUE, right = FALSE)
# }
# 
# # new column binned
# it_prov_dt$incidence_fun_gdp_cat <- categorize_fun(it_prov_dt$incidence_fun_gdp, breaks, labels)
# 
# # map
# ggplot() +
#   geom_sf(data = it_prov_dt, aes(fill = incidence_fun_gdp_cat, geometry = geometry), color = NA) +
#   geom_sf(data = it_reg, aes(geometry = geometry), color = "white", fill = NA, size = 0.5) +
#   scale_fill_viridis_d(option = "rocket", direction = -1, name = "GDP per capita/\nfunding per capita",
#                        guide = guide_legend(title.position = "top",
#                                             title.hjust = 0,
#                                             label.position = "right",
#                                             label.hjust = 0,
#                                             ncol = 1,
#                                             keywidth = 1, keyheight = 1.5)) +
#   theme_void() +
#   labs(title = "How  are GDP per capita and PNRR funding per capita  related?")+
#   theme(legend.position = c(-0.15, 0.06), 
#         legend.justification = c(0, 0),
#         legend.title = element_text(size = 12, face = "bold", hjust = 0),
#         legend.text = element_text(size = 10),
#         legend.spacing.y = unit(0.5, 'cm'),
#         plot.margin = margin(0,2,0,2, "cm"),
#         plot.background = element_rect(fill = "white",
#                                        colour = "black"),
#         plot.title= element_text(hjust = .5, size = 13, face = "bold.italic"),
#         plot.title.position = "panel")
# 
# library(showtext)
# font_add_google("Roboto", family = "Roboto",
#                 regular.wt = 400,
#                 bold.wt = 700)
# theme_set(theme_minimal(base_size = 25, base_family = "Roboto"))
# showtext_auto(enable = TRUE)

# ggsave("plots/map incidence prova.png", dpi=600, height = 15, width = 15, units = "cm")
# 
# # continous scale
# ggplot()+
#   geom_sf(data = it_prov_dt, aes(fill=incidence_fun_gdp, geometry=geometry),
#           color=NA) +
#   geom_sf(data = 
#             , aes(geometry=geometry), 
#           color="white", 
#           fill=NA, size=0)+
#   scale_fill_gradientn(name = NULL, 
#                        colors=cols,
#                        breaks=breaks,
#                        labels=round(breaks,2),
#                        limits= c(min(it_prov_dt$incidence_fun_gdp), 
#                                  max(it_prov_dt$incidence_fun_gdp))
#                        )+
#   guides(
#     fill=guide_colorbar(
#       direction = "horizontal",
#       barheight=unit(2.5, units = "mm"),
#       barwidth= unit(80, units = "mm"),
#       title.position="top",
#       title.hjust=.5,
#       title.vjust=2,
#       label.position="bottom",
#       label.hjust= .5,
#       nrow=1,
#       byrow=T
#     )
#   ) +
#   theme_void()+
#   theme(legend.position = c(0.5, 0.07),
#         legend.location = "plot",
#         legend.spacing.x = unit(2, "cm"))
#         # panel.background = element_rect(fill = my_background,
#         #                                 color = my_background),
#         # plot.title = element_text(face = "bold", hjust = 0, family = "Montserrat"),
#         # plot.caption = element_text(vjust = 10, family= "Montserrat", size = 5.2),
#         # legend.text = element_text(size = 6, family= "Montserrat"),
#         # plot.subtitle = element_text( family= "Montserrat"))
# 
# 

### Map provinces ####

# open spatial data and modify
it_prov <- st_read("data/ProvCM01012021_g_WGS84.shp")
class(it_prov)
it_prov$DEN_PROV <- toupper(it_prov$DEN_PROV)

it_prov_map <- ggplot(data = it_prov) +
  geom_sf(aes(geometry = geometry), fill = "white", color = "black") +
  labs(x = "Longitude (meters)",
       y = "Latitude (meters)",
       title = "Italian Map - UTM Coordinate System",
       subtitle = "WGS84 Datum, Units: Meters") +
  theme_nothing()

it_prov_map

# reg data to highlight regional borders
it_reg<- st_read("data/Reg01012021_g_WGS84.shp")

# merge spatial data and per capita funding (PC_prov2 from "per missioni e componenti)
it_prov_dt <- as.data.table(it_prov)
colnames(it_prov_dt)[colnames(it_prov_dt)=="DEN_PROV"] <- 'Provincia'

setdiff(it_prov_dt$Provincia, PC_prov2$Provincia)
it_prov_dt[Provincia=="MASSA CARRARA", Provincia:="MASSA-CARRARA"]
it_prov_dt[Provincia=="BOLZANO", Provincia:="BOLZANO/BOZEN"]
it_prov_dt[Provincia=="-", Provincia:=toupper(DEN_CM)]
it_prov_dt[Provincia=="AOSTA", Provincia:="VALLE D'AOSTA/VALLÉE D'AOSTE"]

it_prov_dt$Provincia

it_prov_dt[, fin_PNRR_pc:=PC_prov2[.SD, on=c("Provincia"),x.PC]]
it_prov_dt$fin_PNRR_pc <- round(it_prov_dt$fin_PNRR_pc, digits = 0)

# plot map with funding PC as fill
ggplot() +
  geom_sf(data = it_prov_dt, aes(geometry = geometry, fill = fin_PNRR_pc), color = "black")+
  scale_fill_viridis(option="mako", direction = -1, na.value="gray48")+
  theme_nothing(legend = T)

#  histogram to see the distribution in order to better elaborate a discrete scale
it_prov_dt%>%
ggplot(aes(x=fin_PNRR_pc)) +
  geom_histogram(color="white", fill="lightblue")+
  scale_x_continuous(limits = c(0,20000), breaks = seq(0,20000, 2500))+
  theme_minimal()
#bettere use natural breks given the distribution


#reduce Valle d'aosta for later labbeling
it_prov_dt[Provincia %like% "VALLE D'AOSTA", Provincia:="AOSTA"]

ni <- classInt::classIntervals(
  it_prov_dt$fin_PNRR_pc,
  n=6, 
  style = "jenks"
)$brks

brk <- ni%>%
  append(max(it_prov_dt$fin_PNRR_pc)) %>%
  head(-1)

breaks <- c(
  min(it_prov_dt$fin_PNRR_pc), brk
) %>%
tail(-1)

cols <- viridis::viridis(
  n = 6,
  option = "rocket",
  direction =-1
)
# cols <- hcl.colors(
#   n=8,
#   palette = "viridis",
#   rev=T
# )
cols

my_background <- "#F4F5F1"

### Map provinces: code cloropleth map ####
matera<-it_prov_dt %>%filter(Provincia=="IMPERIA")
centroids<-st_centroid(matera$geometry)
annotations<- data.frame(x=st_coordinates(centroids)[,"X"],
                         y=st_coordinates(centroids)[,"Y"],
                         label= c("annotation"))
ggplot()+
  geom_sf(data = it_prov_dt, aes(fill=fin_PNRR_pc, geometry=geometry),
          color="white", linewidth=0.05) +
  geom_sf(data = it_reg, aes(geometry=geometry), 
          color="white", 
          fill=NA, linewidth=0.25)+
  #ann.Lecce
  annotate("text", x=1282000, y=4621017, label="Lecce", size = 2, family="rob", hjust=0)+
  annotate("segment", x=1282000, xend = 1282000, y = 4487522, yend = 4601017,
           linewidth=.5,color="gray53")+
  #ann.Matera
  annotate("text", x=1131503, y= 4640000, label="Matera", size = 2, family="rob", hjust=0)+
  annotate("segment", x=1131503, xend = 1131503, y = 4506505, yend = 4620000,
           linewidth=.5,color="gray53")+
  #ann. Campobaso
  annotate("text", x=980692.1, y= 4632857+73495+20000, label="Campobasso", size = 2, family="rob", hjust=0)+
  annotate("segment", x=980692.1, xend = 980692.1, y = 4632857, yend = 4632857+73495,
           linewidth=.5, color="gray53")+
  #ann.Isernia
  annotate("text", x=937200.5, y= 4624169+120495+20000, label="Isernia", size = 2, family="rob", hjust=0)+
  annotate("segment", x=937200.5, xend = 937200.5, y = 4624169, yend = 4624169+120495,
           linewidth=.5, color="gray53")+
  #ann.Benevento
  annotate("text", x=992023.8, y= 4581354+90495+20000, label="Benevento", size = 2, family="rob", hjust=0)+
  annotate("segment", x=992023.8, xend = 992023.8, y = 4581354, yend = 4581354+90495,
           linewidth=.5, color="gray53")+
  #ann.Aosta
  annotate("text", x=374495.6, y= 5065352+90495+20000, label="Aosta", size = 2, family="rob", hjust=1)+
  annotate("segment", x=374495.6, xend = 374495.6, y = 5065352, yend =5065352+90495,
           linewidth=.5, color="gray53")+
  #ann.Vercelli
  annotate("text", x=438692.3, y= 5021503+131495+20000, label="Vercelli", size = 2, family="rob", hjust=0)+
  annotate("segment", x=438692.3, xend = 438692.3, y = 5021503, yend =5021503+131495,
           linewidth=.5, color="gray53")+
  #add.La Spezia
  annotate("text", x=558404.7, y=4897349-90495-20000, label="La Spezia", size = 2, family="rob", hjust=1)+
  annotate("segment", x=558404.7, xend = 558404.7, y =4897349, yend =4897349-90495,
           linewidth=.5, color="gray53")+
  #add.Imperia
  annotate("text", x=404286.2, y=4866610-40495-20000, label="Imperia", size = 2, family="rob", hjust=1)+
  annotate("segment", x=404286.2, xend = 404286.2, y =4866610, yend =4866610-40495,
           linewidth=.5, color="gray53")+
  
  scale_fill_stepsn(
    colours = cols,
    breaks = breaks,
    labels= paste(format(round(breaks,0), big.mark = " "), "€"),
    name = "Per capita funding by province")+
  guides(
    fill=guide_colorbar(
      direction = "horizontal",
      barheight=unit(2.5, units = "mm"),
      barwidth= unit(75, units = "mm"),
      title.position="top",
      title.hjust=0,
      title.vjust=0,
      label.position="bottom",
      label.hjust= .5,
      nrow=1,
      byrow=T
    ))+
  theme_void()+
  # geom_sf_text_repel(data = it_prov_dt %>%
  #                      filter(Provincia %in% out_prov$Provincia|
  #                               Provincia=="AOSTA") %>%
  #                      filter(!Provincia %in% c("LECCE", "MATERA", "VERCELLI", "LA SPEZIA")),
  #                      # filter(Provincia=="IMPERIA") %>%
  #                      # filter(Provincia=="LA SPEZIA"),
  #                    aes(label = str_to_title(Provincia), geometry = geometry),
  #                    box.padding = unit(.5, "lines"),
  #                    size=2,
  #                   force=5,
  #                   max.overlaps = Inf,
  #                   min.segment.length = 0,
  #                   segment.size = 0.25,
  #                   segment.color="grey",
  #                   family="rob")+
  theme(legend.position = c(0.5, 0.08),
        legend.location = "plot",
        legend.spacing.x = unit(2, "cm"),
        # panel.background = element_rect(fill = my_background,
        #                                color = my_background),
        plot.title.position = "plot",
        legend.text = element_text(size = 6.5),
        plot.title = element_text(face = "bold", hjust = 0, size = 12, family="rob"),
        plot.caption = element_text(size = 6, hjust = 1.5, vjust = 5),
        plot.subtitle = element_text(size = , family = "rob"),
        plot.margin = margin(-1,0,0,-2),
        legend.title = element_text(size = 9, family = "rob")) +
  labs(title="The provinces receiving\nextraordinarily high PNRR funding\nare located in the South or in the\nNorth-West",
       caption = "Source: Italian Government webportal ItaliaDomani",
       subtitle = "")

library(showtext)
font_add_google("Montserrat", family = "mont")
#theme_set(theme_minimal(base_family = "Montserrat"))
showtext_auto(enable = TRUE)

font_add_google("Roboto Condensed", family = "rob_cond")
font_add_google("Roboto", family = "rob")

showtext_auto(enable = TRUE)

showtext.opts(dpi=600)

ggsave("plots/map w ann 2.png", width = 10, height = 12,units = "cm", dpi = 600)


### Map provinces: barplot outliers ####

out_plot <- it_prov_dt %>%
  filter(Provincia %in% out_prov$Provincia| 
           Provincia=="AOSTA") %>%
  mutate(fill_color = ifelse(fin_PNRR_pc>15508, "#03051AFF", "#4C1D4BFF"))%>%
  select(Provincia,fin_PNRR_pc, fill_color)

#add national median
new_row <- data.frame(Provincia = "MEDIAN", fin_PNRR_pc = 5172, fill_color="#F69C73FF")
out_plot <- rbind(out_plot, new_row)

#barplot
out_plot <- out_plot%>%
  mutate(LabelPosition = ifelse(fin_PNRR_pc > 10000, 
                                fin_PNRR_pc -600, 
                                fin_PNRR_pc + 4000),
         LabelColor=ifelse(fin_PNRR_pc > 10000, 
                         "white", 
                         "black"))
out_plot%>%
ggplot()+
  geom_col(data = out_plot, 
           aes(y=reorder(str_to_title(Provincia), fin_PNRR_pc), x=fin_PNRR_pc,
               fill = fill_color))+
  scale_fill_identity()+
  scale_color_identity()+
  xlab(NULL)+
  ylab(NULL)+
  geom_text(data = out_plot, aes(y=reorder(str_to_title(Provincia), fin_PNRR_pc), 
                                 x=LabelPosition,
                                 label = paste(format(fin_PNRR_pc, big.mark=" "), "€"),
                                 colour = LabelColor),
            size = 9, 
            hjust=1.075)+
  theme_void()+
  scale_x_continuous(expand = c(0,0),
                     labels = NULL)+
  theme(axis.ticks.length = unit(0, "mm"),
        axis.title = element_blank(),
        # axis.line.y.left = element_line(color = "black", linewidth = 2),
        axis.text.y = element_blank(),
        plot.title = element_text(size = 40, family = "rob"))+
  geom_text(data=out_plot,
            aes(500, y=reorder(str_to_title(Provincia), fin_PNRR_pc), 
              label = reorder(str_to_title(Provincia), fin_PNRR_pc)),
    hjust = 0,
    nudge_x = 0.3,
    colour = "white",
    family = "rob",
    size = 10
  )+
  labs(title = "The 9 extraordinarily\nfunded provinces",
       subtitle = "")


ggsave("plots/bar plot outliers.png", dpi = 600, height = 16, width = 17, units = "cm")





### Map provinces: histogram as legend ####
# I Do not used it since the fact that the disribution is right sjewed can be
# seen clearly from the map
hist <- it_prov_dt%>%
  mutate(
    group_PC = case_when(fin_PNRR_pc %in% seq(1662,3879) ~ "1662 to 3879",
                         fin_PNRR_pc %in% seq(3880, 6232) ~ "3880 to 6232",
                         fin_PNRR_pc %in% seq(6233, 8609) ~ "6233 to 8609",
                         fin_PNRR_pc %in% seq(8610, 12062) ~ "8610 to 12062",
                         fin_PNRR_pc %in% seq(12063, 15508) ~ "12063 to 15508",
                         fin_PNRR_pc %in% seq(15509, 19553) ~ "15509 to 19553"))
hist$group_PC <- factor(hist$group_PC, levels = c("1662 to 3879", "3880 to 6232", "6233 to 8609", "8610 to 12062",
                                                  "12063 to 15508", "15509 to 19553"))

  ggplot(hist)+
  geom_bar(aes(x=group_PC,fill = group_PC))+
  geom_hline(yintercept = 0)+
  coord_flip()+
  scale_fill_manual(values=cols)+
  guides(fill = "none", color = "none")+
    geom_hline(yintercept = seq(5,40,5), color = "white")+
    labs(
      title = "PNRR funding: euros per capita",
      x = NULL,
      y = "Number of provinces in the funding range"
    ) +
    theme_minimal() +
    theme(
      panel.grid = element_blank(),
      plot.title = element_text(size = 14),
      axis.text.y = element_text(size = 10),
      axis.text.x = element_text(size = 10)
    )
### Map regions: every mission ####

it_reg <- read_sf("data/Reg01012021_g_WGS84.shp")

all_region <- regions_all %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  group_by(Descrizione.Regione) %>%
  summarise(fin_PC) %>%
  distinct() %>%
  as.data.table()

it_reg$DEN_REG <- toupper(it_reg$DEN_REG)

it_reg<- as.data.table(it_reg)
class(it_reg)

#change column name to allow merging
colnames(it_reg)[colnames(it_reg)=="DEN_REG"] <- "Descrizione.Regione"

#fix id mismatch
setdiff(all_region$Descrizione.Regione,it_reg$Descrizione.Regione)

it_reg[Descrizione.Regione=="VALLE D'AOSTA", Descrizione.Regione:= "VALLE D'AOSTA/VALLÉE D'AOSTE"]

it_reg[Descrizione.Regione=="FRIULI VENEZIA GIULIA", Descrizione.Regione:= "FRIULI-VENEZIA GIULIA"]

it_reg[Descrizione.Regione=="TRENTINO-ALTO ADIGE", Descrizione.Regione:= "TRENTINO-ALTO ADIGE/SÜDTIROL"]

# merge 
it_reg[,fin_PC := all_region[.SD, on= c("Descrizione.Regione"), x.fin_PC]]

# map 
ggplot() +
  geom_sf(data = it_reg, aes(geometry = geometry, fill = fin_PC), color = "white")+
  scale_fill_viridis(option="mako", direction = -1, na.value="gray48") +
  theme_nothing(legend = T)+
  geom_sf_label(data = it_reg, aes(label = paste(round(fin_PC, digits = 0), "€"), 
                                   geometry = geometry), size=0.8)




### Map regions: on healthcare funding ####

it_reg <- read_sf("data/Reg01012021_g_WGS84.shp")

# healthcare mission

healthcare_region <- regions_all %>%
  filter(Descrizione.Missione=="Healthcare") %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  select(fin_m_PC, Descrizione.Regione,nuts1) %>%
  as.data.table()


it_reg$DEN_REG <- toupper(it_reg$DEN_REG)

it_reg<- as.data.table(it_reg)
class(it_reg)

#change column name to allow merging
colnames(it_reg)[colnames(it_reg)=="DEN_REG"] <- "Descrizione.Regione"

#fix id mismatch
setdiff(healthcare_region$Descrizione.Regione,it_reg$Descrizione.Regione)

it_reg[Descrizione.Regione=="VALLE D'AOSTA", Descrizione.Regione:= "VALLE D'AOSTA/VALLÉE D'AOSTE"]

it_reg[Descrizione.Regione=="FRIULI VENEZIA GIULIA", Descrizione.Regione:= "FRIULI-VENEZIA GIULIA"]

it_reg[Descrizione.Regione=="TRENTINO-ALTO ADIGE", Descrizione.Regione:= "TRENTINO-ALTO ADIGE/SÜDTIROL"]

# merge 
it_reg[,fin_PC := healthcare_region[.SD, on= c("Descrizione.Regione"), x.fin_m_PC]]

# map 
ggplot() +
  geom_sf(data = it_reg, aes(geometry = geometry, fill = fin_PC), color = "white")+
  scale_fill_viridis(option="mako", direction = -1, na.value="gray48") +
  theme_nothing(legend = T)+
  geom_sf_label(data = it_reg, aes(label = paste(round(fin_PC, digits = 0), "€"), 
                                   geometry = geometry), size=0.8)
mean(healthcare_region$fin_m_PC) #183.6723

#barplot to better understand
healthcare_region %>%
  ggplot(aes(x=reorder(Descrizione.Regione, fin_m_PC), y=fin_m_PC)) +
  geom_col() +
  coord_flip() +
  gghighlight(Descrizione.Regione %in% c("ABRUZZO", "MOLISE", "CAMPANIA", "PUGLIA", "BASILICATA", "CALABRIA",
                                         "SICILIA", "SARDEGNA"))+
  theme(axis.text = element_text(size=5))+
  ylab(NULL)+
  xlab(NULL)+
  geom_hline(yintercept =183.6723)


#!!!: The PNRR funding in healthcare in placed in regions of the south and of the islands is
#always around the average, but: 1) the many regions of the south do met the
#LEA ("Livelli Essenziali di assitenza": basic healthcare standards that should be granted 
#in every Italian citizen); 2) the "healthcare turism" from the south and from the islands
#towards the north is increasing; 3) The  yearly funding from the SSN 
#(national healthcare) to the SSR (regional healthcare) of the south and of the 
#islands is clearly inadequated since it does not take into account the socio-economic factors
#which penalize the south but it is calculated only on the region's population and on the
#composition of the population.

### Map regions: iclusion and cohesion ####

cohesion_region <- regions_all %>%
  filter(Descrizione.Missione=="Inclusion and cohesion") %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  select(fin_m_PC, Descrizione.Regione) %>%
  as.data.table()


it_reg$DEN_REG <- toupper(it_reg$DEN_REG)

it_reg<- as.data.table(it_reg)
class(it_reg)

#change column name to allow merging
colnames(it_reg)[colnames(it_reg)=="DEN_REG"] <- "Descrizione.Regione"

#fix id mismatch
setdiff(cohesion_region$Descrizione.Regione,it_reg$Descrizione.Regione)

it_reg[Descrizione.Regione=="VALLE D'AOSTA", Descrizione.Regione:= "VALLE D'AOSTA/VALLÉE D'AOSTE"]

it_reg[Descrizione.Regione=="FRIULI VENEZIA GIULIA", Descrizione.Regione:= "FRIULI-VENEZIA GIULIA"]

it_reg[Descrizione.Regione=="TRENTINO-ALTO ADIGE", Descrizione.Regione:= "TRENTINO-ALTO ADIGE/SÜDTIROL"]

# merge 
it_reg[,fin_PC := cohesion_region[.SD, on= c("Descrizione.Regione"), x.fin_m_PC]]

# map 
ggplot() +
  geom_sf(data = it_reg, aes(geometry = geometry, fill = fin_PC), color = "white")+
  scale_fill_viridis(option="mako", direction = -1, na.value="gray48") +
  theme_nothing(legend = T)+
  geom_sf_label(data = it_reg, aes(label = paste(round(fin_PC, digits = 0), "€"), 
                                   geometry = geometry), size=0.8)

# Abruzzo, Molise and Campnai get highest funding in cohesion

### Map regions: Digitalisation, innovation, competitiveness and culture mission ####

dig_region <- regions_all %>%
  filter(Descrizione.Missione=="Digitalisation, innovation, competitiveness and culture") %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  select(fin_m_PC, Descrizione.Regione) %>%
  as.data.table()

it_reg <- read_sf("data/Reg01012021_g_WGS84.shp")

it_reg$DEN_REG <- toupper(it_reg$DEN_REG)

it_reg<- as.data.table(it_reg)
class(it_reg)

#change column name to allow merging
colnames(it_reg)[colnames(it_reg)=="DEN_REG"] <- "Descrizione.Regione"

#fix id mismatch
setdiff(dig_region$Descrizione.Regione,it_reg$Descrizione.Regione)

it_reg[Descrizione.Regione=="VALLE D'AOSTA", Descrizione.Regione:= "VALLE D'AOSTA/VALLÉE D'AOSTE"]

it_reg[Descrizione.Regione=="FRIULI VENEZIA GIULIA", Descrizione.Regione:= "FRIULI-VENEZIA GIULIA"]

it_reg[Descrizione.Regione=="TRENTINO-ALTO ADIGE", Descrizione.Regione:= "TRENTINO-ALTO ADIGE/SÜDTIROL"]

# merge 
it_reg[,fin_PC := dig_region[.SD, on= c("Descrizione.Regione"), x.fin_m_PC]]

# map 
ggplot() +
  geom_sf(data = it_reg, aes(geometry = geometry, fill = fin_PC), color = "white")+
  scale_fill_viridis(option="mako", direction = -1, na.value="gray48") +
  theme_nothing(legend = T)+
  geom_sf_label(data = it_reg, aes(label = paste(round(fin_PC, digits = 0), "€"), 
                                   geometry = geometry), size=0.8)

# Outliers: Valle d'aosta (a lot), Molise and Calabria

### Map regions: Education and research mission ####

er_region <- regions_all %>%
  filter(Descrizione.Missione=="Education and research") %>%
  filter(!Descrizione.Regione=="AMBITO NAZIONALE") %>%
  select(fin_m_PC, Descrizione.Regione) %>%
  as.data.table()

it_reg <- read_sf("data/Reg01012021_g_WGS84.shp")

it_reg$DEN_REG <- toupper(it_reg$DEN_REG)

it_reg<- as.data.table(it_reg)
class(it_reg)

#change column name to allow merging
colnames(it_reg)[colnames(it_reg)=="DEN_REG"] <- "Descrizione.Regione"

#fix id mismatch
setdiff(er_region$Descrizione.Regione,it_reg$Descrizione.Regione)

it_reg[Descrizione.Regione=="VALLE D'AOSTA", Descrizione.Regione:= "VALLE D'AOSTA/VALLÉE D'AOSTE"]

it_reg[Descrizione.Regione=="FRIULI VENEZIA GIULIA", Descrizione.Regione:= "FRIULI-VENEZIA GIULIA"]

it_reg[Descrizione.Regione=="TRENTINO-ALTO ADIGE", Descrizione.Regione:= "TRENTINO-ALTO ADIGE/SÜDTIROL"]

# merge 
it_reg[,fin_PC := er_region[.SD, on= c("Descrizione.Regione"), x.fin_m_PC]]

# map 
ggplot() +
  geom_sf(data = it_reg, aes(geometry = geometry, fill = fin_PC), color = "white")+
  scale_fill_viridis(option="mako", direction = -1, na.value="gray48") +
  theme_nothing(legend = T)+
  geom_sf_label(data = it_reg, aes(label = paste(round(fin_PC, digits = 0), "€"), 
                                   geometry = geometry), size=0.8)

##barplot to better understand 
mean(er_region$fin_m_PC)

er_region %>%
  ggplot(aes(x=reorder(Descrizione.Regione, fin_m_PC), y=fin_m_PC)) +
  geom_col() +
  coord_flip() +
  gghighlight(Descrizione.Regione %in% c("ABRUZZO", "MOLISE", "CAMPANIA", "PUGLIA", "BASILICATA", "CALABRIA",
                                         "SICILIA", "SARDEGNA"))+
  theme(axis.text = element_text(size=5))+
  ylab(NULL)+
  xlab(NULL)+
  geom_hline(yintercept =431.2373)








