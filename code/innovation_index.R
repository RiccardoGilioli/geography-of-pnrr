##innovation index correlation (null correlation)
#open patents data

#patents_data <- read.csv(file = here("data/Patents by Province.csv"), sep = ";")

#open innovation index data

ii_data <- read.csv(file = here("data/0-summary-innovation-ind 2.csv"), 
                    sep = ";",
                    row.names = NULL)
ii_data <-as.data.table(ii_data)

#fix row names

ii_data$Country<- toupper(gsub("^IT([A-Z][0-9]) - ", "", ii_data$Country))
ii_data[Country=="IT - ITALY", Country:= "AMBITO NAZIONALE"]
print(ii_data$Country)

setdiff(PNRR_data$Descrizione.Regione, ii_data$Country)
setdiff(ii_data$Country, PNRR_data$Descrizione.Regione)

unique(PNRR_data$Descrizione.Provincia) #BOLZANO/BOZEN,  TRENTO

ii_data[Country=="IT - ITALY", Country:= "AMBITO NAZIONALE"]
PNRR_data[Descrizione.Provincia=="TRENTO", 
          Descrizione.Regione:="PROVINCIA AUTONOMA TRENTO"]
PNRR_data[Descrizione.Provincia=="BOLZANO/BOZEN", 
          Descrizione.Regione:="PROVINCIA AUTONOMA BOLZANO/BOZEN"]


unique(PNRR_data[Descrizione.Regione=="TRENTINO-ALTO ADIGE/SÜDTIROL", Descrizione.Provincia])
# for PNRR_data "TRENTINO-ALTO ADIGE/SÜDTIROL - TUTTE LE PROVINCE" 
#do the mean of the ii of the two provinces and print it in a new row

ii_data$Value <- as.numeric(gsub(",", ".", ii_data$Value))

mean <- mean(ii_data[Country=="PROVINCIA AUTONOMA TRENTO"|
                       Country=="PROVINCIA AUTONOMA BOLZANO/BOZEN", Value])

new_row <- data.frame(Country = "TRENTINO-ALTO ADIGE/SÜDTIROL - TUTTE LE PROVINCE", Value = mean)

ii_data <- rbind(ii_data, new_row)

PNRR_data[Descrizione.Provincia=="TRENTINO-ALTO ADIGE/SÜDTIROL - TUTTE LE PROVINCE", 
          Descrizione.Regione:="TRENTINO-ALTO ADIGE/SÜDTIROL - TUTTE LE PROVINCE"]
