library(tidyverse)
library(dplyr)
library(gridExtra)
library(glmmTMB)
library(DHARMa)
library(emmeans)

load_csv_file <- function() {
  csv_path <- file.choose()
  parent_dir <- dirname(csv_path)
  df <- read.csv(csv_path)
  return(list(file_path = csv_path, file_parent = parent_dir, df = df))
}

csv_data <- load_csv_file()
csv_RGB_pixels_color_cards  <- csv_data$df
csv_RGB_pixels_color_cards$Grey_patch <- as.character(csv_RGB_pixels_color_cards$marker)
csv_RGB_pixels_color_cards <- csv_RGB_pixels_color_cards |>
  dplyr::filter(!csv_RGB_pixels_color_cards$Grey_patch %in% c("G0","G5")) |>
  mutate(Grey_patch = factor(Grey_patch, levels = c("G1","G2","G3","G4"))) 

csv_RGB_pixels_color_cards <- csv_RGB_pixels_color_cards |>
  mutate(names = factor(names), Card_ID = factor(Card_ID))

transform <- function(x) x/65535
csv_RGB_pixels_color_cards <- csv_RGB_pixels_color_cards |>  mutate(across(c(R,G,B), transform)) 

dates <- csv_RGB_pixels_color_cards |>  distinct(Month, Year) |> mutate(date =paste(Month, Year)) |>  pull(date)
dates

#August 2022
month <- "August"
year <- 2022
data <- csv_RGB_pixels_color_cards |> dplyr::filter(Month == month) |> dplyr::filter(Year == year)

res <- list()

for (ch in (c("R","G","B"))) {
  Formula <- as.formula(paste0("log(",ch,") ~ Grey_patch +  (1 | Card_ID/Grey_patch)"))
  model <- glmmTMB(Formula,data= data, family = gaussian())
  predict <- predict(model, newdata = data.frame(Grey_patch = c("G1", "G2", "G3", "G4")), re.form = ~0, se.fit=TRUE)
  
  res[[paste0("data",ch, sep="_")]] <- data.frame(pred_n = predict$fit, SE =predict$se.fit) |> 
    mutate(pred = exp(pred_n), CImin = exp(pred_n - 1.96* SE), CImax=exp(pred_n + 1.96* SE )) |> 
    mutate(pred_div = pred/pred[1], Grey_patch = c("G1", "G2", "G3", "G4")) |>  
    mutate(Channel = ch, date = paste(month, year, sep ="_" ) )
} 
name_1 <- paste("data", month, year, sep = "_")
assign(name_1, bind_rows(res))

#March 2023
month <- "March"
year <- 2023
data <- csv_RGB_pixels_color_cards |> dplyr::filter(Month == month) |> dplyr::filter(Year == year)

res <- list()

for (ch in (c("R","G","B"))) {
  Formula <- as.formula(paste0("log(",ch,") ~ Grey_patch +  (1 | Card_ID/Grey_patch)"))
  model <- glmmTMB(Formula,data= data, family = gaussian())
  predict <- predict(model, newdata = data.frame(Grey_patch = c("G1", "G2", "G3", "G4")), re.form = ~0, se.fit=TRUE)
  
  res[[paste0("data",ch, sep="_")]] <- data.frame(pred_n = predict$fit, SE =predict$se.fit) |> 
    mutate(pred = exp(pred_n), CImin = exp(pred_n - 1.96* SE), CImax=exp(pred_n + 1.96* SE )) |> 
    mutate(pred_div = pred/pred[1], Grey_patch = c("G1", "G2", "G3", "G4")) |>  
    mutate(Channel = ch , date = paste(month, year, sep ="_") )
} 
name_2 <- paste("data", month, year, sep = "_")

assign(name_2, bind_rows(res))

#####August_2023
month <- "August"
year <- 2023
data <- csv_RGB_pixels_color_cards |> dplyr::filter(Month == month) |> dplyr::filter(Year == year)

res <- list()

for (ch in (c("R","G","B"))) {
  Formula <- as.formula(paste0("log(",ch,") ~ Grey_patch +  (1 | Card_ID/Grey_patch)"))
  model <- glmmTMB(Formula,data= data, family = gaussian())
  predict <- predict(model, newdata = data.frame(Grey_patch = c("G1", "G2", "G3", "G4")), re.form = ~0, se.fit=TRUE)
  
  res[[paste0("data",ch, sep="_")]] <- data.frame(pred_n = predict$fit, SE =predict$se.fit) |> 
    mutate(pred = exp(pred_n), CImin = exp(pred_n - 1.96* SE), CImax=exp(pred_n + 1.96* SE )) |> 
    mutate(pred_div = pred/pred[1], Grey_patch = c("G1", "G2", "G3", "G4")) |>  
    mutate(Channel = ch , date = paste(month, year, sep ="_"))
} 
name_3 <- paste("data", month, year, sep = "_")
assign(name_3, bind_rows(res))

#####September 2023
month <- "September"
year <- 2023
data <- csv_RGB_pixels_color_cards |> dplyr::filter(Month == month) |> dplyr::filter(Year == year)

res <- list()

for (ch in (c("R","G","B"))) {
  Formula <- as.formula(paste0("log(",ch,") ~ Grey_patch +  (1 | Card_ID/Grey_patch)"))
  model <- glmmTMB(Formula,data= data, family = gaussian())
  predict <- predict(model, newdata = data.frame(Grey_patch = c("G1", "G2", "G3", "G4")), re.form = ~0, se.fit=TRUE)
  
  res[[paste0("data",ch, sep="_")]] <- data.frame(pred_n = predict$fit, SE =predict$se.fit) |> 
    mutate(pred = exp(pred_n), CImin = exp(pred_n - 1.96* SE), CImax=exp(pred_n + 1.96* SE )) |> 
    mutate(pred_div = pred/pred[1], Grey_patch = c("G1", "G2", "G3", "G4")) |>  
    mutate(Channel = ch , date = paste(month, year, sep ="_"))
} 
name_4 <- paste("data", month, year, sep = "_")
assign(name_4, bind_rows(res))

#####October
month <- "October"
year <- 2023
data <- csv_RGB_pixels_color_cards |> dplyr::filter(Month == month) |> dplyr::filter(Year == year)

res <- list()

for (ch in (c("R","G","B"))) {
  Formula <- as.formula(paste0("log(",ch,") ~ Grey_patch +  (1 | Card_ID/Grey_patch)"))
  model <- glmmTMB(Formula,data= data, family = gaussian())
  predict <- predict(model, newdata = data.frame(Grey_patch = c("G1", "G2", "G3", "G4")), re.form = ~0, se.fit=TRUE)
  
  res[[paste0("data",ch, sep="_")]] <- data.frame(pred_n = predict$fit, SE =predict$se.fit) |> 
    mutate(pred = exp(pred_n), CImin = exp(pred_n - 1.96* SE), CImax=exp(pred_n + 1.96* SE )) |> 
    mutate(pred_div = pred/pred[1], Grey_patch = c("G1", "G2", "G3", "G4")) |>  
    mutate(Channel = ch , date = paste(month, year, sep ="_"))
} 
name_5 <- paste("data", month, year, sep = "_")
assign(name_5, bind_rows(res))

#####November
month <- "November"
year <- 2023
data <- csv_RGB_pixels_color_cards |> dplyr::filter(Month == month) |> dplyr::filter(Year == year)

res <- list()

for (ch in (c("R","G","B"))) {
  Formula <- as.formula(paste0("log(",ch,") ~ Grey_patch +  (1 | Card_ID/Grey_patch)"))
  model <- glmmTMB(Formula,data= data, family = gaussian())
  predict <- predict(model, newdata = data.frame(Grey_patch = c("G1", "G2", "G3", "G4")), re.form = ~0, se.fit=TRUE)
  
  res[[paste0("data",ch, sep="_")]] <- data.frame(pred_n = predict$fit, SE =predict$se.fit) |> 
    mutate(pred = exp(pred_n), CImin = exp(pred_n - 1.96* SE), CImax=exp(pred_n + 1.96* SE )) |> 
    mutate(pred_div = pred/pred[1], Grey_patch = c("G1", "G2", "G3", "G4")) |>  
    mutate(Channel = ch , date = paste(month, year, sep ="_"))
} 
name_6 <- paste("data", month, year, sep = "_")
assign(name_6, bind_rows(res))

#####January 2024
month <- "January"
year <- 2024
data <- csv_RGB_pixels_color_cards |> dplyr::filter(Month == month) |> dplyr::filter(Year == year)

res <- list()

for (ch in (c("R","G","B"))) {
  Formula <- as.formula(paste0("log(",ch,") ~ Grey_patch +  (1 | Card_ID/Grey_patch)"))
  model <- glmmTMB(Formula,data= data, family = gaussian())
  predict <- predict(model, newdata = data.frame(Grey_patch = c("G1", "G2", "G3", "G4")), re.form = ~0, se.fit=TRUE)
  
  res[[paste0("data",ch, sep="_")]] <- data.frame(pred_n = predict$fit, SE =predict$se.fit) |> 
    mutate(pred = exp(pred_n), CImin = exp(pred_n - 1.96* SE), CImax=exp(pred_n + 1.96* SE )) |> 
    mutate(pred_div = pred/pred[1], Grey_patch = c("G1", "G2", "G3", "G4")) |>  
    mutate(Channel = ch , date = paste(month, year, sep ="_"))
} 
name_7 <- paste("data", month, year, sep = "_")
assign(name_7, bind_rows(res))

#####March 2024
month <- "March"
year <- 2024
data <- csv_RGB_pixels_color_cards |> dplyr::filter(Month == month) |> dplyr::filter(Year == year)

res <- list()

for (ch in (c("R","G","B"))) {
  Formula <- as.formula(paste0("log(",ch,") ~ Grey_patch +  (1 | Card_ID/Grey_patch)"))
  model <- glmmTMB(Formula,data= data, family = gaussian())
  predict <- predict(model, newdata = data.frame(Grey_patch = c("G1", "G2", "G3", "G4")), re.form = ~0, se.fit=TRUE)
  
  res[[paste0("data",ch, sep="_")]] <- data.frame(pred_n = predict$fit, SE =predict$se.fit) |> 
    mutate(pred = exp(pred_n), CImin = exp(pred_n - 1.96* SE), CImax=exp(pred_n + 1.96* SE )) |> 
    mutate(pred_div = pred/pred[1], Grey_patch = c("G1", "G2", "G3", "G4")) |>  
    mutate(Channel = ch , date = paste(month, year, sep ="_"))
} 
name_7 <- paste("data", month, year, sep = "_")
assign(name_7, bind_rows(res))


data <- bind_rows(get(name_1), get(name_2),get(name_3),get(name_4),get(name_5),get(name_6),get(name_7),get(name_8))

grises <- c("grey70", "grey50", "grey30", "grey10")
data$Channel <- factor(data$Channel, levels = c("R","G","B"))
data$date <-factor(data$date , levels = c("August_2022","March_2023","August_2023","September_2023","January_2024"))

ggplot(data, aes(x = Grey_patch,y= pred,color =  Channel, group = interaction(Grey_patch,date))) +
  geom_point(position = position_dodge(0.6), size= 1)+
  theme_classic() + 
  facet_grid(cols=vars(Channel))+
  geom_errorbar(aes(ymin = CImin, ymax= CImax ),position = position_dodge(0.6), width = 0.4)+
  scale_color_manual(values = c("darkred","darkgreen","darkblue")) + labs(y="Predicted mean")


data <-  data |>  select(c("pred", "Channel", "Grey_patch","date"))
data$date

factors_date <- data |>
  select(Grey_patch, Channel, date, pred) |>
  pivot_wider(names_from = date, values_from = pred) |>
  mutate(August_2022 = August_2022 / August_2022,
         March_2023 = August_2022 / March_2023,
         August_2023 = August_2022 / August_2023,
         September_2023 = August_2022 / September_2023,
         October_2023 = August_2022 / October_2023,
         November_2023 = August_2022 / November_2023,
         January_2024 = August_2022 / January_2024,
         March_2024 = August_2022 / March_2024
         )

factors_data_site_alignment<- factors_date |> group_by(Channel) |> 
  summarise(August_2022 = mean(August_2022),
            March_2023 = mean(March_2023),
            August_2023 = mean(August_2023),
            September_2023= mean(September_2023),
            October_2023= mean(October_2023),
            November_2023 = mean(October_2023),
            January_2024 = mean(January_2024),
            March_2024 =  mean(March_2024)
            )

out_path <- file.path(csv_data$file_parent, paste0("FC_site_alignment",".csv"))
write.csv(factors_data_site_alignment, file = out_path, row.names = FALSE)
