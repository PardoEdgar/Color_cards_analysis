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
#Change data to extract correction factors
month <- "January"
year <- 2024
data <- csv_RGB_pixels_color_cards |> dplyr::filter(Month == month) |> dplyr::filter(Year == year)

data_long <- data |> pivot_longer(cols = c(R,G,B), names_to = "Channel", values_to = "Intensity")
data_long$Channel <- factor(data_long$Channel, levels = c("R","G","B"))
background <- data.frame(Channel = factor(c("R", "G", "B"), levels = c("R", "G", "B")))
grises <- c("grey70", "grey50", "grey30", "grey10")
ggplot(data_long, aes(x= Grey_patch, y= Intensity, color = Grey_patch)) +
  geom_rect(data = background, aes(fill = Channel),alpha = 0.1,
            xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
            inherit.aes = FALSE) +
  scale_fill_manual(values = c("darkred","darkgreen","darkblue"))+
  scale_color_manual(values = grises)+
  geom_boxplot(width = 0.5,size=0.5) +
  geom_point(alpha = 0.5,size= 0.5) + 
  facet_grid(cols=vars(Card_ID), rows=vars(Channel)) + 
  coord_cartesian(ylim = c(0,1))+
  theme_classic()+
  labs(title= "Pixel extraction using verified GUI with manual selection in linear images", x = "Grey Patch", y = "G intensity (0,1)") +
  theme(legend.position = "none", axis.text.x  = element_text(angle= 90)) 

#Remove rare data
#data <- data |>  dplyr::filter(!Card_ID =="Card_05")

res <- list()
   
 for (ch in (c("R","G","B"))) {
      Formula <- as.formula(paste0("log(",ch,") ~ Grey_patch +  (1 | Card_ID/Grey_patch)"))
      model <- glmmTMB(Formula,data= data, family = gaussian())
      predict <- predict(model, newdata = data.frame(Grey_patch = c("G1", "G2", "G3", "G4")), re.form = ~0, se.fit=TRUE)
        
      res[[paste0("data",ch, sep="_")]] <- data.frame(pred_n = predict$fit, SE =predict$se.fit) |> 
          mutate(pred = exp(pred_n), CImin = exp(pred_n - 1.96* SE), CImax=exp(pred_n + 1.96* SE )) |> 
          mutate(pred_div = pred/pred[1], Grey_patch = c("G1", "G2", "G3", "G4")) |>  
          mutate(Channel = ch ) |> mutate(date = paste(month, year))
      } 
data <- bind_rows(res)

background <- data.frame(Channel = factor(c("R", "G", "B"), levels = c("R", "G", "B")))
grises <- c("grey70", "grey50", "grey30", "grey10")
data$Channel <- factor(data$Channel, levels = c("R","G","B"))
ggplot(data, aes(x = Grey_patch,y= pred,color =  Channel, group = interaction(Grey_patch,date))) +
  geom_point(position = position_dodge(0.4), size= 1)+
  theme_classic() + 
  facet_grid(cols=vars(Channel))+
  geom_errorbar(aes(ymin = CImin, ymax= CImax ),position = position_dodge(0.4), width = 0.2)+
  scale_color_manual(values = c("darkred","darkgreen","darkblue")) + labs(y="Predicted mean")

data <-  data |>  select(c("pred", "Channel", "Grey_patch"))

factor_data <- pivot_wider(data, names_from = Channel, values_from = pred)
factor <- data.frame(
  Grey_patch = factor_data$Grey_patch,
  CfR = factor_data$G / factor_data$R,
  CfG = factor_data$G / factor_data$G,
  CfB = factor_data$G / factor_data$B
)
name <- paste("FC_RGB_alignment", month, year, sep="_")
out_df  <-  data.frame(
  CfR = mean(factor$CfR),
  CfG = mean(factor$CfG),
  CfB = mean(factor$CfB)
) |> mutate(Date = paste(month, year))

out_path <- file.path(csv_data$file_parent, paste0(name, ".csv"))
write.csv(out_df, file = out_path, row.names = FALSE)
