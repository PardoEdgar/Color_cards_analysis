library(glmmTMB)
library(ggnewscale)
library(tidyverse)
data <- read.csv("I:/Edgar_workspace/MogoMogo_2023to2024/Colony_pixels_MogoMogo_2024_January_0to25_TIFF_site_rgbFC.csv")
data$R <- data$R/65535
data$G <- data$G/65535
data$B<- data$B/65535

data  <- data |>  mutate(Date = paste(Month,Year))
colnames(data)
data  <-  mutate(Date = factor(Date), Species = factor(Species), Colony_ID =factor(Colony_ID))
model <- glmmTMB(log(R) ~ Date *  Species + (1|Colony_ID), data = data, family = gaussian())
emm<- emmeans(model, ~ Species | Date, type = "response")
comparison <- contrast(emm, "pairwise",adjsut= "bonferroni",infer = TRUE)
summary(comparison)
comparison_data  <- as.data.frame(summary(comparison, infer = TRUE))

ggplot(comparison_data, aes(x=Date, y= ratio, color = contrast))  + 
  geom_point(position = position_dodge(0.5)) +
  geom_errorbar(ymin=comparison_data$asymp.LCL,ymax=comparison_data$asymp.UCL, position = position_dodge(0.5), width = 0.3)+ theme_classic()

data_long <- pivot_longer(data, cols = c(R,G,B), names_to = "Channel", values_to = "Intensity")
data_long$Channel



data_long$fecha <- as.Date(paste("1", data_long$Date), format = "%d %B %Y")
background <- data.frame(Channel = factor(c("R", "G", "B"), levels = c("R", "G", "B")))

colors  <- c("brown", "gold")

unique(data_long$Date)
data_long$Channel <- factor(data_long$Channel, levels = c("R","G","B"))

ggplot(data_long, aes(x=Date, y=log(Intensity)))  + 
  geom_rect(data = background, aes(fill = Channel),alpha = 0.1,
            xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
            inherit.aes = FALSE) +
  scale_fill_manual(values = c("darkred","darkgreen","darkblue"))+  
  new_scale_fill() +
  geom_violin(aes( fill = Species),position = position_dodge(0.6),width = 0.8)+
  geom_boxplot(aes(fill = Species),position = position_dodge(0.6), width = 0.05, size=0.5) +
  geom_point(aes(fill = Species),position = position_dodge(0.6),size = 0.5, alpha = 0.5) +
  facet_grid(rows = vars(Channel))+
  scale_fill_manual(values=colors)+
  geom_smooth(aes(x = as.numeric(reorder(Date, fecha)), linetype = Species, group = Species), color = "black",
              method = "loess", se = TRUE) +
  labs(y= "Log Intensity")+
   theme_classic()
view(data_long)
