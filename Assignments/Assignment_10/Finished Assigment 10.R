library(readxl) 
library(gapminder)
library(gganimate)
library(gifski)
library(av)
library(palmerpenguins)
library(tidyverse)
library(ggplot2)
library(ggimage)
library(patchwork)
library(ggmap)
library(leaflet)
library(extrafont)
library(janitor)
library(skimr)
library(easystats) 
library(modelr)
library(broom)
library(fitdistrplus)

##does type affect diet

Dino=read.csv('Dinosaur data for final.csv')
view(Dino)


###From previous assignment
unique(Dino$lived_in)
Dino_graph=Dino%>%
  drop_na()%>%
  ggplot(aes(x=type,
             fill=lived_in))+
  geom_bar(position = 'dodge')+
  labs(title= 'Number of Dinosaus of a Specific Type',
       x= 'Type',
       y= "Number of Dinosuars",
       fill= 'Country')+
  theme(plot.title = element_text(hjust = 0.5))

Dino_graph
####################

Dino_clean=Dino%>%
  extract(
    period,
    into    = c("period", "mya_start", "mya_end"),
    regex   = "^((?:Early|Mid|Late) \\w+)\\s*(?:(\\d+)(?:-(\\d+))?\\s+million years ago)?$",
    remove  = FALSE,
    convert = TRUE
  )%>%
  mutate(
    length   = if_else(name == "lesothosaurus", type, length),
    type     = if_else(name == "lesothosaurus", NA_character_, type),
    lived_in = if_else(name == "hagryphus", period, lived_in),
    period   = if_else(name == "hagryphus", NA_character_, period)
  )%>%
  mutate(
    period = factor(
      period,
      levels = c("Late Triassic", "Early Jurassic", "Mid Jurassic",
                 "Late Jurassic", "Early Cretaceous", "Late Cretaceous")
    )
      
  )%>%
  mutate(mya_mid = (mya_start + mya_end) / 2)%>%
  mutate(length = as.numeric(str_remove(length, "m")))


#type of dino in relation to their diet
Dino_clean%>%
  drop_na(type)%>%
  ggplot(aes(x=type,
             fill=diet))+
  geom_bar()
#diet of dino compared to their type
Dino_clean%>%
  drop_na(type)%>%
  ggplot(aes(x=diet,
             fill=type))+
  geom_bar()

Dino_clean%>%
  drop_na()%>%
  ggplot(aes(x=period,
             fill =diet
  ))+
  geom_bar()

Dino_clean%>%
  drop_na()%>%
  ggplot(aes(x=period,
             fill =type
  ))+
  geom_bar()


#########################
##Graphs to use
plot1=Dino_clean%>%
  drop_na()%>%
  ggplot(aes(x=period,
             fill =diet
  ))+
  geom_bar()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x='Geological Period',
        y='Count',
        title='Different Dino Diets Through the Ages',
        fill='Diets')

plot2=Dino_clean%>%
  drop_na()%>%
  ggplot(aes(x=period,
             fill =type
  ))+
  geom_bar()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x='Geological Period',
        y='Count',
        title='Different Dino Types Through the Ages',
        fill='Types')


plot3=Dino_clean%>%
  drop_na(type)%>%
  ggplot(aes(x=type,
             fill=diet))+
  geom_bar()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x='Dinosaur Type',
        y='Count',
        title='Different Dino Diets Based on Their Type',
        fill='Diets')


plot4=Dino_clean %>%
  drop_na(mya_mid) %>%
  ggplot(aes(mya_mid, fill = diet)) +
  geom_histogram(binwidth = 10) +
  scale_x_reverse()

plot5=Dino_clean %>%
  drop_na(type) %>%
  ggplot(aes(x = type, fill = diet)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent)+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x='Dinosaur Types',
        y='Count',
        title='Different Dino Diets Based on Their Type Percentages',
        fill='Diets')


plot6=Dino_clean%>%
  drop_na()%>%
  ggplot(aes(x=period,
             fill =diet
  ))+
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent)+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x='Geological Period',
        y='Count',
        title='Different Dino Diets Through the Ages Percentages',
        fill='Diets')


plot7=Dino_clean%>%
  drop_na()%>%
  ggplot(aes(x=period,
             fill =type
  ))+
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent)+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x='Geological Period',
        y='Count',
        title='Different Dino Types Through the Ages Percentages',
        fill='Types')

plot8=Dino_clean%>%
ggplot(aes(x=length
           ))+
  geom_histogram(fill='purple')
plot8

plot9=Dino_clean %>%
  drop_na(length, period) %>%
  ggplot(aes(x = period,
             y = length)) +
  geom_boxplot()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x='Geological Period',
       y='Length of Femer',
       title=' Length of Femer Based on Time Period')
plot9

plot10=Dino_clean%>%
  drop_na(mya_mid,length, type)%>%
  ggplot(aes(x=mya_mid, 
             y=length))+
  geom_smooth(se=F)

plot10           

plot11=Dino_clean %>%
  drop_na(length, period) %>%
  ggplot(aes(x = type,
             y = length)) +
  geom_boxplot()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x='Dinosaur Type',
       y='Length of Femer',
       title=' Length of Femer Based on Dinosaur Type')

plot12=Dino_clean %>%
  drop_na(length, period) %>%
  ggplot(aes(x = diet,
             y = length)) +
  geom_boxplot()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x='Geological Period',
       y='Diet',
       title=' Diet of Dinosaurs Based on Time Period')

(plot1+plot6)/(plot2+plot7)/(plot3+plot5)

plot11+plot12/plot9

##########################################
analysis

mod1= lm(length ~ type, data = Dino_clean)
mod2= lm(length ~ period, data = Dino_clean)
mod3= lm(length ~ diet, data = Dino_clean)
mod4= lm(length ~ type+diet, data = Dino_clean)
mod5= lm(length ~ period+diet, data = Dino_clean)
mod6= lm(length ~ type+period, data = Dino_clean)
mod7= lm(length ~ type + period + diet, data = Dino_clean)
mod8= lm(length ~type + period + diet+lived_in+mya_mid, data = Dino_clean)
summary(mod6)
summary(mod7)
summary(mod8)
anova(mod8)
totalmod=compare_performance(mod1,mod2,mod3,mod4,mod5,mod6,mod7,mod8)

plot(totalmod)
