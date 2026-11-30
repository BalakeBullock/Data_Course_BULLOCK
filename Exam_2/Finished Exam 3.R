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

FC=read.csv('FacultySalaries_1995.csv')
view(FC)


##############################################
#Q1

FC_Clean=FC%>%
  pivot_longer(cols= c(AvgFullProfSalary,AvgAssocProfSalary,AvgAssistProfSalary,AvgProfSalaryAll),names_to = 'Prof_levels_Sal',values_to ='Salary' )%>%
  pivot_longer(cols= c(AvgFullProfComp,AvgAssocProfComp,AvgAssistProfComp,AvgProfCompAll),names_to = 'Prof_levels_Comp',values_to ='Compensation' )%>%
  pivot_longer(cols= c(NumFullProfs,NumAssocProfs,NumAssistProfs,NumInstructors,NumFacultyAll),names_to = 'Faculty_levels',values_to ='Numbers' )%>%
  mutate(
    Prof_levels_Sal  = str_remove_all(Prof_levels_Sal,  "Avg|Prof|Salary"),
    Prof_levels_Comp = str_remove_all(Prof_levels_Comp, "Avg|Prof|Comp"),
    Faculty_levels   = str_remove_all(Faculty_levels,   "Num|Profs|Faculty")
  )
 

FC_Clean%>%
  filter(Prof_levels_Sal != 'All')%>%
  filter(Tier != 'VIIB')%>%
  ggplot(aes(x=Prof_levels_Sal,
             y=Salary,
             fill=Prof_levels_Sal))+
  geom_boxplot()+
  facet_wrap(~Tier)+
  labs(x='Rank',
       fill='Rank')+
  theme_minimal()+
  theme(axis.text.x = element_text(angle = 45))

  ############################################################################
#Q2
mod1=glm(data=FC_Clean, formula = Salary~State+Tier+Prof_levels_Sal)
summary(mod1)

anova(mod1)         

###################################################################
#Q3
JunO=read.csv('Juniper_Oils.csv')
view(JunO)
names(JunO)

JunO_Clean=JunO%>%
  pivot_longer(cols = c("alpha.pinene","para.cymene","alpha.terpineol","cedr.9.ene","alpha.cedrene","beta.cedrene","cis.thujopsene","alpha.himachalene","beta.chamigrene","cuparene","compound.1","alpha.chamigrene","widdrol","cedrol","beta.acorenol","alpha.acorenol","gamma.eudesmol","beta.eudesmol","alpha.eudesmol","cedr.8.en.13.ol","cedr.8.en.15.ol","compound.2","thujopsenal"),
               names_to = 'Chemical_Compound', 
               values_to = 'Concentration')%>%
  mutate(Chemical_Compound = Chemical_Compound %>%
           str_replace_all("\\.", "-"))

view(JunO_Clean)

###########################################################
#Q4
JunO_Clean%>%
  ggplot(aes(x=YearsSinceBurn,
             y=Concentration))+
  geom_smooth()+
  facet_wrap(~`Chemical_Compound`,scale='free_y', axes='all_x')+
  theme_minimal()
#################################################################
#Q5

mod2=glm(data = JunO_Clean, Concentration~YearsSinceBurn*Chemical_Compound)
summary(mod2)
JunO_Sig=
  tidy(mod2)%>%
  filter(p.value < 0.05)%>%
  mutate(term=term%>%
           str_remove_all('Chemical_Compound'))

JunO_Sig  


