library(tidyverse)
library(ggplot2);
library(readxl)
library(broom)
library(janitor)
library(performance)

##############################
### Acquire and clean data ###
##############################

dat <- (
  read_excel("Data/FieldMR_SciDataPub.xls")
)

dat <- (dat
    |> filter(
        Outlier == 0 
        , Class == "Aves" | Class == "Mammalia"
        , !is.na(Temp_C)
    )
    |> select(Class, SpeciesVerbatim, FMR_kJ_d, Mass_g, Temp_C)
    |> clean_names() 
)

dat$class <- as.factor(dat$class)

mammals <- (dat
    |> filter(class == "Mammalia")
)

birds <- (dat
            |> filter(class == "Aves")
)

#############################
### Models for question 1 ###
#############################
# mammals
mamMod <- lm(log(fmr_k_j_d) ~ log(mass_g) + temp_c, data = mammals)

check_model(mamMod)

print(
  tidy(mamMod, conf.int = TRUE)
  |> select(term, estimate, conf.low, conf.high)
)

augMaves <- augment(mavesMod, interval = "confidence") 
# birds
birdMod <- lm(log(fmr_k_j_d) ~ log(mass_g) + temp_c, data = birds)

check_model(birdMod)

############################
### Plots for question 1 ###
############################

#############################
### Models for question 2 ###
#############################
mavesMod <- lm(log(fmr_k_j_d) ~ log(mass_g)*class + temp_c, data = dat)

check_model(mavesMod)

print(
  tidy(mavesMod, conf.int = TRUE)
  |> select(term, estimate, conf.low, conf.high)
)

augMaves <- augment(mavesMod, interval = "confidence") 

############################
### Plots for question 2 ###
############################

# Graph with non constant temp included in model 
print(ggplot(data = dat, aes(x = log(mass_g), y = log(fmr_k_j_d), color=class))
      + geom_point()
      + geom_line(
          data = augMaves
          , aes(x = `log(mass_g)`, y=.fitted, color = class)
          , inherit.aes = FALSE
        )
      + geom_ribbon(
          data = augMaves
          , aes(x = `log(mass_g)`, ymin=.lower, ymax=.upper, fill=class)
          , alpha=0.4 ## make ribbon translucent
          , inherit.aes = FALSE
        )
)

#graph with line not representing model but a simple lm
print(ggplot(data = dat, aes(x = log(mass_g), y = log(fmr_k_j_d), color=class))
      + geom_point()
      + geom_smooth(
          method = "lm"
          , formula = y~x
          , se = TRUE
      )
)
