library(tidyverse)
library(ggplot2);theme_set(theme_bw(base_size = 10))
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

###################
### Model 1 & 2 ###
###################
# mammals
mamMod <- lm(log(fmr_k_j_d) ~ log(mass_g) + temp_c, data = mammals)

check_model(mamMod)

print( # get estimates and confidence intervals
  tidy(mamMod, conf.int = TRUE)
  |> select(term, estimate, conf.low, conf.high)
)

# birds
birdMod <- lm(log(fmr_k_j_d) ~ log(mass_g) + temp_c, data = birds)

check_model(birdMod)

print( # get estimates and confidence intervals
  tidy(birdMod, conf.int = TRUE)
  |> select(term, estimate, conf.low, conf.high)
)

##############################
### Plots for models 1 & 2 ###
##############################
#temperature and birds + mammals

print(ggplot(data = dat, aes(x = temp_c, y = log(fmr_k_j_d), colour = class))
      + geom_point()
      + geom_smooth(
        method = "lm"
        , formula = y~x
        , se = TRUE
      )
      + xlab("Temperature (Celcius)")
      + ylab("log of FMR (kJ/day)")
)

################
### Models 3 ###
################
mavesMod <- lm(log(fmr_k_j_d) ~ log(mass_g)*class + temp_c, data = dat)

check_model(mavesMod)

print( # get estimates and confidence intervals
  tidy(mavesMod, conf.int = TRUE)
  |> select(term, estimate, conf.low, conf.high)
)

augMaves <- augment(mavesMod, interval = "confidence") # saves confidence intervals

#########################
### Plots for model 3 ###
#########################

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
      + xlab("log of mass (g)")
      + ylab("log of FMR (kJ/day)")
)
