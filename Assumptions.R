# Assumptions
library(tidyverse)
library(car)

data = read_csv("Detection Results.csv")

# Research Question 1
  mod = aov(PercentAI ~ Detector, data = data)
  summary(mod)
  
  #NORMALITY
    #QQ Plot
      ggplot(data = mod, aes(sample = .resid)) + geom_qq() + stat_qq_line() +
        scale_x_continuous("Expected") + scale_y_continuous("Observed", limits = c(-200, 200))+
        ggtitle("QQ Plot") + theme(plot.title = element_text(hjust = .5))
  
    #tests
    shapiro.test(mod$residuals)

  #VARIENCE
    #Resids v Fitted Values
      ggplot(data = mod, aes(x = .fitted, y = .resid))+
        geom_point()+
        geom_hline(yintercept = 0)+
        scale_x_continuous("Fitted Values")+
        scale_y_continuous("Residuals", limits = c(-75, 65), breaks = seq(-75, 65, 10))+
        ggtitle("Residuals vs. Fitted Values")+
        theme(plot.title = element_text(hjust = .5))
    
    #Test
      leveneTest(mod, center = mean)
    
  #MEAN 0
    mean(mod$residuals)
    