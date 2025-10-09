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
    
  #RESEARCH QUESTION 2
    data2 = data %>% filter(Generator == c("ChatGPT", "Claude", "DeepSeek", "Copilot"))
    mod2 = aov(PercentAI ~ Detector*Generator, data = data2)
    
    #NORMALITY
      #QQ Plot
        ggplot(data = mod2, aes(sample = .resid)) + geom_qq() + stat_qq_line() +
          scale_x_continuous("Expected") + scale_y_continuous("Observed", limits = c(-200, 200))+
          ggtitle("QQ Plot") + theme(plot.title = element_text(hjust = .5))
      
      #tests
        shapiro.test(mod2$residuals)
    
    #VARIENCE
      #Resids v Fitted Values
        ggplot(data = mod2, aes(x = .fitted, y = .resid))+
          geom_point()+
          geom_hline(yintercept = 0)+
          scale_x_continuous("Fitted Values")+
          scale_y_continuous("Residuals", limits = c(-75, 65), breaks = seq(-75, 65, 10))+
          ggtitle("Residuals vs. Fitted Values")+
          theme(plot.title = element_text(hjust = .5))
      
      #Test
        leveneTest(mod2, center = mean)
    
    #MEAN 0
      mean(mod2$residuals)
      
  #RESEARCH QUESTION 2
    data2 = data %>% filter(Generator == c("ChatGPT", "Claude", "DeepSeek", "Copilot"))
    mod2 = aov(PercentAI ~ Detector*Generator, data = data2)
    
    #NORMALITY
      #QQ Plot
        ggplot(data = mod2, aes(sample = .resid)) + geom_qq() + stat_qq_line() +
          scale_x_continuous("Expected") + scale_y_continuous("Observed", limits = c(-200, 200))+
          ggtitle("QQ Plot") + theme(plot.title = element_text(hjust = .5))
      
      #tests
        shapiro.test(mod2$residuals)
    
    #VARIENCE
      #Resids v Fitted Values
        ggplot(data = mod2, aes(x = .fitted, y = .resid))+
          geom_point()+
          geom_hline(yintercept = 0)+
          scale_x_continuous("Fitted Values")+
          scale_y_continuous("Residuals", limits = c(-75, 65), breaks = seq(-75, 65, 10))+
          ggtitle("Residuals vs. Fitted Values")+
          theme(plot.title = element_text(hjust = .5))
      
      #Test
        leveneTest(mod2, center = mean)
    
    #MEAN 0
      mean(mod2$residuals)
      
#RESEARCH QUESTION 3
  data3 = as.data.frame(data)
  list = data3[,3]
  newList = c()
  for(i in list){
    if(i == "Student"){}
    else{i = "AI"}
    newList = c(newList, i)
  }
  print(newList)
  data[,3] = newList
  mod3 = aov(PercentAI ~ Generator, data = data)
      
  #NORMALITY
    #QQ Plot
      ggplot(data = mod3, aes(sample = .resid)) + geom_qq() + stat_qq_line() +
        scale_x_continuous("Expected") + scale_y_continuous("Observed", limits = c(-200, 200))+
        ggtitle("QQ Plot") + theme(plot.title = element_text(hjust = .5))
      
    #tests
      shapiro.test(mod3$residuals)
      
  #VARIENCE
    #Resids v Fitted Values
      ggplot(data = mod3, aes(x = .fitted, y = .resid))+
        geom_point()+
        geom_hline(yintercept = 0)+
        scale_x_continuous("Fitted Values")+
        scale_y_continuous("Residuals", limits = c(-75, 65), breaks = seq(-75, 65, 10))+
        ggtitle("Residuals vs. Fitted Values")+
        theme(plot.title = element_text(hjust = .5))
      
    #Test
      leveneTest(mod3, center = mean)
      
#MEAN 0
  mean(mod3$residuals)


#RESEARCH QUESTION 4
  mod4 = aov(PercentAI ~ Prompt, data = data)
      
  #NORMALITY
    #QQ Plot
      ggplot(data = mod4, aes(sample = .resid)) + geom_qq() + stat_qq_line() +
        scale_x_continuous("Expected") + scale_y_continuous("Observed", limits = c(-200, 200))+
        ggtitle("QQ Plot") + theme(plot.title = element_text(hjust = .5))
      
    #tests
      shapiro.test(mod4$residuals)
      
  #VARIENCE
    #Resids v Fitted Values
      ggplot(data = mod4, aes(x = .fitted, y = .resid))+
        geom_point()+
        geom_hline(yintercept = 0)+
        scale_x_continuous("Fitted Values")+
        scale_y_continuous("Residuals", limits = c(-75, 65), breaks = seq(-75, 65, 10))+
        ggtitle("Residuals vs. Fitted Values")+
        theme(plot.title = element_text(hjust = .5))
      
    #Test
      leveneTest(mod4, center = mean)
      
  #MEAN 0
    mean(mod4$residuals)
    
# Overall
    mainMod = aov(PercentAI ~ Prompt*Generator*Detector, data = data)
    summary(mainMod)
     