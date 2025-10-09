
library(tidyverse)
library(car)

data = read_csv("Detection Results.csv")

# Overall
mod = aov(PercentAI ~ Prompt*Generator*Detector, data = data)
summary(mod)

mean(data$PercentAI)^2*150 #Benchmark SS

#Student Written
dataFiltered = data %>% filter(Generator == "Student")
(Averages = aggregate(dataFiltered$PercentAI, 
                      by = list(Prompt = dataFiltered$Prompt,Detector = dataFiltered$Detector), 
                      FUN = mean))

ggplot(Averages, aes(x = Detector, y = x, color = Prompt)) +
  geom_line(aes(group = Prompt), lwd = 1.2) + geom_point() +
  scale_y_continuous("Detected AI %", limits = c(0, 20), breaks = seq(0, 20, 2.5))+
  scale_x_discrete("Detector") + labs(color = "Prompt") +
  theme(text = element_text(size = 16), plot.title = element_text(hjust = .5)) + ggtitle("Student")

#Copilot Written
dataFiltered = data %>% filter(Generator == "Copilot")
(Averages = aggregate(dataFiltered$PercentAI, 
                      by = list(Prompt = dataFiltered$Prompt,Detector = dataFiltered$Detector), 
                      FUN = mean))

ggplot(Averages, aes(x = Detector, y = x, color = Prompt)) +
  geom_line(aes(group = Prompt), lwd = 1.2) + geom_point() +
  scale_y_continuous("Detected AI %", limits = c(40, 100), breaks = seq(40, 100, 10))+
  scale_x_discrete("Detector") + labs(color = "Prompt") +
  theme(text = element_text(size = 16), plot.title = element_text(hjust = .5)) + ggtitle("Copilot")

#ChatGPT Written
dataFiltered = data %>% filter(Generator == "ChatGPT")
(Averages = aggregate(dataFiltered$PercentAI, 
                      by = list(Prompt = dataFiltered$Prompt,Detector = dataFiltered$Detector), 
                      FUN = mean))

ggplot(Averages, aes(x = Detector, y = x, color = Prompt)) +
  geom_line(aes(group = Prompt), lwd = 1.2) + geom_point() +
  scale_y_continuous("Detected AI %", limits = c(20, 100), breaks = seq(20, 100, 10))+
  scale_x_discrete("Detector") + labs(color = "Prompt") +
  theme(text = element_text(size = 16), plot.title = element_text(hjust = .5)) + ggtitle("ChatGPT")

#Claude Written
dataFiltered = data %>% filter(Generator == "Claude")
(Averages = aggregate(dataFiltered$PercentAI, 
                      by = list(Prompt = dataFiltered$Prompt,Detector = dataFiltered$Detector), 
                      FUN = mean))

ggplot(Averages, aes(x = Detector, y = x, color = Prompt)) +
  geom_line(aes(group = Prompt), lwd = 1.2) + geom_point() +
  scale_y_continuous("Detected AI %", limits = c(50, 100), breaks = seq(50, 100, 10))+
  scale_x_discrete("Detector") + labs(color = "Prompt") +
  theme(text = element_text(size = 16), plot.title = element_text(hjust = .5)) + ggtitle("Claude")

#DeepSeek Written
dataFiltered = data %>% filter(Generator == "DeepSeek")
(Averages = aggregate(dataFiltered$PercentAI, 
                      by = list(Prompt = dataFiltered$Prompt,Detector = dataFiltered$Detector), 
                      FUN = mean))

ggplot(Averages, aes(x = Detector, y = x, color = Prompt)) +
  geom_line(aes(group = Prompt), lwd = 1.2) + geom_point() +
  scale_y_continuous("Detected AI %", limits = c(30, 90), breaks = seq(30, 90, 10))+
  scale_x_discrete("Detector") + labs(color = "Prompt") +
  theme(text = element_text(size = 16), plot.title = element_text(hjust = .5)) + ggtitle("DeepSeek")
