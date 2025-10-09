# Overall
mod = aov(PercentAI ~ Prompt*Generator*Detector, data = data)
summary(mod)