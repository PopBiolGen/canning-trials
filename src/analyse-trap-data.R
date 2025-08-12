source("src/get-data.R")

post.treat <- inject.data$`Date of Injection`[1]
trap.data$post.treat <- trap.data$date > post.treat

# is there a time by treatment interaction
simple.model <- lm(value~treatment*post.treat, data = trap.data)
summary(simple.model)
anova(simple.model)

summ.dat <- trap.data |> 
  group_by(date, treatment) |> 
  summarise(mean.count = mean(value),
            sd.count = sd(value),
            count = n(),
            se = sd.count/sqrt(count)) |>
  mutate(date.jitter = date+sample.int(n()),
         Treatment = c("Mix 1", "Mix 2", "Mix 3", "Control")[treatment]) 


ggplot(data = summ.dat, aes(x = date.jitter, y = mean.count, color = Treatment)) +
  geom_point() +
  geom_line() +
  geom_errorbar(aes(ymin = mean.count-se, ymax = mean.count+se), width = 0.2) +
  geom_vline(xintercept = post.treat+4, lty = 2) +
  labs(x = "Date", y = "Mean beetles per trap")
ggsave(filename = "out/canning-trial-trap-data.pdf")

## To do:
# 1. remove Xyloberinuses
# 2. estimate of when capsule effect happen (the lag) (Matt's data or broken arima model thingy)
# 3. Poisson regression
# 4. spatial random effects
# 5. A nice graph! [Done]
# 6. Matt to check treatment assignations [Done, and adjusted per email on 26 May 2025]
# 7. GPS locations of of each trap..