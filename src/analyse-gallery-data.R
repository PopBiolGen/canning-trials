library(glmmTMB)


#### To Do ####
# Fix the join
# make a few figures for show and tell

source("src/get-data.R")

dis.gl |> 
  ggplot(mapping = aes(x = Treatment., y = tot.ind, color = Treatment.)) +
  geom_point(position = position_jitter(width = 0.2, height = NULL), size = 2) +
  theme_minimal()

dis.gl |> 
  ggplot(mapping = aes(x = Treatment., y = tot.live, color = Treatment.)) +
  geom_point(position = position_jitter(width = 0.2, height = NULL), size = 2) +
  theme_minimal()

dis.gl |> 
  ggplot(mapping = aes(x = Treatment., y = tot.dead, color = Treatment.)) +
  geom_point(position = position_jitter(width = 0.2, height = NULL), size = 2) +
  theme_minimal()

dis.gl |> 
  ggplot(mapping = aes(x = Treatment., y = tot.larv, color = Treatment.)) +
  geom_point(position = position_jitter(width = 0.2, height = NULL), size = 2) +
  theme_minimal()


joined.data <- left_join(dis.ll, dis.gl) |> 
  mutate(dead.per = tot.dead/X.Holes.in.10cm.section)

# plot dead animals per hole
joined.data |> #### note this join still loses a few data points; need to follow up
  ggplot(mapping = aes(x = Treatment., y = dead.per, color = Treatment.)) +
  geom_point(position = position_jitter(width = 0.2, height = NULL), size = 2) +
  labs(x = "Treatment", y = "Dead beetles per gallery", color = "Treatment") +
  #scale_color_manual(
  #  values = c("1" = "Group Alpha", "2" = "Group Beta", "3" = "Group Gamma", "4" = "something")
  #  labels = c("1" = "Group Alpha", "2" = "Group Beta", "3" = "Group Gamma", "4" = "something")
  #) +
  theme_minimal()
ggsave(filename = "out/dead-beetles-per-hole_Canning-trials.pdf")
# some models
# Fitting a ZIP to the count data
mod.dead.zip <- glmmTMB(tot.dead~Treatment., ziformula = ~Treatment., family = poisson, data = joined.data)
mod.dead.zip.null <- glmmTMB(X.Dead.Beetles~1, ziformula = ~1, family = poisson, data = joined.data)
summary(mod.dead.zip)
anova(mod.dead.zip, mod.dead.zip.null)

# fitting a Binomial to the dead per data
y <- cbind(joined.data$tot.dead, joined.data$X.Holes.in.10cm.section-joined.data$tot.dead)
y[y<0] <- 0 # adjust the one instance of a negative number of failures
ss <- is.finite(y[,1]) # select where there are observations
x <- joined.data$Treatment.[ss]
y <- y[ss,]

mod.dead.per.binom <- glm(y ~ x, family = binomial(link = "logit"))
summary(mod.dead.per.binom) # massive over-inflation

# fitting a ZINB to the dead per data..

mod.dead.per.zinb <- glmmTMB(y ~ x, ziformula = ~ x, family = binomial(link = "logit"))
mod.dead.per.zinb.null <- glmmTMB(y ~ 1, ziformula = ~ 1, family = binomial(link = "logit"))
summary(mod.dead.per.zinb)
anova(mod.dead.per.zinb, mod.dead.per.zinb.null)
