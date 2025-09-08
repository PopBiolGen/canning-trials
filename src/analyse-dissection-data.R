library(glmmTMB)

source("src/get-data.R")

#### Limb level data ####

# Quick data checks and explore
table(dis.ll$Group., dis.ll$Treatment.)
table(dis.ll$Group., dis.ll$Treatment., dis.ll$Sample.)
table(dis.ll$Sample., dis.ll$Limb.ID)

hist(dis.ll$X.Holes.in.10cm.section)
hist(log(dis.ll$X.Holes.in.10cm.section))

hist(dis.ll$X.Live.Beetles)
hist(dis.ll$X.Dead.Beetles)

# Data transformations
dis.ll <- dis.ll |> 
  mutate(ln.holes = log(X.Holes.in.10cm.section),
         ln.live = log(X.Live.Beetles),
         ln.dead = log(X.Dead.Beetles),
         live = (X.Live.Beetles>0),
         dead = (X.Dead.Beetles>0),
         total = X.Live.Beetles+X.Dead.Beetles,
         live.per = X.Live.Beetles/X.Holes.in.10cm.section,
         dead.per = X.Dead.Beetles/X.Holes.in.10cm.section,
         success.holes = X.Dead.Beetles,
         failure.holes = X.Holes.in.10cm.section - X.Dead.Beetles)

# plot response by treatment
ggplot(data = dis.ll, mapping = aes(x = Treatment., y = ln.holes, color = Treatment.)) +
  geom_point(position = position_jitter(width = 0.2, height = NULL), size = 2) +
  theme_minimal()

ggplot(data = dis.ll, mapping = aes(x = Treatment., y = X.Live.Beetles, color = Treatment.)) +
  geom_point(position = position_jitter(width = 0.2, height = NULL), size = 2) +
  theme_minimal()

ggplot(data = dis.ll, mapping = aes(x = Treatment., y = X.Dead.Beetles, color = Treatment.)) +
  geom_point(position = position_jitter(width = 0.2, height = NULL), size = 2) +
  theme_minimal()

ggplot(data = dis.ll, mapping = aes(x = Treatment., y = dead.per, color = Treatment.)) +
  geom_point(position = position_jitter(width = 0.2, height = NULL), size = 2) +
  labs(x = "Treatment group",
       y = "Dead beetles per hole"
       color = "Treatment group")
  theme_minimal()
ggsave(filename = "out/dead-beetles-per-hole.png", width = 16, height = 10, units = "cm", dpi = 300)


# Some initial models
mod.holes <- lm(ln.holes ~ Treatment., data = dis.ll)
summary(mod.holes)
anova(mod.holes)

mod.dead <- lm(X.Dead.Beetles~Treatment., data = dis.ll)
summary(mod.dead)
plot(mod.dead)
anova(mod.dead)

mod.dead.per <- lm(dead.per~Treatment., data = dis.ll)
summary(mod.dead.per)
plot(mod.dead.per)
anova(mod.dead.per)

# Fitting a ZIP to the count data

mod.dead.zip <- glmmTMB(X.Dead.Beetles~Treatment., ziformula = ~Treatment., family = poisson, offset = ln.holes, data = dis.ll)
mod.dead.zip.null <- glmmTMB(X.Dead.Beetles~1, ziformula = ~1, family = poisson, offset = ln.holes, data = dis.ll)
summary(mod.dead.zip)
anova(mod.dead.zip, mod.dead.zip.null)

# fitting a Binomial to the dead per data
y <- cbind(dis.ll$success.holes, dis.ll$failure.holes)
y[y<0] <- 0 # adjust the one instance of a negative number of failures
ss <- is.finite(y[,1]) # select where there are observations
x <- dis.ll$Treatment.[ss]
y <- y[ss,]

mod.dead.per.binom <- glm(y ~ x, family = binomial(link = "logit"))
summary(mod.dead.per.binom) # massive over-inflation

# fitting a ZINB to the dead per data..

mod.dead.per.zinb <- glmmTMB(y ~ x, ziformula = ~ x, family = binomial(link = "logit"))
mod.dead.per.zinb.null <- glmmTMB(y ~ 1, ziformula = ~ 1, family = binomial(link = "logit"))
summary(mod.dead.per.zinb)
anova(mod.dead.per.zinb, mod.dead.per.zinb.null)
                        