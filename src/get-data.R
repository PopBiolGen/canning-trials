library(tidyverse)
library(readxl)

##### Trap Data #####

trap.path <- file.path(Sys.getenv("DATA_PATH"), "Canning-trials/PSHB_Trial_Data.xlsx")
trap.data <- read_xlsx(path = trap.path, sheet = "Trap Details", range = "A1:BF17")
names(trap.data) <- make.names(names(trap.data))

trap.data <- select(trap.data, id = Trap_ID, 
                    install.date = Trap.Installed, 
                    treatment = Treatment,
                    Base.Line,
                    contains("Total"))

review.dates <- c("2024-11-20", 
                  "2024-12-02", 
                  "2024-12-20", 
                  "2025-01-03", 
                  "2025-01-15", 
                  "2025-01-29", 
                  "2025-02-12", 
                  "2025-02-26", 
                  "2025-03-13", 
                  "2025-04-04", 
                  "2025-04-16", 
                  "2025-05-01", 
                  "2025-05-15")
names(trap.data)[4:16] <- review.dates

trap.data <- pivot_longer(data = trap.data, cols = 4:16) |>
  mutate(date = as.Date(name)) |>
  select(-name) |>
  mutate(treatment = as.factor(treatment))


inject.data <- read_xlsx(path = trap.path, sheet = "Injection data", range = "A2:H194") |>
  filter(!is.na(Group)) |>
  filter(!grepl("Group", Group) & !grepl("Added by DPIRD", Group))

inject.data$`Date of Injection` <- as.Date("2024-12-22") # close enough for now given weird arse excel import of dates.


##### Dissection Data #####

dis.path <- file.path(Sys.getenv("DATA_PATH"), "Canning-trials/Copy-of-Dissection-Details-copy_2025-08-12.xlsx")

# Limb-level data
dis.ll <- read_xlsx(path = dis.path, sheet = "Limb-Level", range = "A1:L57")
names(dis.ll) <- gsub(pattern = "\\.\\.", replacement = ".", make.names(names(dis.ll)))

dis.ll <- dis.ll |> 
  filter(is.finite(Limb.ID )) |> 
  mutate(Est.Height.m. = as.numeric(gsub("m", "", Est.Height.m.)),
         Dia.Sample.mm. = as.numeric(gsub("mm", "", Dia.Sample.mm.)),
         X.Live.Beetles = as.numeric(gsub("?", "", X.Live.Beetles)),
         X.Dead.Beetles = as.numeric(gsub(" hatched pupae", "", X.Dead.Beetles)),
         Treatment. = as.factor(Treatment.))


# Gallery-level data
dis.gl <- read_xlsx(path = dis.path, sheet = "Gallery-Level", range = "A1:N236")
names(dis.gl) <- gsub(pattern = "\\.\\.", replacement = ".", make.names(names(dis.gl)))

dis.gl <- dis.gl |> 
  filter(is.finite(Limb.ID )) |> 
  group_by(Tree.ID.VT.DPIRD.ID, Treatment., Group., Limb.ID, Sample.) |> 
  select(X.Live.Beetles, X.Dead.Beetles, X.Larvae, X.Pupae) |> 
  summarise(tot.live = sum(X.Live.Beetles), tot.dead = sum(X.Dead.Beetles), tot.larv = sum(X.Larvae), tot.pup = sum(X.Pupae)) |> 
  mutate(tot.ind = tot.live+tot.dead+tot.larv+tot.pup, Treatment. = as.factor(Treatment.))
