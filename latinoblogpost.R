# Rolando Ortega
# Assimilation blog post code 
# Spring-Fall 2025

setwd("C:/Users/orteg/OneDrive/Desktop/Research Methods")

library(ggplot2)
library(dplyr)
library(coefplot)
library(haven)
library(gridExtra)
library(tidyr)

# load in datasets 
ces <- read.csv("CES24_Common.csv")
ces20 <- read.csv("CES20_Common_OUTPUT_vv.csv")
anes <- read.csv("anes_timeseries_2024_csv_20250808.csv")
cesvv <- read.csv("CCES24_Common_OUTPUT_vv_topost_final.csv")

# create generation and party id variables for anes
anes$generation <- ifelse(anes$V241507 == 4, 1, ifelse(anes$V241506 == 2 | anes$V241506 == 3, 2, ifelse(anes$V241509 > 0, 3, 4)))
anes$pid <- ifelse(anes$V241227x < 0, NA, ifelse(anes$V241227x == 1 | anes$V241227x == 2 | anes$V241227x == 3, 1, ifelse(anes$V241227x == 4, 2, 3)))

# get necessary subsets for Hispanic respondents 
hisplat <- subset(ces, ces$hispanic == 1)
hisplatvv <- subset(cesvv, cesvv$hispanic == 1)
his2020 <- subset(ces20, ces20$hispanic == 1 | ces20$race == 3)
hispanic <- subset(anes, anes$V241501x == 3 & anes$V241387 > 0 & anes$V241386 > 0 & anes$V241184 > 0 & anes$V241463)

# clean generation variables for CES data
hisplat$gen <- ifelse(hisplat$immstat == 1 | hisplat$immstat == 2, 1, hisplat$immstat - 1)
hisplatvv$gen <- ifelse(hisplatvv$immstat == 1 | hisplatvv$immstat == 2, 1, hisplatvv$immstat - 1)
his2020$gen <- ifelse(his2020$immstat == 1 | his2020$immstat == 2, 1, his2020$immstat - 1)

## 2024 CES Issues

# weighted legal status table

leg <- hisplat %>%
  filter(!is.na(gen), !is.na(CC24_323a)) %>%
  group_by(gen, CC24_323a) %>%
  summarise(total_weight = sum(commonweight, na.rm = TRUE)) %>%
  group_by(gen) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Gen")

datleg <- bind_rows(leg) %>%
  rename(Var1 = CC24_323a, Var2 = gen) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2),
                       labels = c("Support", "Oppose")), 
         Var2 = factor(Var2, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datleg

# weighted border wall table

wall <- hisplat %>%
  filter(!is.na(gen), !is.na(CC24_323c)) %>%
  group_by(gen, CC24_323c) %>%
  summarise(total_weight = sum(commonweight, na.rm = TRUE)) %>%
  group_by(gen) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Gen")

datwall <- bind_rows(wall) %>%
  rename(Var1 = CC24_323c, Var2 = gen) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2),
                       labels = c("Support", "Oppose")), 
         Var2 = factor(Var2, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datwall

# weighted daca table

daca <- hisplat %>%
  filter(!is.na(gen), !is.na(CC24_323d)) %>%
  group_by(gen, CC24_323d) %>%
  summarise(total_weight = sum(commonweight, na.rm = TRUE)) %>%
  group_by(gen) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Gen")

datdaca <- bind_rows(daca) %>%
  rename(Var1 = CC24_323d, Var2 = gen) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2),
                       labels = c("Support", "Oppose")), 
         Var2 = factor(Var2, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datdaca

# weighted asylum table 

asy <- hisplat %>%
  filter(!is.na(gen), !is.na(CC24_340f)) %>%
  group_by(gen, CC24_340f) %>%
  summarise(total_weight = sum(commonweight, na.rm = TRUE)) %>%
  group_by(gen) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Gen")

datasy <- bind_rows(asy) %>%
  rename(Var1 = CC24_340f, Var2 = gen) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2),
                       labels = c("Support", "Oppose")), 
         Var2 = factor(Var2, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datasy

# Keep only "Support" for each dataset and add an Issue column
leg_s <- datleg %>% filter(Var1 == "Support") %>% 
  mutate(Issue = "Support legal status for\nundocumented migrants") #1
wall_s <- datwall %>% filter(Var1 == "Oppose") %>% mutate(Issue = "Oppose the border wall") #2
daca_s <- datdaca %>% filter(Var1 == "Support") %>% mutate(Issue = "Support permanent\nresidency for Dreamers") #1
asy_s <- datasy %>% filter(Var1 == "Oppose") %>% mutate(Issue = "Oppose denying asylum") #2

# Combine into one dataframe
all_support <- bind_rows(leg_s, wall_s, daca_s, asy_s)

# Find support at 4th Gen for ordering
order_df <- all_support %>%
  filter(Var2 == "4th Gen") %>%
  arrange(desc(Freq))

# Reorder Issue factor based on 4th Gen support
all_support <- all_support %>%
  mutate(Issue = factor(Issue, levels = order_df$Issue))

# Keep only the first and last generation points for labels
labels_df <- all_support %>%
  filter(Var2 %in% c("1st Gen", "4th Gen"))

# Plot: only Support lines across issues
ggplot(all_support, aes(x = Var2, y = Freq, color = Issue, group = Issue)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  geom_text(data = labels_df,
            aes(label = round(Freq, 0)),  # one decimal place
            hjust = ifelse(labels_df$Var2 == "1st Gen", 1.4, -0.4), 
            vjust = 0,
            size = 3.5,
            show.legend = FALSE) +
  ggtitle("Later generations of Hispanics & Latinos are less likely\nto have liberal stances on various immigration issues",
          subtitle = "% of Hispanics and Latinos who...") +
  labs(color = "", 
       caption = "Source: CES Common Content 2024. Graphed by Rolando Ortega.") +
  scale_color_manual(values = c("Support permanent\nresidency for Dreamers" = "darksalmon", 
                                "Support legal status for\nundocumented migrants" = "burlywood", 
                                "Oppose the border wall" = "tomato3",
                                "Oppose denying asylum" = "coral")) + 
  ylab("") + xlab("Generation") +
  scale_x_discrete(labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")) +
  theme_minimal() +
  theme(legend.title = element_blank(),
        plot.title = element_text(face = "bold"),
        axis.line = element_line(color = "lightgray"),
        axis.ticks = element_line(color = "lightgray"),
        axis.ticks.length = unit(0.1, "cm"),
        legend.position = "bottom") +
  scale_y_continuous(limits = c(0, 100))

## 2020 CES Issues 

# weighted legal status table

leg20 <- his2020 %>%
  filter(!is.na(gen), !is.na(CC20_331a)) %>%
  group_by(gen, CC20_331a) %>%
  summarise(total_weight = sum(commonweight, na.rm = TRUE)) %>%
  group_by(gen) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Gen")

datleg20 <- bind_rows(leg20) %>%
  rename(Var1 = CC20_331a, Var2 = gen) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2),
                       labels = c("Support", "Oppose")), 
         Var2 = factor(Var2, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datleg20

# weighted border wall table

wall20 <- his2020 %>%
  filter(!is.na(gen), !is.na(CC20_442c)) %>%
  group_by(gen, CC20_442c) %>%
  summarise(total_weight = sum(commonweight, na.rm = TRUE)) %>%
  group_by(gen) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Gen")

datwall20 <- bind_rows(wall20) %>%
  rename(Var1 = CC20_442c, Var2 = gen) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2),
                       labels = c("Support", "Oppose")), 
         Var2 = factor(Var2, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datwall20

# weighted daca table

daca20 <- his2020 %>%
  filter(!is.na(gen), !is.na(CC20_350e)) %>%
  group_by(gen, CC20_350e) %>%
  summarise(total_weight = sum(commonweight, na.rm = TRUE)) %>%
  group_by(gen) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Gen")

datdaca20 <- bind_rows(daca20) %>%
  rename(Var1 = CC20_350e, Var2 = gen) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2),
                       labels = c("Support", "Oppose")), 
         Var2 = factor(Var2, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datdaca20

# weighted asylum table

asy20 <- his2020 %>%
  filter(!is.na(gen), !is.na(CC20_442d)) %>%
  group_by(gen, CC20_442d) %>%
  summarise(total_weight = sum(commonweight, na.rm = TRUE)) %>%
  group_by(gen) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Gen")

datasy20 <- bind_rows(asy20) %>%
  rename(Var1 = CC20_442d, Var2 = gen) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2),
                       labels = c("Support", "Oppose")), 
         Var2 = factor(Var2, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datasy

# Keep only "Support" for each dataset and add an Issue column
leg_s20 <- datleg20 %>% filter(Var1 == "Support") %>% 
  mutate(Issue = "Support legal status for\nundocumented migrants") #1
wall_s20 <- datwall20 %>% filter(Var1 == "Oppose") %>% mutate(Issue = "Oppose the border wall") #2
daca_s20 <- datdaca20 %>% filter(Var1 == "Support") %>% mutate(Issue = "Support permanent\nresidency for Dreamers") #1
asy_s20 <- datasy20 %>% filter(Var1 == "Oppose") %>% mutate(Issue = "Oppose denying asylum") #2

# Combine into one dataframe
all_support20 <- bind_rows(leg_s20, wall_s20, daca_s20, asy_s20)

# Find support at 4th Gen for ordering
order_df20 <- all_support20 %>%
  filter(Var2 == "4th Gen") %>%
  arrange(desc(Freq))

# Reorder Issue factor based on 4th Gen support
all_support20 <- all_support20 %>%
  mutate(Issue = factor(Issue, levels = order_df20$Issue))

# Keep only the first and last generation points for labels
labels_df20 <- all_support20 %>%
  filter(Var2 %in% c("1st Gen", "4th Gen"))

# Plot: only Support lines across issues
ggplot(all_support20, aes(x = Var2, y = Freq, color = Issue, group = Issue)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  geom_text(data = labels_df20,
            aes(label = round(Freq, 0)),  # one decimal place
            hjust = ifelse(labels_df20$Var2 == "1st Gen", 1.4, -0.4), 
            vjust = 0,
            size = 3.5,
            show.legend = FALSE) +
  ggtitle("Later generations of Hispanics & Latinos are less likely\nto have liberal stances on various immigration issues",
          subtitle = "% of Hispanics and Latinos in 2020 who...") +
  labs(color = "", 
       caption = "Source: CES Common Content 2020 Graphed by Rolando Ortega.") +
  scale_color_manual(values = c("Support permanent\nresidency for Dreamers" = "darksalmon", 
                                "Support legal status for\nundocumented migrants" = "burlywood", 
                                "Oppose the border wall" = "tomato3",
                                "Oppose denying asylum" = "coral")) + 
  ylab("") + xlab("Generation") +
  scale_x_discrete(labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")) +
  theme_minimal() +
  theme(legend.title = element_blank(),
        plot.title = element_text(face = "bold"),
        axis.line = element_line(color = "lightgray"),
        axis.ticks = element_line(color = "lightgray"),
        axis.ticks.length = unit(0.1, "cm")) +
  scale_y_continuous(limits = c(0, 100))

#ANES immigration sentiment

# GENERAL POP FOR THESE ISSUES
anes$takejobs <- ifelse(anes$V242228 < 1, NA,
                       ifelse(anes$V242228 %in% c(1, 2), 1, 2))

anes$crime <- ifelse(anes$V242229 < 1, NA, anes$V242229)

# % saying immigrants take away jobs (Extremely/Very likely)
overall_jobs <- anes %>%
  filter(!is.na(generation), !is.na(takejobs)) %>%
  group_by(generation, takejobs) %>%
  summarise(total_weight = sum(V240105a, na.rm = TRUE)) %>%
  group_by(generation) %>%
  mutate(prop = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Generation")

# among total population, not broken out by generation

overall_jobs_total <- anes %>%
  filter(!is.na(takejobs)) %>%
  group_by(takejobs) %>%
  summarise(total_weight = sum(V240105a, na.rm = TRUE)) %>%
  mutate(prop = total_weight / sum(total_weight) * 100) %>%
  filter(takejobs == 2) %>%   # "Extremely/Very likely"
  pull(prop)

# % saying immigrants increase crime
overall_crime <- anes %>%
  filter(!is.na(generation), !is.na(crime)) %>%
  group_by(generation, crime) %>%
  summarise(total_weight = sum(V240105a, na.rm = TRUE)) %>%
  group_by(generation) %>%
  mutate(prop = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Generation") 

# among total population, not broken out by generation

overall_crime_total <- anes %>%
  filter(!is.na(crime)) %>%
  group_by(crime) %>%
  summarise(total_weight = sum(V240105a, na.rm = TRUE)) %>%
  mutate(prop = total_weight / sum(total_weight) * 100) %>%
  filter(crime == 1) %>%      # "Increase"
  pull(prop)


# % taking away jobs 

# clean taking away jobs variable
hispanic$takejobs <- ifelse(hispanic$V242228 < 1, NA, 
                            ifelse(hispanic$V242228 == 1 | hispanic$V242228 == 2, 1, 2))

prop.table(table(hispanic$takejobs, hispanic$generation), 2)

# weighted tables 

joba <- hispanic %>%
  filter(!is.na(generation), !is.na(takejobs)) %>%
  group_by(generation, takejobs) %>%
  summarise(total_weight = sum(V240105a, na.rm = TRUE)) %>%
  group_by(generation) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Generation")

datjobs2 <- bind_rows(joba) %>%
  rename(Var1 = takejobs, Var2 = generation) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2),
                       labels = c("Extremely/Very likely", "Somewhat/Not likely")), 
         Var2 = factor(Var2, levels = c(1, 2, 3, 4, NA),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen"))) %>% drop_na(Var1, Var2) 

datjobs2 <- datjobs2 %>%
  mutate(Var1 = factor(Var1, 
                       levels = c("Extremely/Very likely", 
                                  "Somewhat/Not likely")))

datjobs2

# create graph for jobs

labels_df <- datjobs2 %>%
  filter(Var2 %in% c("1st Gen", "4th Gen"))

p2 <- ggplot(datjobs2, aes(x = Var2, y = Freq, color = Var1)) +
  geom_line(aes(group = Var1), size = 1) +
  geom_point(size = 3) +
  geom_text(data = labels_df,
            aes(label = round(Freq, 0)), 
            hjust = ifelse(labels_df$Var2 == "1st Gen", 1.5, -0.5), 
            size = 3.5,
            # color = "black",          
            fontface = "bold") +
  ggtitle("", # Later generations of Hispanics & Latinos are more likely to\nbelieve newer immigrants take away jobs from Americans
          subtitle = "% of Hispanics & Latinos who say it is ___ that immigrants take away jobs") +
  labs(color = "", caption = "Source: ANES 2024 Time Series Study. Graphed by Rolando Ortega") +
  ylab("") + xlab("Generation") +
  scale_color_manual(values = c("Extremely/Very likely" = "darksalmon", "Somewhat/Not likely" = "burlywood")) +
  # scale_fill_manual(values = c("darksalmon", "burlywood", "tomato3", "coral")) + 
  scale_x_discrete(labels = c("1st Gen.", 
                              "2nd Gen.", 
                              "3rd Gen.", 
                              "4th Gen.")) +
  theme_minimal() + 
  theme(legend.title = element_blank(), plot.title = element_text(face = "bold"),
        legend.position = "bottom") +
  scale_y_continuous(limits = c(0, 100)) # +

# % increasing the crime rate

hispanic$V242229 <- ifelse(hispanic$V242229 < 1, NA, hispanic$V242229)

prop.table(table(hispanic$V242229, hispanic$generation), 2)

# weighted tables for crime 

crime <- hispanic %>%
  filter(!is.na(generation), !is.na(V242229)) %>%
  group_by(generation, V242229) %>%
  summarise(total_weight = sum(V240105a, na.rm = TRUE)) %>%
  group_by(generation) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Generation")

datcrime <- bind_rows(crime) %>%
  rename(Var1 = V242229, Var2 = generation) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2, 3),
                       labels = c("Increase", "Decrease", "Have no effect on")), 
         Var2 = factor(Var2, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datcrime

# Keep only the first and last generation points for labels
labels_df <- datcrime %>%
  filter(Var2 %in% c("1st Gen", "4th Gen"))

p1 <- ggplot(datcrime, aes(x = Var2, y = Freq, color = Var1)) +
  geom_line(aes(group = Var1), size = 1) +
  geom_point(size = 3) +
  # geom_bar(stat = "identity",  na.rm = TRUE) +
  # geom_hline(yintercept = overall_crime, linetype = "dashed", color = "black") +
  geom_text(data = labels_df,
            aes(label = round(Freq, 0),
                y = ifelse(Var1 == "Have no effect on" & Var2 == "1st Gen", Freq + 5, 
                           ifelse(Var2 == "Increase" & Var2 == "1st Gen", Freq - 5, Freq))), 
            hjust = ifelse(labels_df$Var2 == "1st Gen", 2.0, -0.7),
            size = 3.5,
            # color = "black",          
            fontface = "bold") +
  ggtitle("Later generations of Hispanics & Latinos are more\nlikely to believe illegal immigrants increase crime\nand take away jobs",
          subtitle = "% of Hispanics & Latinos who believe that illegal immigrants ___ the crime rate") +
  labs(color = "", caption = "") +
  ylab("") + xlab("Generation") +
  scale_color_manual(values = c("Increase" = "darksalmon", "Decrease" = "burlywood", "Have no effect on" = "darkgray")) +
  # scale_fill_manual(values = c("darksalmon", "burlywood", "darkgray")) + 
  scale_x_discrete(labels = c("1st Gen.", 
                              "2nd Gen.", 
                              "3rd Gen.", 
                              "4th Gen.")) +
  theme_minimal() +
  theme(legend.title = element_blank(), plot.title = element_text(face = "bold"),
        legend.position = "bottom") +
  scale_y_continuous(limits = c(0, 100)) # +

# combine the crime and taking away jobs graphs 
grid.arrange(p1, p2, ncol = 1, heights = c(1.1, 1))

# ETHNIC ID
# create white versus hispanic racial identity 
hisplat$whitehisp <- ifelse(hisplat$race == 3, 1, 
                            ifelse(hisplat$race == 1, 2, 3))

# weighed tables 
racid <- hisplat %>%
  filter(!is.na(gen), !is.na(race)) %>%
  group_by(gen, whitehisp) %>%
  summarise(total_weight = sum(commonweight, na.rm = TRUE)) %>%
  group_by(gen) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Generation")

datrac <- bind_rows(racid) %>%
  rename(Var1 = whitehisp, Var2 = gen) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2, 3),
                       labels = c("Hispanic/Latino", "White", "Other")), 
         Var2 = factor(Var2, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datrac

# create graph for racial identity among hispanics 

labels_df <- datrac %>%
  filter(Var2 %in% c("1st Gen", "4th Gen"))

ggplot(datrac, aes(x = Var2, y = Freq, color = Var1)) +
  geom_line(aes(group = Var1), size = 1) +
  geom_point(size = 3) +
  geom_text(data = labels_df,
            aes(label = round(Freq, 0),
                y = ifelse(Var1 == "Hispanic/Latino" & Var2 == "1st Gen", Freq + 0.5, 
                           ifelse(Var1 == "White" & Var2 == "1st Gen", Freq + 3, Freq))), 
            hjust = ifelse(labels_df$Var2 == "1st Gen", 1.7, -0.7),
            size = 3.5,
            # color = "black",          
            fontface = "bold") +
  ggtitle("Third and fourth-generation Latinos are less likely to identify\nas Hispanics or Latinos",
          subtitle = "% of Hispanics and Latinos who identify as...") +
  labs(color = "", caption = "Source: CES Common Content 2024. Graphed by Rolando Ortega") +
  ylab("") + xlab("Generation") +
  scale_color_manual(values = c("Hispanic/Latino" = "salmon", "White" = "tomato3", "Other" = "burlywood")) +
  scale_x_discrete(labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")) +
  theme_minimal()  + 
  theme(legend.title = element_blank(), legend.position = "bottom", plot.title = element_text(face = "bold")) +
  scale_y_continuous(limits = c(0, 90))

prop.test(x = c(0.428 * 1215, 0.514 * 2279), n = c(1215, 2279))

# PARTY ID
# two-party id variable 
hisplat$party2 <- ifelse(hisplat$pid7 < 4, 1,
                         ifelse(hisplat$pid7 > 4, 2,
                                ifelse(hisplat$pid7 == 4, 3, NA)))
# weighted table 
pid2 <- hisplat %>%
  filter(!is.na(gen), !is.na(party2)) %>%
  group_by(gen, party2) %>%
  summarise(total_weight = sum(commonweight, na.rm = TRUE)) %>%
  group_by(gen) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Gen")

datpid2 <- bind_rows(pid2) %>%
  rename(Var1 = party2, Var2 = gen) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2, 3),
                       labels = c("Democrat", "Republican", "Independent")),
         Var2 = factor(Var2, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datpid2

# create graph for ces party id 

labels_df <- datpid2 %>%
  filter(Var2 %in% c("1st Gen", "4th Gen"))

pidces <- ggplot(datpid2, aes(x = Var2, y = Freq, color = Var1)) +
  geom_line(aes(group = Var1), size = 1) +
  geom_point(size = 3) +
  geom_text(data = labels_df,
            aes(label = round(Freq, 0),
                y = ifelse(Var1 == "Democrat" & Var2 == "4th Gen", Freq + 0.5, 
                           ifelse(Var1 == "Republican" & Var2 == "4th Gen", Freq - 2, Freq))), 
            hjust = ifelse(labels_df$Var2 == "1st Gen", 1.5, -0.7),
            size = 3.5,
            # color = "black",          
            fontface = "bold") + 
  ggtitle("Both the CES and ANES show fourth-generation Latinos\nsupport Democrats less",
          subtitle = "% of Hispanics & Latinos who identify as a(n)...") +
  labs(color = "", caption = "Source: CES 2024 Common Content. Graphed by Rolando Ortega") +
  ylab("") + xlab("Generation") +
  scale_color_manual(values = c("Democrat" = "navyblue", "Independent" = "darkseagreen", "Republican" = "salmon")) +
  scale_x_discrete(labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")) +
  theme_minimal() + theme(legend.title = element_blank(), legend.position = "none", 
                          plot.title = element_text(face = "bold")) +
  scale_y_continuous(limits = c(0, 70))

prop.test(x = c(761, 911), n = c(761 + 663 + 318, 911 + 883 + 454))

# anes party id weighed table
pid1 <- hispanic %>%
  filter(!is.na(generation), !is.na(pid)) %>%
  group_by(generation, pid) %>%
  summarise(total_weight = sum(V240105a, na.rm = TRUE)) %>%
  group_by(generation) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100) %>%
  mutate(Group = "Generation")

datpid1 <- bind_rows(pid1) %>%
  rename(Var1 = pid, Var2 = generation) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2, 3),
                                        labels = c("Democrat", "Independent", 
                                                   "Republican")), 
         Var2 = factor(Var2, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datpid1

# anes party id graph

labels_df <- datpid1 %>%
  filter(Var2 %in% c("1st Gen", "4th Gen"))

pidanes <- ggplot(datpid1, aes(x = Var2, y = Freq, color = Var1)) +
  geom_line(aes(group = Var1), size = 1) +
  geom_point(size = 3) +
  geom_text(data = labels_df,
            aes(label = round(Freq, 0),
                y = ifelse(Var1 == "Democrat" & Var2 == "1st Gen", Freq + 0.5, 
                          ifelse((Var1 == "Republican" & Var2 == "4th Gen"), Freq + 2, Freq))), 
            hjust = ifelse(labels_df$Var2 == "1st Gen", 1.7, -0.7),
            size = 3.5,
            # color = "black",          
            fontface = "bold") + 
  ggtitle("") +
  labs(color = "", caption = "Source: ANES 2024 Time Series Study. Graphed by Rolando Ortega") +
  ylab("") + xlab("Generation") +
  scale_color_manual(values = c("Democrat" = "navyblue", "Independent" = "darkseagreen", "Republican" = "salmon")) +
  scale_x_discrete(labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")) +
  theme_minimal() + theme(legend.title = element_blank(), legend.position = "bottom", 
                          plot.title = element_text(face = "bold")) +
  scale_y_continuous(limits = c(0, 70))

prop.test(x = c(76.8, 31.4), n = c(76.8 + 9.03 + 33.8, 31.4 + 7.96 + 32.4))

# combine graphs for ces and anes party id
grid.arrange(pidces, pidanes, ncol = 1, heights = c(1, 1.05))

# validated voters weighted table 
gen_vv <- hisplatvv %>%
  filter(!is.na(gen)) %>%
  group_by(gen) %>%
  summarise(total_weight = sum(vvweight, na.rm = TRUE)) %>%
  # group_by(gen) %>%
  mutate(Freq = total_weight / sum(total_weight) * 100)

datvv <- bind_rows(gen_vv) %>%
  rename(Var1 = gen) %>%
  mutate(Var1 = factor(Var1, levels = c(1, 2, 3, 4),
                       labels = c("1st Gen", "2nd Gen", "3rd Gen", "4th Gen")))

datvv
