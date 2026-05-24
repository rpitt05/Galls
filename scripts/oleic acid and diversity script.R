#4.23.25 oleic acid analysis by chatgpt and Rachel


df <- read.csv("./Data/4.23.25_oleic_acid.csv")
df


library(ggplot2)
library(tidyverse)

library(tidyverse)

df_065 <- tribble(
  ~Gall, ~Treatment, ~Rep, ~Day2, ~Day3, ~Day4,
  "Gall_06.5", "a", 1, 6, 6, 5.5,
  "Gall_06.5", "b", 1, 6.5, 6.5, 5.5,
  "Gall_06.5", "c", 1, 7, 6, 6,
  "Gall_06.5", "d", 1, 7, 5.5, 5.5,
  "Gall_06.5", "e", 1, 6, 4.5, 5,
  "Gall_06.5", "a", 2, 6, 5.5, 5.5,
  "Gall_06.5", "b", 2, 8.5, 8.5, 5.5,
  "Gall_06.5", "c", 2, 6, 6, 6,
  "Gall_06.5", "d", 2, 6.5, 6, 5,
  "Gall_06.5", "e", 2, 5.5, 5, 4.5,
  "Gall_06.5", "a", 3, 6, 5.5, 5.5,
  "Gall_06.5", "b", 3, 8.5, 8.5, 8.5,
  "Gall_06.5", "c", 3, 6, 6, 5.5,
  "Gall_06.5", "d", 3, 6, 5.5, 5,
  "Gall_06.5", "e", 3, 5.5, 4.5, 4.5
)

labels <- c(a = "0.7%", b = "1.4%", c = "2.0%", d = "Tween control", e = "- control")

df_065 %>%
  pivot_longer(cols = starts_with("Day"), names_to = "Day", values_to = "Area") %>%
  filter(Day == "Day2") %>%
  group_by(Treatment) %>%
  summarise(mean_area = mean(Area), sd_area = sd(Area), .groups = 'drop') %>%
  ggplot(aes(x = Treatment, y = mean_area, fill = Treatment)) +
  geom_bar(stat = "identity", width = 0.7) +
  geom_errorbar(aes(ymin = mean_area - sd_area, ymax = mean_area + sd_area), width = 0.2) +
  scale_x_discrete(labels = labels) +
  labs(
    title = "Aureobasidium Disk Diffusion Assay",
    x = "Oleic Acid Treatment",
    y = "Average Area (mm²)"
  ) +
  theme_minimal()


df_025 <- tribble(
  ~Gall, ~Treatment, ~Rep, ~Day2, ~Day3, ~Day4,
  "Gall_02.5", "a", 1, 20, 19, 18,
  "Gall_02.5", "b", 1, 9, 9.5, 9,
  "Gall_02.5", "c", 1, 16.5, 16, 13.5,
  "Gall_02.5", "d", 1, 0, 0, 0,
  "Gall_02.5", "e", 1, 0, 0, 0,
  "Gall_02.5", "a", 2, 7, 6, 0,
  "Gall_02.5", "b", 2, 13.5, 10.5, 9.5,
  "Gall_02.5", "c", 2, 9, 7.5, 7,
  "Gall_02.5", "d", 2, 0, 0, 0,
  "Gall_02.5", "e", 2, 0, 0, 0,
  "Gall_02.5", "a", 3, 15, 7, 14,
  "Gall_02.5", "b", 3, 14.5, 14.5, 15,
  "Gall_02.5", "c", 3, 15.5, 7, 13.5,
  "Gall_02.5", "d", 3, 9, 10.5, 9.75,
  "Gall_02.5", "e", 3, 0, 0, 0
)

df_025 %>%
  pivot_longer(cols = starts_with("Day"), names_to = "Day", values_to = "Area") %>%
  filter(Day == "Day2") %>%
  group_by(Treatment) %>%
  summarise(mean_area = mean(Area), sd_area = sd(Area), .groups = 'drop') %>%
  ggplot(aes(x = Treatment, y = mean_area, fill = Treatment)) +
  geom_bar(stat = "identity", width = 0.7) +
  geom_errorbar(aes(ymin = mean_area - sd_area, ymax = mean_area + sd_area), width = 0.2) +
  scale_x_discrete(labels = labels) +
  labs(
    title = "Microsphaeropsis Disk Diffusion Assay",
    x = "Oleic Acid Treatment",
    y = "Average Area (mm²)"
  ) +
  theme_minimal()


df_075 <- tribble(
  ~Gall, ~Treatment, ~Rep, ~Day2, ~Day3, ~Day4,
  "Gall_07.5", "a", 1, 0, 0, 0,
  "Gall_07.5", "b", 1, 0, 0, 0,
  "Gall_07.5", "c", 1, 0, 0, 0,
  "Gall_07.5", "d", 1, 0, 0, 0,
  "Gall_07.5", "e", 1, 0, 0, 0,
  "Gall_07.5", "a", 2, 0, 0, 0,
  "Gall_07.5", "b", 2, 0, 0, 0,
  "Gall_07.5", "c", 2, 0, 0, 0,
  "Gall_07.5", "d", 2, 0, 0, 0,
  "Gall_07.5", "e", 2, 0, 0, 0,
  "Gall_07.5", "c", 3, 0, 0, 0
)

df_075 %>%
  pivot_longer(cols = starts_with("Day"), names_to = "Day", values_to = "Area") %>%
  filter(Day == "Day2") %>%
  group_by(Treatment) %>%
  summarise(mean_area = mean(Area), sd_area = sd(Area), .groups = 'drop') %>%
  ggplot(aes(x = Treatment, y = mean_area, fill = Treatment)) +
  geom_bar(stat = "identity", width = 0.7) +
  geom_errorbar(aes(ymin = mean_area - sd_area, ymax = mean_area + sd_area), width = 0.2) +
  scale_x_discrete(labels = labels) +
  labs(
    title = "Trichoderma Disk Diffusion Assay",
    x = "Oleic Acid Treatment",
    y = "Average Area (mm²)"
  ) +
  theme_minimal()


#Diversity data:
# Step 1: Create the data
unique_isolates <- tribble(
  ~Gall, ~Gall_body, ~Kapello,
  "Gall 2", 0, 3,
  "Gall 3", 0, 5,
  "Gall 4", 2, 2,
  "Gall 5", 0, 3,
  "Gall 6", 2, 4,
  "Gall 7", 1, 2,
  "Gall 8", 2, 4
)

# Step 2: Reshape the data to long format
long_data <- unique_isolates %>%
  pivot_longer(cols = c(Gall_body, Kapello), names_to = "Structure", values_to = "Isolates")

# Optional: Add mock error values (e.g. ±0.5) if real ones aren't available
long_data <- long_data %>%
  mutate(sd = 0.5)  # Replace this with real SD values if available

# Step 3: Plot
ggplot(long_data, aes(x = Gall, y = Isolates, fill = Structure)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8))  +
  labs(
    title = "Unique isolates found in each gall",
    y = "Unique Isolates"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("Gall_body" = "#1F78B4", "Kapello" = "#E41A1C"))


data <- data.frame(
  Category = c("Gall body", "Kapello", "Oak leaves"),
  Isolates = c(7, 17, 19)
)

# Create the bar plot
ggplot(data, aes(x = Category, y = Isolates, fill = Category)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("Gall body" = "#1F78B4", "Kapello" = "#E41A1C", "Oak leaves" = "#4CAF50")) +
  labs(title = "Unique isolates found overall", y = "Unique Isolates") +
  theme_minimal()
