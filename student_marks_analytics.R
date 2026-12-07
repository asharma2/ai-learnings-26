# Dataset 6 - Complete R Assignment
# Packages
library(dplyr)
library(ggplot2)

input_file <- "~/Downloads/Dataset_6_Corrupted-Dataset_6_Corrupted.csv"
if (!file.exists(input_file)) stop('Place the original CSV in the current working directory.')
df <- read.csv(input_file, stringsAsFactors = FALSE, na.strings = c('', 'NA'))
dir.create('figures', showWarnings = FALSE)

cat('\nPART A - Q1: Dimensions, structure, names, summary\n')
print(dim(df)); 
str(df); 
print(names(df)); 
print(summary(df))


cat('\nPART A - Q2: Missing values\n'); 
print(colSums(is.na(df)))

cat('\nPART A - Q3: Duplicate observations\n')
duplicates <- df[duplicated(df) | duplicated(df, fromLast = TRUE), , drop = FALSE]
print(duplicates); cat('Extra duplicate rows:', sum(duplicated(df)), '\n')
write.csv(duplicates, '~/Downloads/duplicate_observations.csv', row.names = FALSE)

# PART A - Q4: Remove exact duplicate rows first, then impute numerical means.
clean <- distinct(df)
# Normalize inconsistent capitalization before grouping (Online, ONLINE, online).
clean$Study_Mode <- trimws(tolower(clean$Study_Mode))
clean$Study_Mode[clean$Study_Mode == 'online'] <- 'Online'
clean$Study_Mode[clean$Study_Mode == 'classroom'] <- 'Classroom'
numeric_columns <- c('Study_Hours', 'Practice_Tests', 'Sleep_Hours', 'Marks')
for (nm in numeric_columns) {
  if (all(is.na(clean[[nm]]))) stop(paste('Entire column is missing:', nm))
  clean[[nm]][is.na(clean[[nm]])] <- mean(clean[[nm]], na.rm = TRUE)
}
# Study_Mode is categorical: use most frequent non-missing category (mode).
valid_modes <- clean$Study_Mode[!is.na(clean$Study_Mode) & trimws(clean$Study_Mode) != '']
if (!length(valid_modes)) stop('Study_Mode has no nonmissing categories')
mode_counts <- sort(table(valid_modes), decreasing = TRUE)
most_common_mode <- names(mode_counts)[1]
clean$Study_Mode[is.na(clean$Study_Mode) | trimws(clean$Study_Mode) == ''] <- most_common_mode
cat('\nPART A - Q4: Cleaned dimensions\n'); print(dim(clean))
print(colSums(is.na(clean)))
write.csv(clean, '~/Downloads/Dataset_6_Cleaned.csv', row.names = FALSE)

cat('\nPART B - Q1: Above-median marks and >5 study hours\n')
selected <- clean %>% filter(Marks > median(Marks), Study_Hours > 5) %>%
  select(Student_ID, Study_Hours, Marks)
print(selected); write.csv(selected, 'above_median_students.csv', row.names = FALSE)

cat('\nPART B - Q2: Performance categories\n')
clean <- clean %>% mutate(Performance_Level = case_when(
  Marks >= 75 ~ 'High', Marks >= 50 ~ 'Average', TRUE ~ 'Low'
))
print(table(clean$Performance_Level))
write.csv(clean, '~/Downloads/Dataset_6_Cleaned_With_Performance.csv', row.names = FALSE)

cat('\nPART B - Q3: Study mode comparison\n')
mode_stats <- clean %>% group_by(Study_Mode) %>%
  summarise(Students = n(), Average_Marks = mean(Marks), SD_Marks = sd(Marks), .groups = 'drop') %>%
  arrange(desc(Average_Marks))
print(mode_stats)
cat('Highest mean study mode:', mode_stats$Study_Mode[1], '\n')
write.csv(mode_stats, '~/Downloads/Study_mode_summary.csv', row.names = FALSE)

# PART C - Q1: Histograms
for (nm in c('Marks', 'Study_Hours', 'Practice_Tests', 'Sleep_Hours')) {
  p <- ggplot(clean, aes(x = .data[[nm]])) +
    geom_histogram(bins = 15, fill = '#3579A8', color = 'white') +
    labs(title = paste('Distribution of', nm), x = nm, y = 'Number of students') + theme_minimal(base_size = 12)
  print(p); ggsave(paste0('~/Downloads/figures/hist_', nm, '.png'), p, width = 7, height = 4.5, dpi = 160)
}
# PART C - Q2: Boxplot
p <- ggplot(clean, aes(x = Study_Mode, y = Marks, fill = Study_Mode)) +
  geom_boxplot(alpha = .75) + labs(title = 'Marks by Study Mode', x = 'Study mode', y = 'Marks') +
  theme_minimal(base_size = 12) + guides(fill = 'none')
print(p); ggsave('~/Downloads/figures/boxplot_Marks_by_Mode.png', p, width = 7, height = 4.5, dpi = 160)
cat('\nBoxplot five-number summaries by mode\n')
print(clean %>% group_by(Study_Mode) %>% summarise(Median = median(Marks), Q1 = quantile(Marks, .25), 
                                                   Q3 = quantile(Marks, .75), Min = min(Marks), Max = max(Marks), .groups = 'drop'))


# PART C - Q3: 3 numeric scatter plots, plus categorical fourth predictor
for (nm in c('Study_Hours', 'Practice_Tests', 'Sleep_Hours')) {
  p <- ggplot(clean, aes(x = .data[[nm]], y = Marks)) +
    geom_point(alpha = .65, color = '#3579A8') + geom_smooth(method = 'lm', se = TRUE, color = '#D25D43') +
    labs(title = paste('Marks vs', nm), x = nm, y = 'Marks') + theme_minimal(base_size = 12)
  print(p); ggsave(paste0('~/Downloads/figures/scatter_Marks_vs_', nm, '.png'), p, width = 7, height = 4.5, dpi = 160)
}
# Study_Mode is categorical, so use a jittered categorical scatter plot.
p <- ggplot(clean, aes(x = Study_Mode, y = Marks, color = Study_Mode)) +
  geom_jitter(width = .16, height = 0, alpha = .65) +
  labs(title = 'Marks vs Study Mode (categorical scatter)', x = 'Study mode', y = 'Marks') +
  theme_minimal(base_size = 12) + guides(color = 'none')
print(p); ggsave('~/Downloads/figures/scatter_Marks_vs_Study_Mode.png', p, width = 7, height = 4.5, dpi = 160)

# PART D: No mean(), sum(), length(), etc. inside the custom function.
my_mean <- function(x) {
  total <- 0; count <- 0
  for (value in x) {
    if (is.na(value)) next
    total <- total + value
    count <- count + 1
  }
  if (count == 0) stop('No valid numeric values')
  total / count
}
values <- c(26, 78, 95, 53, 82, 63, 35)
cat('\nPART D: Custom mean =', my_mean(values), '\n')
