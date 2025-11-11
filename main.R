install.packages("ggplot2")
library(ggplot2)
install.packages("dplyr")
library(dplyr)
install.packages("stringr")
library(stringr) #to read the keywords from the data set str_detect

#the file I'll be using is a txt file that's already been filtered to get 
#word clusters with apology in it, it's tab-delimited so I'll use read.delim
df = read.delim("~/Desktop/archive/apology_5gram_filtered.txt", header = FALSE, sep = "\t")

#add column names for ease of process
colnames(df) = c("Phrase", "Year", "Frequency")
#now I believe 3rd and 4th column are the same (frequency) but i don't know why there is a duplicate column
# i won't use it so I'm not naming it

#I will create two keyword lists to help me categorize phrases by checking
#if they contain any of these words
defense_keywords <- c("logic", "defend", "defense", "justify", "justified", "argument", "vindication", "protest", "vindicate", "claim", "assert", "justification", "defendant", "plead",
                      "rebuttal", "dispute", "contradict", "counteract", "warrant", 
                      "advocate", "standby", "reaffirm", "defending")
regret_keywords <- c(
  "sorry", "regret", "regretted", "mistake", "fault", "remorse", "guilt", "shame", 
  "atonement", "forgiveness", "repentance", "sorrow", "repented", "contrition", "remorseful", 
  "penitent", "sorry about", "lament", "regrettable", "deeply regret", 
  "feeling guilty", "guilt-ridden", "remorseful action", "mourn", "repent", "lamented", 
  "self-blame", "confession", "should have", "I wish", "wish I hadn't", "if only", "could've done better", 
  "wish I could", "wish I knew", "missed opportunity", "suffered for", "longing for", "regretfully", 
  "wrongdoing", "I feel bad", "heartbroken", "disappointed", "painful", "ashamed of", "I shouldn't have", 
  "I regret doing", "it's my fault", "wish I was", "wouldn't do it again", "wish it was different", 
  "wish I could turn back time", "feeling remorse", "sorry for", "can't undo", "can't take back", "broken heart", 
  "unsatisfied with", "shouldn't have said", "shouldn't have done", "wish I'd known better", "unhappy with", 
  "second guessing", "lost opportunity", "I feel horrible", "feeling ashamed"
)



# there were words like _END_ so I'm removing them 
df$cleaned_phrase <- gsub("_END_", "", df$Phrase)
df$cleaned_phrase <- gsub("[[:punct:]]", "", df$cleaned_phrase)  # removing punctuation as well
df$cleaned_phrase <- gsub("NOUN|ADP|ADJ|DET|VERB|CONJ|PRT|PRON|ADV", "", df$cleaned_phrase) #removing tags like noun and etc
df$cleaned_phrase <- gsub("\\s+", " ", df$cleaned_phrase) # removing extra spaces if there are any
head(df$cleaned_phrase,50)

#Now I will go over the cleaned_phrase column and see if there are any defense/regret keywords
#if none found, then assigning it Neutral, also making it case insensitive
#collapsing w | as in OR, if any of them is in then define as Regret/Defense
df$Category <- ifelse(
  str_detect(df$cleaned_phrase, paste("\\b", regret_keywords, "\\b", collapse = "|")), 
  "Regret", 
  ifelse(
    str_detect(df$cleaned_phrase, paste("\\b", defense_keywords, "\\b", collapse = "|")), 
    "Defense", 
    "Neutral"
  )
)




#to have a more accurate comparison, I will remove Neutral
df_filtered = df[df$Category != "Neutral", ]


colnames(df_filtered)[4] = "not_used"
#I want to calculate the proportions of the "Defense" and Regret" categories in relation to total frequency of all categories in each year
#Meaning, to compare the usage of defense and regret meanings across years,
#will calculate the proportion of how often defense and regret appear for each year out of all phrases categorized for that year
df_ratio = df_filtered %>%
  #1: group by both year and category to calc the total freq for each cat in each year
  group_by(Year, Category) %>%
  summarize(total = sum(Frequency)) %>%
  #2since we got the totals, now i'll regroup by year to calc the total freq for each year across both categories
  group_by(Year) %>%
  summarize(
    #sum the totals of Defense and Regret categories for each year
    defense_total = sum(total[Category == "Defense"], na.rm = TRUE), 
    regret_total = sum(total[Category == "Regret"], na.rm = TRUE)
  ) %>%
  #3 compute overall total for each year and calc the ratio of defense and regret for each year
  mutate(
    total = defense_total + regret_total,  # Total of both categories for the year
    defense_ratio = defense_total / total,  # Ratio of Defense in that year
    regret_ratio = regret_total / total    # Ratio of Regret in that year
  )

colors()
#to visualize the shift in Defense and Regret Meaning Over Time
ggplot(df_ratio, aes(x = Year, fill = "Category")) +
  geom_area(aes(y = defense_ratio, fill = "Defense"), alpha = 0.4) +  # Filled area for Defense
  geom_area(aes(y = regret_ratio, fill = "Regret"), alpha = 0.4) +    # Filled area for Regret
  ggtitle("Shift in Defense and Regret Meaning Over Time") +
  xlab("Year") +
  ylab("Ratio") +
  theme_minimal() + 
  scale_fill_manual(values = c("Defense" = "cyan3", "Regret" = "darkmagenta"))

#for t-test i will dvide it to two parts 
early_years <- df_ratio %>% filter(Year < 1850)
modern_years <- df_ratio %>% filter(Year >= 1950)  


#regret
cor_result <- cor.test(df_ratio$Year, df_ratio$regret_ratio)
print(cor_result)

ggplot(df_ratio, aes(x = Year, y = regret_ratio)) +
  geom_smooth(method = "loess", color = "darkmagenta", fill = "wheat4", se = TRUE ) +
  ggtitle("Trend of Regret Ratio Over Time",
          subtitle = "Locally Estimated Scatterplot Smoothing") +
  xlab("Year") +
  ylab("Regret Ratio") +
  theme_minimal()

ggplot(df_ratio, aes(x = Year, y = regret_ratio)) +
  geom_smooth(method = "lm", color = "darkmagenta", fill = "wheat4", se = TRUE ) +
  ggtitle("Trend of Regret Ratio Over Time", 
          subtitle = "Linear Model") +
  xlab("Year") +
  ylab("Regret Ratio") +
  theme_minimal()

t_test_result <- t.test(early_years$regret_ratio, modern_years$regret_ratio, alternative = "less")  
print(t_test_result)
summary(t_test_result)

lm_result <- lm(regret_ratio ~ Year, data = df_ratio)
summary(lm_result) 

#defense
cor_defense <- cor.test(df_ratio$Year, df_ratio$defense_ratio)
print(cor_defense)

ggplot(df_ratio, aes(x = Year, y = defense_ratio)) +
  geom_smooth(method = "loess", color = "cyan3", fill = "wheat4", se = TRUE ) +
  ggtitle("Trend of Defense Ratio Over Time",
          subtitle = "Locally Estimated Scatterplot Smoothing") +
  xlab("Year") +
  ylab("Defense Ratio") +
  theme_minimal()

ggplot(df_ratio, aes(x = Year, y = defense_ratio)) +
  geom_smooth(method = "lm", color = "cyan3", fill = "wheat4", se = TRUE ) +
  ggtitle("Trend of Defense Ratio Over Time", 
          subtitle = "Linear Model") +
  xlab("Year") +
  ylab("Defense Ratio") +
  theme_minimal()

t_test_defense <- t.test(early_years$defense_ratio, modern_years$defense_ratio, alternative = "greater")
print(t_test_defense)

lm_defense <- lm(defense_ratio ~ Year, data = df_ratio)
summary(lm_defense) #lm nice to have 0.1 normal other stuff affects as well

df_ratio$TimePeriod <- cut(df_ratio$Year, 
                           breaks = c(-Inf, 1800, 1850, 1900, 1950, 2000, Inf), 
                           labels = c("Pre-1800", "1800-1850", "1850-1900", "1900-1950", "1950-2000", "2000+"))

ggplot(df_ratio, aes(x = TimePeriod, y = regret_ratio, fill = "Regret")) +
  geom_boxplot(fill = "magenta3") +
  ggtitle("Distribution of Regret Ratio Across Time Periods") +
  stat_summary(fun = mean, geom = "point", shape = 4, size = 3, color = "black", stroke = 1.5) + #wanted to add the mean cross
  xlab("Time Period") + 
  ylab("Regret Ratio") +
  theme_minimal() +
  theme(legend.position = "none") #dont need the legend

ggplot(df_ratio, aes(x = TimePeriod, y = defense_ratio, fill = "Defense")) +
  geom_boxplot(fill = "cyan3") +
  ggtitle("Distribution of Defense Ratio Across Time Periods") +
  stat_summary(fun = mean, geom = "point", shape = 4, size = 3, color = "black", stroke = 1.5) + 
  xlab("Time Period") + 
  ylab("Defense Ratio") +
  theme_minimal() +
  theme(legend.position = "none")

anova_result <- aov(defense_ratio ~ TimePeriod, data = df_ratio)
summary(anova_result)

tukey_result <- TukeyHSD(anova_result)
tukey_result

anova_result_regret <- aov(regret_ratio ~ TimePeriod, data = df_ratio)
summary(anova_result_regret)

tukey_result_regret <- TukeyHSD(anova_result_regret)
tukey_result_regret



