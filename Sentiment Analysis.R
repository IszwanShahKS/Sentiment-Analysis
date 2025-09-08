#####################################
########## Part 2: Task 3 ###########
#####################################

################
#1. Load library
################
install.packages("patchwork")
install.packages("textdata")
library(tm) # for text mining
library(syuzhet) # for sentiment analysis
library(ggplot2) # for plotting graphs
library(dplyr)
library(RColorBrewer)
library(tidyverse)
library(tidytext)
library(patchwork)
library(textdata)

########################################
#2. Load dataset & Preprocessing Dataset
########################################
# Data is extracted from youtube using "Comment Exporter For Youtube" Chrome extension
# website: https://www.youtube.com/watch?v=GzWyEvDKWUY&t=4s
# Extracted on 14 Jun 2025

comment <- read.csv("171-Instability-of-Trumps-tariffs-not-bringing-jobs-back-or-helping-industries-Nichols_2025-06-14T19-51-15-195Z.csv",
                    sep = ";")

# Choose column 2 only (reviews)
comment <- subset(comment, select = c(2))

# Remove header
colnames(comment)[] <- ""

#####################
#3. Convert to Corpus
#####################

comment.vc <- VCorpus(VectorSource(comment))
inspect(comment.vc)
sapply(comment.vc, as.character)

#########################
#4. Corpus Pre-processing
#########################

#(i) Remove numbers

comment.vc1 <- tm_map(comment.vc, removeNumbers)
inspect(comment.vc1)
sapply(comment.vc1, as.character)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

#(ii) Remove punctuation

comment.vc2 <- tm_map(comment.vc1, removePunctuation)
inspect(comment.vc2)
sapply(comment.vc2, as.character)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

#(iii) Remove stopwords

comment.vc3 <- tm_map(comment.vc2, removeWords, stopwords("en"))
inspect(comment.vc3)
sapply(comment.vc3, as.character)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

#(iv) Remove whitespace

comment.vc4 <- tm_map(comment.vc3, stripWhitespace)
inspect(comment.vc4)
sapply(comment.vc4, as.character)

########################################
#5.Convert back from corpus to Character
########################################

comment.text <- sapply(comment.vc4, as.character)

##########
#6.Lexicon
##########

#(i). Syuzhet method

comment.syuzhet <- get_sentiment(comment.text, method="syuzhet")

comment.syuzhet <- round(comment.syuzhet, 2)

summary(comment.syuzhet)

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #

#(ii). Bing method

comment.bing <- get_sentiment(comment.text, method="bing")

summary(comment.bing)

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #

#(iii). afinn method

comment.afinn <- get_sentiment(comment.text, method="afinn")

summary(comment.afinn)

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #

#(iv). nrc method

comment.nrc <- get_sentiment(comment.text, method="nrc")

summary(comment.nrc)

###################################
#6(A) Comparing All Lexicon methods
###################################

comment.df <- data.frame(reviews = comment.text, stringsAsFactors = FALSE)

colnames(comment.df)[1] <- "review"

comment.df$syuzhet <- comment.syuzhet

comment.df$bing <- comment.bing

comment.df$afinn <- comment.afinn

comment.df$nrc <- comment.nrc

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #

comment.sign.df <- data.frame(reviews = comment.text, stringsAsFactors = FALSE)

colnames(comment.sign.df)[1] <- "review"

comment.sign.df$syuzhet <- sign(comment.syuzhet)

comment.sign.df$bing <- sign(comment.bing)

comment.sign.df$afinn <- sign(comment.afinn)

comment.sign.df$nrc <- sign(comment.nrc)

###################################
#6(B) Visualize Lexicon Comparison
###################################

library(reshape2)

# Prepare matrix format
heat_data <- comment.sign.df %>%
  mutate(review_id = row_number()) %>%
  select(review_id, syuzhet, bing, afinn, nrc) %>%
  pivot_longer(cols = -review_id, names_to = "lexicon", values_to = "score")

# Ensure every combination exists
#1-30
heat_data_30 <- heat_data %>%
  filter(review_id <= 30) %>%
  complete(review_id = 1:30, lexicon, fill = list(score = 0))

#31-60
heat_data_60 <- heat_data %>%
  filter(review_id > 30 & review_id <= 60) %>%
  complete(review_id = 31:60, lexicon, fill = list(score = 0))

#61-90
heat_data_90 <- heat_data %>%
  filter(review_id > 60 & review_id <= 90) %>%
  complete(review_id = 61:90, lexicon, fill = list(score = 0))

#91-120
heat_data_120 <- heat_data %>%
  filter(review_id > 90 & review_id <= 120) %>%
  complete(review_id = 91:120, lexicon, fill = list(score = 0))

#121-150
heat_data_150 <- heat_data %>%
  filter(review_id > 120 & review_id <= 150) %>%
  complete(review_id = 121:150, lexicon, fill = list(score = 0))

#151-180
heat_data_180 <- heat_data %>%
  filter(review_id > 150 & review_id <= 180) %>%
  complete(review_id = 151:180, lexicon, fill = list(score = 0))


# Plot heatmap
# Create plot for heat_data_30
p1 <- ggplot(heat_data_30, aes(x = lexicon, y = factor(review_id), fill = score)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(score, 2)), size = 4, color = "wheat") +
  scale_fill_gradientn(colors = c("darkred", "lightyellow", "darkgreen"),
                       name = "Sentiment Score") +
  labs(x = "Lexicon", y = "Review ID") +
  theme_minimal() +
  coord_fixed() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Create plot for heat_data_60
p2 <- ggplot(heat_data_60, aes(x = lexicon, y = factor(review_id), fill = score)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(score, 2)), size = 4, color = "wheat") +
  scale_fill_gradientn(colors = c("darkred", "lightyellow", "darkgreen"),
                       name = "Sentiment Score") +
  labs(x = "Lexicon", y = "Review ID") +
  theme_minimal() +
  coord_fixed() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  theme(legend.position = "none")

# Create plot for heat_data_90
p3 <- ggplot(heat_data_90, aes(x = lexicon, y = factor(review_id), fill = score)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(score, 2)), size = 4, color = "wheat") +
  scale_fill_gradientn(colors = c("darkred", "lightyellow", "darkgreen"),
                       name = "Sentiment Score") +
  labs(x = "Lexicon", y = "Review ID") +
  theme_minimal() +
  coord_fixed() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  theme(legend.position = "none")

# Create plot for heat_data_120
p4 <- ggplot(heat_data_120, aes(x = lexicon, y = factor(review_id), fill = score)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(score, 2)), size = 4, color = "wheat") +
  scale_fill_gradientn(colors = c("darkred", "lightyellow", "darkgreen"),
                       name = "Sentiment Score") +
  labs(x = "Lexicon", y = "Review ID") +
  theme_minimal() +
  coord_fixed() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  theme(legend.position = "none")

# Create plot for heat_data_150
p5 <- ggplot(heat_data_150, aes(x = lexicon, y = factor(review_id), fill = score)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(score, 2)), size = 4, color = "wheat") +
  scale_fill_gradientn(colors = c("darkred", "lightyellow", "darkgreen"),
                       name = "Sentiment Score") +
  labs(x = "Lexicon", y = "Review ID") +
  theme_minimal() +
  coord_fixed() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  theme(legend.position = "none")

# Create plot for heat_data_180
p6 <- ggplot(heat_data_180, aes(x = lexicon, y = factor(review_id), fill = score)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(score, 2)), size = 4, color = "wheat") +
  scale_fill_gradientn(colors = c("darkred", "lightyellow", "darkgreen"),
                       name = "Sentiment Score") +
  labs(x = "Lexicon", y = "Review ID") +
  theme_minimal() +
  coord_fixed() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  theme(legend.position = "none")

# Combine plots side-by-side, share legend
combined_plot <- (p1 | p2 | p3 | p4 | p5 | p6 ) + 
  plot_layout(ncol = 6, guides = "collect")

# Print the combined plot
windows(10,10)
combined_plot


##################
#7.Tokenize vector
##################

comment.token <- data.frame(comment.text, stringsAsFactors = FALSE)

token_words <- comment.token %>%
  unnest_tokens(word, X1) #X1 is column that contain review


######################################
#7(A).Common Positive & Negative words
######################################

bing <- get_sentiments("bing")

# Label words with "Positive" & "Negative"
# Only words that match with bing "Positive" & "Negative" dictionary will be labeled
# Unmatched words will be exclude
pos_neg_words <- token_words %>%
  inner_join(bing, by = "word")

# Calculate no. of words # sort
pos_neg_words <- pos_neg_words %>%
  count(word, sentiment, sort = TRUE)

# After inspection, decide to exclude "trump" word
# This is because in this review, "trump" is indicate of President of US
# Instead of positive words
pos_neg_words <- pos_neg_words %>%
  filter (!word == "trump") %>%
  arrange(desc(n))
  
# Identify top 10 "Positive" and "Negative" words
top_pos <- pos_neg_words %>% filter(sentiment == "positive") %>% head(10)
top_neg <- pos_neg_words %>% filter(sentiment == "negative") %>% head(10)

# Visualize
pos_neg_words %>%
  group_by(sentiment) %>%
  slice_max(order_by = n, n = 10, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(word = reorder(word, n)) %>%
  ggplot(aes(word, n, fill = sentiment)) +
  scale_fill_manual(values = c("negative" = "darkred", "positive" = "darkgreen")) +
  scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, by = 2)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ sentiment, scales = "free_y") +
  coord_flip() +
  labs(title = "Most Frequent Negative and Positive Words",
       y = "Frequency", x = NULL)

################################
#8. Emotion Classification ####
################################

# Extract emotions from review
comment.sentiment <- get_nrc_sentiment(comment.text)

# Convert to dataframe & transpose
comment.sentiment.df <- data.frame(t(comment.sentiment))

# Count total emotions
comment.sentiment.df$count <- rowSums(comment.sentiment.df)

# Create new column for emotion
comment.sentiment.df <- cbind("emotion" = rownames(comment.sentiment.df),
                              comment.sentiment.df)

# Drop "positive" & "negative" rows
comment.sentiment.df <- comment.sentiment.df %>%
  filter(!emotion == "negative" & !emotion == "positive")

# Remove rownames
rownames(comment.sentiment.df) <- NULL

# Add proportion to data frame
comment.sentiment.df$prop <- comment.sentiment.df$count / sum(comment.sentiment.df$count)

# Create new dataframe with positive & negative & arrange from high to low
comment.sentiment.df.new <- comment.sentiment.df[,c(1,182,183)] %>%
  arrange(desc(count))

# Visualize
par(mfrow = c(1,2))

#Plot 1 - Bar plot - Count
bar <- ggplot(comment.sentiment.df.new, aes( x = reorder(emotion, count),
                                      y = count,
                                      fill = emotion)) +
  geom_col() +
  scale_fill_brewer(palette = "Paired") +
  coord_flip() +
  labs(title = "Emotion Count In Youtube Reviews",
       y = "Count", x = "Emotions") +
  theme_minimal() +
  theme(legend.position = "none")

#Plot 2 - Pie chart - Percentage
pie <- ggplot(comment.sentiment.df.new, aes(x = "",
                                            y = reorder(emotion, prop),
                                            fill = emotion)) +
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar(theta = "y") +
  labs(title = "Emotion Proposition In Youtube Reviews", x = NULL, y = NULL) +
  theme_void() +  # Removes background and axes
  scale_fill_brewer(palette = "Paired") +
  geom_text(aes(label = paste0(round(prop * 100, 1), "%")),
            position = position_stack(vjust = 0.5), size = 3) +
  theme(legend.position = "none")

# Combine plots side-by-side, share legend
combined_plot1 <- (bar | pie ) + 
  plot_layout(ncol = 2, guides = "collect")

# Print the combined plot
windows(10,10)
combined_plot1
