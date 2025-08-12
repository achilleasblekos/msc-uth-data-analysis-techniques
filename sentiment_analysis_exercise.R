# --- 0. ΕΓΚΑΤΑΣΤΑΣΗ (ΑΝ ΧΡΕΙΑΖΕΤΑΙ) ΚΑΙ ΦΟΡΤΩΣΗ ΠΑΚΕΤΩΝ ---
# install.packages(c("tm", "SnowballC", "wordcloud", "RColorBrewer", "syuzhet", "ggplot2", "dplyr", "lubridate", "scales"))
library("tm")
library("SnowballC") # Για stemming
library("wordcloud")
library("RColorBrewer") # Για χρωματικές παλέτες
library("syuzhet") # Για ανάλυση συναισθήματος
library("ggplot2") # Για προχωρημένα γραφήματα
library("dplyr") # Για data manipulation
library("lubridate") # Για διαχείριση ημερομηνιών
library("scales") # Για μορφοποίηση ποσοστών στα γραφήματα ggplot2

print("--- 1. ΦΟΡΤΩΣΗ ΔΕΔΟΜΕΝΩΝ ---")
# Αντικαταστήστε με τη σωστή διαδρομή αν το αρχείο δεν είναι στο working directory σας
file_path <- "D:\\Μεταπτυχιακό\\Αποθήκες Δεδομένων και Τεχνικές Ανάλυσης Δεδομένων\\Datasets\\archive (9)\\preprocessedtranslated_tweets_us24.csv"
# Εναλλακτικά, για διαδραστική επιλογή:
# file_path <- file.choose() 

tweets_data <- read.csv(file_path, stringsAsFactors = FALSE, encoding = "UTF-8")

print("Head of tweets_data:")
print(head(tweets_data))
print("Structure of tweets_data:")
str(tweets_data)
print(paste("Total tweets loaded:", nrow(tweets_data)))

# Απομόνωση βασικών στηλών
tweet_texts <- tweets_data$Text
usernames <- tweets_data$Username
dates_char <- tweets_data$Date
likes_count <- tweets_data$Likes
retweets_count <- tweets_data$Retweets

print("--- 2. ΕΛΑΦΡΥΣ ΚΑΘΑΡΙΣΜΟΣ ΚΕΙΜΕΝΟΥ (ΓΙΑ SYUZHET) ---")
tweet_texts_cleaned_for_syuzhet <- tolower(tweet_texts)
tweet_texts_cleaned_for_syuzhet <- gsub("@\\w+", "", tweet_texts_cleaned_for_syuzhet) 
tweet_texts_cleaned_for_syuzhet <- gsub("^rt\\s+", "", tweet_texts_cleaned_for_syuzhet) 
tweet_texts_cleaned_for_syuzhet <- gsub("^[a-zA-Z0-9_]+\\s*(re:|:)?\\s*", "", tweet_texts_cleaned_for_syuzhet, ignore.case = TRUE) 
tweet_texts_cleaned_for_syuzhet <- gsub("http\\S+|https\\S+", "", tweet_texts_cleaned_for_syuzhet) 
tweet_texts_cleaned_for_syuzhet <- gsub("&amp;|&lt;|&gt;", " ", tweet_texts_cleaned_for_syuzhet) 
tweet_texts_cleaned_for_syuzhet <- gsub("[0-9]+", "", tweet_texts_cleaned_for_syuzhet) 
tweet_texts_cleaned_for_syuzhet <- gsub("\\s+", " ", tweet_texts_cleaned_for_syuzhet) 
tweet_texts_cleaned_for_syuzhet <- trimws(tweet_texts_cleaned_for_syuzhet) 

print("Head of cleaned tweet texts for syuzhet:")
print(head(tweet_texts_cleaned_for_syuzhet, 3))

print("--- 3. ΕΞΑΓΩΓΗ ΣΥΝΑΙΣΘΗΜΑΤΩΝ ΜΕ SYUZHET ΚΑΙ ΑΜΕΣΗ ΟΠΤΙΚΟΠΟΙΗΣΗ ---")
# (α) Βαθμολογία συναισθήματος
print("Calculating Syuzhet sentiment scores...")
sentiment_scores_syuzhet <- get_sentiment(tweet_texts_cleaned_for_syuzhet, method="syuzhet")
tweets_data$sentiment_syuzhet <- sentiment_scores_syuzhet
tweets_data$sentiment_syuzhet_category <- ifelse(tweets_data$sentiment_syuzhet > 0, "positive",
                                                 ifelse(tweets_data$sentiment_syuzhet < 0, "negative", "neutral"))
print("Sentiment Distribution (Syuzhet method):")
print(table(tweets_data$sentiment_syuzhet_category))

# Γράφημα (α) Κατανομή Θετικού/Αρνητικού/Ουδέτερου (Syuzhet)
print("Generating Syuzhet sentiment distribution plot...")
syuzhet_dist_plot <- ggplot(tweets_data, aes(x = sentiment_syuzhet_category, fill = sentiment_syuzhet_category)) +
  geom_bar(aes(y = (..count..)/sum(..count..))) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
  geom_text(aes(label = scales::percent((..count..)/sum(..count..), accuracy = 0.1),
                y = (..count..)/sum(..count..) ), stat = "count", vjust = -0.5, size=3) +
  ggtitle("Κατανομή Συναισθημάτων στα Tweets (Μέθοδος Syuzhet)") +
  xlab("Κατηγορία Συναισθήματος") +
  ylab("Ποσοστό Tweets") +
  theme_minimal()
print(syuzhet_dist_plot) # Εμφάνιση του γραφήματος
# ggsave("syuzhet_distribution.png", plot=syuzhet_dist_plot, width=8, height=6) # ΑΦΑΙΡΕΘΗΚΕ
# print("Syuzhet distribution plot would be saved as syuzhet_distribution.png")

# (β) Εύρος συναισθημάτων (NRC)
print("Extracting NRC emotions (this may take a while)...")
nrc_emotions <- get_nrc_sentiment(tweet_texts_cleaned_for_syuzhet)
print("Head of NRC emotions data (standalone):")
print(head(nrc_emotions))

# Προϋπόθεση: έχετε το dataframe nrc_emotions από το get_nrc_sentiment(tweet_texts_cleaned_for_syuzhet)

if (exists("nrc_emotions") && nrow(nrc_emotions) > 0) {
  # Επιλέγουμε μόνο τις στήλες των 8 βασικών συναισθημάτων
  emotion_columns_to_plot <- c("anger", "anticipation", "disgust", "fear", "joy", "sadness", "surprise", "trust")
  # Κρατάμε μόνο όσες υπάρχουν πραγματικά στο nrc_emotions και είναι αριθμητικές
  valid_emotion_columns <- intersect(emotion_columns_to_plot, colnames(nrc_emotions))
  valid_emotion_columns <- valid_emotion_columns[sapply(nrc_emotions[, valid_emotion_columns, drop = FALSE], is.numeric)]
  
  if(length(valid_emotion_columns) > 0) {
    nrc_subset_for_plot <- nrc_emotions[, valid_emotion_columns, drop = FALSE]
    
    # Υπολογισμός ποσοστών για κάθε συναίσθημα
    # Το prop.table(colSums(nrc_subset_for_plot)) θα μας δώσει το ποσοστό κάθε συναισθήματος
    # επί του συνόλου των αναφορών όλων των συναισθημάτων.
    emotion_proportions <- colSums(nrc_subset_for_plot) / sum(colSums(nrc_subset_for_plot))
    
    # Αν θέλουμε το ποσοστό των tweets που εκφράζουν *τουλάχιστον μία φορά* το κάθε συναίσθημα:
    # emotion_proportions <- colMeans(nrc_subset_for_plot > 0) # Ποσοστό tweets με το συναίσθημα > 0
    
    # Ας μείνουμε στην πρώτη προσέγγιση (αναλογία της "έντασης" κάθε συναισθήματος)
    # Αν θέλετε η κάθε μπάρα να είναι το ποσοστό των tweets που περιέχουν αυτό το συναίσθημα,
    # τότε το colMeans(nrc_subset_for_plot > 0) είναι πιο κατάλληλο.
    # Για τώρα, ας χρησιμοποιήσουμε το άθροισμα των scores ως βάση για την αναλογία:
    
    emotion_sums <- colSums(nrc_subset_for_plot)
    emotion_data_for_ggplot <- data.frame(
      sentiment = names(emotion_sums),
      count = emotion_sums,
      proportion = emotion_sums / sum(emotion_sums) # Ποσοστό επί του συνόλου των "εντάσεων"
    )
    
    # Ταξινόμηση για καλύτερη οπτικοποίηση
    emotion_data_for_ggplot <- emotion_data_for_ggplot %>%
      arrange(proportion) %>%
      mutate(sentiment = factor(sentiment, levels = sentiment)) # Για να διατηρηθεί η ταξινόμηση στο γράφημα
    
    print("Generating NRC emotions percentage ggplot...")
    
    nrc_ggplot <- ggplot(emotion_data_for_ggplot, aes(x = sentiment, y = proportion, fill = sentiment)) +
      geom_bar(stat = "identity") +
      coord_flip() + # Για οριζόντιο ραβδόγραμμα, όπως το είχαμε με το barplot()
      scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
      geom_text(aes(label = scales::percent(proportion, accuracy = 0.1)), 
                hjust = -0.2, size = 3.5) + # Τοποθέτηση ετικετών εκτός της μπάρας
      labs(
        title = "Βασικά Συναισθήματα στα Tweets (NRC)",
        subtitle = "Ποσοστό εμφάνισης κάθε συναισθήματος επί του συνόλου των ανιχνευμένων συναισθημάτων",
        x = "Συναίσθημα",
        y = "Ποσοστό"
      ) +
      theme_minimal(base_size = 12) + # Μεγαλύτερο βασικό μέγεθος γραμματοσειράς
      theme(
        legend.position = "none", # Αφαίρεση του legend, τα χρώματα είναι διακοσμητικά εδώ
        panel.grid.major.y = element_blank(), # Αφαίρεση των οριζόντιων γραμμών πλέγματος για καθαρότητα
        panel.grid.minor.y = element_blank(),
        axis.title.x = element_text(margin = margin(t = 10)), # Λίγο κενό πάνω από τον τίτλο του άξονα x
        plot.title = element_text(hjust = 0.5, face="bold"), # Τίτλος στο κέντρο και έντονος
        plot.subtitle = element_text(hjust = 0.5, size=10, margin=margin(b=15)) # Υπότιτλος στο κέντρο με κενό από κάτω
      ) +
      scale_fill_brewer(palette = "Set2") # Χρήση παλέτας χρωμάτων
    
    print(nrc_ggplot)
    # Για να το αποθηκεύσετε (προαιρετικά):
    # ggsave("nrc_emotions_ggplot.png", plot = nrc_ggplot, width = 10, height = 7, dpi = 300)
    # print("NRC emotions ggplot saved as nrc_emotions_ggplot.png")
    
  } else {
    print("No valid numeric NRC emotion columns found for plotting with ggplot.")
  }
} else {
  print("NRC emotions data not suitable for plotting (does not exist or is empty).")
}

# Ασφαλής συνένωση του nrc_emotions με το tweets_data
if(nrow(nrc_emotions) == nrow(tweets_data)) {
  original_nrc_colnames <- colnames(nrc_emotions)
  nrc_cols_to_add <- nrc_emotions
  colnames(nrc_cols_to_add) <- paste0("nrc_", original_nrc_colnames)
  tweets_data <- cbind(tweets_data, nrc_cols_to_add)
  print("NRC emotions successfully added to tweets_data with 'nrc_' prefix.")
} else {
  print(paste("Warning: Row count mismatch. NRC emotions (", nrow(nrc_emotions), ") vs tweets_data (", nrow(tweets_data), "). NRC not merged directly."))
}

print("--- 4. ΕΝΤΑΤΙΚΟΣ ΚΑΘΑΡΙΣΜΟΣ ΜΕ TM (ΓΙΑ DTM, WORD CLOUDS, FREQ WORDS) ---")
TextDoc <- Corpus(VectorSource(tweet_texts_cleaned_for_syuzhet))
TextDoc <- tm_map(TextDoc, removePunctuation)
TextDoc <- tm_map(TextDoc, removeNumbers)
TextDoc <- tm_map(TextDoc, removeWords, stopwords("english"))
# custom_stopwords_election <- c("election", "vote", "year", "campaign", "say", "get", "also", "will", "us", "via") 
# TextDoc <- tm_map(TextDoc, removeWords, custom_stopwords_election)
TextDoc <- tm_map(TextDoc, stripWhitespace)
print("Applying stemming...")
TextDoc <- tm_map(TextDoc, stemDocument)

print("--- 5. ΑΝΑΛΥΣΗ ΚΕΙΜΕΝΟΥ ΜΕ DTM/TDM ΚΑΙ ΑΜΕΣΗ ΟΠΤΙΚΟΠΟΙΗΣΗ ---")
print("Building Document-Term Matrix...")
TextDoc_dtm <- DocumentTermMatrix(TextDoc)
dtm_m <- as.matrix(TextDoc_dtm)
dtm_v <- sort(colSums(dtm_m), decreasing=TRUE)
dtm_d <- data.frame(word = names(dtm_v), freq=dtm_v)

print("Top 10 most frequent words (after TM cleaning & stemming):")
print(head(dtm_d, 10))

print("Plotting top 10 frequent words...")
# png("top_10_frequent_words.png", width=800, height=600) # ΑΦΑΙΡΕΘΗΚΕ
barplot(dtm_d[1:10,]$freq, las = 2, names.arg = dtm_d[1:10,]$word,
        col ="lightblue", main ="Top 10 Συχνότερες Λέξεις",
        ylab = "Συχνότητα Λέξης")
# dev.off() # ΑΦΑΙΡΕΘΗΚΕ
# print("Top 10 frequent words plot would be saved as top_10_frequent_words.png")

print("Generating word cloud...")
# png("word_cloud.png", width=800, height=800) # ΑΦΑΙΡΕΘΗΚΕ
set.seed(1234)
wordcloud(words = dtm_d$word, freq = dtm_d$freq, min.freq = 15,
          max.words=150, random.order=FALSE, rot.per=0.30,
          colors=brewer.pal(8, "Dark2"))
# dev.off() # ΑΦΑΙΡΕΘΗΚΕ
# print("Word cloud would be saved as word_cloud.png")

TextDoc_tdm_for_assoc <- TermDocumentMatrix(TextDoc)
assoc_terms_example <- head(dtm_d$word, 3)
if (length(assoc_terms_example) > 0) {
  print(paste("Finding associations for terms:", paste(assoc_terms_example, collapse=", ")))
  for (term_to_check in assoc_terms_example) {
    if (term_to_check %in% rownames(TextDoc_tdm_for_assoc)) {
      print(paste("Associations for:", term_to_check))
      associations <- try(findAssocs(TextDoc_tdm_for_assoc, terms = term_to_check, corlimit = 0.05), silent = TRUE)
      if (!inherits(associations, "try-error") && length(associations[[1]]) > 0) {
        print(associations)
      } else {
        print(paste("No strong associations found for", term_to_check, "with corlimit=0.05"))
      }
    } else {
      print(paste("Term not found in TDM for associations:", term_to_check))
    }
  }
}

# --- 6. ΠΡΟΧΩΡΗΜΕΝΕΣ ΑΝΑΛΥΣΕΙΣ ΚΑΙ ΟΙ ΟΠΤΙΚΟΠΟΙΗΣΕΙΣ ΤΟΥΣ ---

# (6.1) Ανάλυση Συναισθήματος ανά Χρήστη
print("--- STARTING SECTION 6.1: Sentiment Analysis per User ---")
print("Performing sentiment analysis per user...")

# Προληπτικός έλεγχος και διόρθωση διπλότυπων ονομάτων στηλών στο tweets_data
# Αυτό είναι χρήσιμο αν έχετε τρέξει τμήματα του κώδικα πολλές φορές και μπορεί να έχουν δημιουργηθεί διπλότυπες στήλες
if (any(duplicated(colnames(tweets_data)))) {
  print("Warning: Duplicate column names found in tweets_data. Attempting to fix by making them unique...")
  colnames(tweets_data) <- make.unique(colnames(tweets_data), sep = "_dup") # Προσθέτει _dupΧΧΧ στα διπλότυπα
  print("Corrected column names (if any duplicates were found):")
  print(colnames(tweets_data))
}

# Έλεγχος ύπαρξης απαραίτητων στηλών για αυτή την ανάλυση
required_cols_for_user_analysis <- c("Username", "sentiment_syuzhet", "sentiment_syuzhet_category")
if (all(required_cols_for_user_analysis %in% colnames(tweets_data))) {
  
  # Δημιουργία του user_sentiment_summary dataframe
  # Χρησιμοποιούμε το dplyr για ομαδοποίηση και σύνοψη
  user_sentiment_summary <- tweets_data %>%
    filter(!is.na(Username) & Username != "" & !is.na(sentiment_syuzhet)) %>% # Αφαίρεση γραμμών με NA Username ή NA sentiment_syuzhet
    group_by(Username) %>% # Ομαδοποίηση ανά χρήστη
    summarise(
      avg_sentiment_score = mean(sentiment_syuzhet, na.rm = TRUE), # Μέσο σκορ συναισθήματος
      num_tweets = n(), # Συνολικός αριθμός tweets ανά χρήστη
      num_positive_tweets = sum(sentiment_syuzhet_category == "positive", na.rm = TRUE), # Πλήθος θετικών tweets
      num_negative_tweets = sum(sentiment_syuzhet_category == "negative", na.rm = TRUE), # Πλήθος αρνητικών tweets
      num_neutral_tweets = sum(sentiment_syuzhet_category == "neutral", na.rm = TRUE),   # Πλήθος ουδέτερων tweets
      .groups = 'drop' # Συνιστάται για να αποφεύγονται προειδοποιήσεις σε νεότερες εκδόσεις του dplyr
    ) %>%
    filter(num_tweets >= 5) %>% # Κρατάμε χρήστες με τουλάχιστον 5 tweets για πιο αξιόπιστα αποτελέσματα
    arrange(desc(num_tweets)) # Ταξινόμηση κατά φθίνοντα αριθμό tweets (οι πιο ενεργοί πρώτοι)
  
  # Έλεγχος αν δημιουργήθηκε σωστά το user_sentiment_summary και αν έχει γραμμές
  if (exists("user_sentiment_summary") && nrow(user_sentiment_summary) > 0) {
    print("Top users by sentiment summary (first 10 based on number of tweets):")
    print(head(user_sentiment_summary, 10))
    
    # Υπολογισμός μέσης τιμής και διαμέσου για τις γραμμές αναφοράς στο γράφημα
    mean_val <- mean(user_sentiment_summary$avg_sentiment_score, na.rm = TRUE)
    median_val <- median(user_sentiment_summary$avg_sentiment_score, na.rm = TRUE)
    
    print(paste("Overall Mean of Average User Sentiment Scores (for users with >=5 tweets):", round(mean_val, 3)))
    print(paste("Overall Median of Average User Sentiment Scores (for users with >=5 tweets):", round(median_val, 3)))
    
    print("Generating user sentiment distribution histogram (Option A)...")
    # Δημιουργία του γραφήματος (Επιλογή Α)
    user_sentiment_hist_OptionA <- ggplot(user_sentiment_summary, aes(x = avg_sentiment_score)) +
      geom_histogram(binwidth = 0.25, fill = "#56B4E9", color = "white", alpha = 0.8, na.rm = TRUE) +
      geom_vline(aes(xintercept = mean_val, color = "Μέση Τιμή"), linetype = "dashed", size = 1.1) +
      geom_vline(aes(xintercept = median_val, color = "Διάμεσος"), linetype = "dotted", size = 1.1) +
      
      # Προσθήκη των αριθμών χρηστών πάνω από κάθε μπάρα
      # Πρώτα υπολογίζουμε τα δεδομένα του ιστογράμματος
      geom_text(
        stat = "bin", # Λέμε στο geom_text να χρησιμοποιήσει τα υπολογισμένα bins του histogram
        aes(label = ..count..), # Το label θα είναι το count κάθε bin
        binwidth = 0.25, # Πρέπει να ταιριάζει με το binwidth του geom_histogram
        vjust = -0.5,    # Μετακίνηση λίγο πιο πάνω από την μπάρα
        size = 3,
        na.rm = TRUE
      ) +
      
      scale_color_manual(name = "Στατιστικοί Δείκτες", 
                         values = c("Μέση Τιμή" = "#D55E00", "Διάμεσος" = "#009E73")) +
      
      # Προσαρμογή ορίων άξονα y για να χωρέσουν οι ετικέτες κειμένου (αν χρειαστεί)
      # Αυτό γίνεται αυτόματα από το ggplot συνήθως, αλλά μπορούμε να το ρυθμίσουμε με scale_y_continuous αν οι ετικέτες κόβονται
      # scale_y_continuous(expand = expansion(mult = c(0, .1))) # Αυξάνει το όριο του y κατά 10% πάνω
      
      labs(
        title = "Κατανομή Μέσων Σκορ Συναισθήματος ανά Χρήστη",
        subtitle = paste("Περιλαμβάνονται χρήστες με τουλάχιστον 5 tweets. Σύνολο χρηστών στο γράφημα:", nrow(user_sentiment_summary)),
        x = "Μέσο Σκορ Συναισθήματος (Syuzhet)",
        y = "Αριθμός Χρηστών"
      ) +
      theme_light(base_size = 12) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
        plot.subtitle = element_text(hjust = 0.5, size = 10, margin = margin(b = 15)),
        axis.title = element_text(face = "bold"),
        legend.title = element_text(face="bold"),
        legend.position = "bottom",
        panel.grid.major.x = element_blank(), 
        panel.grid.minor.x = element_blank()
      )
    
    print(user_sentiment_hist_OptionA) # Εμφάνιση του γραφήματος
    
  } else {
    print("No users found matching the criteria (e.g., >= 5 tweets) for the user sentiment summary plot.")
  }
  
} else {
  print("Required columns ('Username', 'sentiment_syuzhet', 'sentiment_syuzhet_category') not all found in tweets_data for user sentiment summary.")
  print("Please check if these columns were created correctly in previous steps.")
  print("Available columns in tweets_data are:")
  print(colnames(tweets_data))
}




# (6.2) Ανάλυση Συναισθήματος στον Χρόνο
print("--- STARTING SECTION 6.2: Sentiment Analysis Over Time ---")
print("Performing sentiment analysis over time...")

# Έλεγχος ύπαρξης απαραίτητων στηλών
if ("Date" %in% colnames(tweets_data) && "sentiment_syuzhet" %in% colnames(tweets_data)) {
  
  # Μετατροπή της στήλης Date σε αντικείμενο ημερομηνίας/ώρας
  print("Parsing dates...")
  # Δοκιμή με ρητή δήλωση αγγλικού locale
  tweets_data$ParsedDate <- lubridate::parse_date_time(tweets_data$Date, 
                                                       orders = "a b d H:M:S z Y", 
                                                       tz = "GMT", 
                                                       locale = "en_US.UTF-8", # Ρητή δήλωση αγγλικού locale
                                                       quiet = FALSE) 
  
  # Εναλλακτική Δοκιμή 1: Χρήση της βασικής R συνάρτησης strptime (πιο "αυστηρή" με το format)
  if (all(is.na(tweets_data$ParsedDate))) { # Αν η πρώτη προσπάθεια απέτυχε τελείως
    print("lubridate::parse_date_time failed. Trying base R strptime...")
    # Το %z στο strptime μπορεί να είναι προβληματικό σε μερικά συστήματα. Το +0000 είναι πάντα GMT.
    # Ας δοκιμάσουμε να αγνοήσουμε το offset και να πούμε ότι είναι GMT.
    # Πρώτα, ας αφαιρέσουμε το offset από το string για να μην μπερδέψει το strptime
    dates_no_offset <- sub("\\s[+-][0-9]{4}\\s", " ", tweets_data$Date) # Αφαιρεί π.χ. " +0000 "
    tweets_data$ParsedDate <- as.POSIXct(strptime(dates_no_offset, 
                                                  format = "%a %b %d %H:%M:%S %Y", # Χωρίς το %z
                                                  tz = "GMT"))
  }
  
  # Εναλλακτική Δοκιμή 2: Απλοποίηση του format στο parse_date_time (αν το locale δεν είναι το θέμα)
  if (all(is.na(tweets_data$ParsedDate))) {
    print("strptime also failed. Trying another orders for parse_date_time...")
    # Το lubridate είναι συνήθως καλό στο να βρίσκει το format, αλλά ας του δώσουμε λιγότερες επιλογές
    tweets_data$ParsedDate <- lubridate::parse_date_time(tweets_data$Date, 
                                                         orders = "abd HMS Y", # Πιο γενικό
                                                         tz = "GMT", 
                                                         locale = "en_US.UTF-8",
                                                         quiet = FALSE)
  }
  
  
  # Έλεγχος πόσες ημερομηνίες μετατράπηκαν σωστά
  num_parsed_dates <- sum(!is.na(tweets_data$ParsedDate))
  print(paste("Number of successfully parsed dates:", num_parsed_dates, "out of", nrow(tweets_data)))
  
  if(num_parsed_dates > 0) { 
    sentiment_over_time <- tweets_data %>%
      filter(!is.na(ParsedDate) & !is.na(sentiment_syuzhet)) %>% 
      mutate(Day = floor_date(ParsedDate, "day")) %>% 
      group_by(Day) %>%
      summarise(
        avg_sentiment = mean(sentiment_syuzhet, na.rm = TRUE),
        n_tweets = n(), 
        .groups = 'drop'
      ) %>%
      filter(n_tweets >= 10) %>% 
      arrange(Day) 
    
    if (nrow(sentiment_over_time) > 0) {
      print("Sentiment over time (daily average - first 10 relevant days):")
      print(head(sentiment_over_time, 10))
      
      print("Generating sentiment over time plot...")
      time_series_plot <- ggplot(sentiment_over_time, aes(x = Day, y = avg_sentiment)) +
        geom_line(color="dodgerblue", linewidth=0.8) + 
        geom_smooth(method = "loess", color="tomato", se = TRUE, span=0.3, alpha=0.1) + 
        ggtitle("Εξέλιξη Μέσου Συναισθήματος στον Χρόνο (Ημερήσιο)") +
        xlab("Ημερομηνία") + ylab("Μέσο Σκορ Συναισθήματος (Syuzhet)") +
        theme_minimal(base_size = 12) +
        scale_x_datetime(date_labels = "%b %d, '%y", date_breaks = "1 week") + 
        theme(
          plot.title = element_text(hjust = 0.5, face="bold", size=16),
          axis.title = element_text(face="bold"),
          axis.text.x = element_text(angle = 45, hjust = 1) 
        )
      print(time_series_plot) 
    } else {
      print("No data available for sentiment_over_time after filtering (e.g., n_tweets >= 10).")
    }
  } else {
    print("Date parsing failed for all entries or resulted in all NAs. Cannot perform time series analysis.")
    print("Please check the format of the 'Date' column. Example of first date string:")
    print(head(tweets_data$Date, 1))
  }
} else {
  print("Required columns ('Date' or 'sentiment_syuzhet') not found in tweets_data for time series analysis.")
  print("Available columns are:")
  print(colnames(tweets_data))
}


print("--- STARTING SECTION 6.3: LIKES Sentiment Correlation ---")
required_cols_likes <- c("sentiment_syuzhet_category", "Likes")
if (all(required_cols_likes %in% colnames(tweets_data))) {
  print("Calculating summary table for Likes...")
  likes_summary_table <- tweets_data %>%
    filter(!is.na(sentiment_syuzhet_category) & !is.na(Likes)) %>%
    group_by(sentiment_syuzhet_category) %>%
    summarise(
      avg_likes = mean(Likes, na.rm = TRUE),
      median_likes = median(Likes, na.rm = TRUE),
      total_likes = sum(as.numeric(Likes), na.rm = TRUE),
      .groups = 'drop'
    )
  print("Average/Median/Total Likes per sentiment category:")
  print(likes_summary_table)
  
  # Box Plot για Likes
  print("Generating Box Plot for Likes distribution...")
  plot_data_likes <- tweets_data %>% filter(!is.na(Likes) & !is.na(sentiment_syuzhet_category))
  if (nrow(plot_data_likes) > 0) {
    likes_boxplot <- ggplot(plot_data_likes, aes(x = sentiment_syuzhet_category, y = log1p(Likes), fill = sentiment_syuzhet_category)) +
      geom_boxplot(na.rm = TRUE, outlier.shape = NA) +
      coord_cartesian(ylim = quantile(log1p(plot_data_likes$Likes), c(0.01, 0.99), na.rm = TRUE)) +
      ggtitle("Κατανομή Likes (Log Scale) ανά Κατηγορία Συναισθήματος") +
      xlab("Κατηγορία Συναισθήματος") + ylab("Likes (Log Scale + 1)") +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(hjust = 0.5, face="bold"), axis.title = element_text(face="bold"), legend.position = "none")
    print(likes_boxplot)
  } else { print("Not enough data for Likes boxplot.") }
  
  # Ραβδόγραμμα για Μέσο Αριθμό Likes
  if (exists("likes_summary_table") && nrow(likes_summary_table) > 0 && all(!is.na(likes_summary_table$avg_likes))) {
    print("Generating bar plot for Average Likes...")
    avg_likes_plot <- ggplot(likes_summary_table, aes(x = reorder(sentiment_syuzhet_category, -avg_likes), y = avg_likes, fill = sentiment_syuzhet_category)) +
      geom_col(show.legend = FALSE, width = 0.7) + 
      geom_text(aes(label = round(avg_likes, 1)), vjust = -0.5, size = 4, fontface = "bold", color="black") + 
      labs(title = "Μέσος Αριθμός Likes ανά Κατηγορία Συναισθήματος", x = "Κατηγορία Συναισθήματος", y = "Μέσος Αριθμός Likes") +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16), axis.title = element_text(face = "bold"), axis.text.x = element_text(face="bold", size=10)) +
      scale_fill_brewer(palette = "Pastel1") 
    print(avg_likes_plot)
  } else { print("likes_summary_table not suitable for average likes plot.") }
  
  # Ραβδόγραμμα για Συνολικό Αριθμό Likes
  if (exists("likes_summary_table") && nrow(likes_summary_table) > 0 && all(!is.na(likes_summary_table$total_likes))) {
    print("Generating bar plot for Total Likes...")
    total_likes_plot <- ggplot(likes_summary_table, aes(x = reorder(sentiment_syuzhet_category, -total_likes), y = total_likes, fill = sentiment_syuzhet_category)) +
      geom_col(show.legend = FALSE, width = 0.7) +
      geom_text(aes(label = scales::comma(total_likes)), vjust = -0.5, size = 3.5, fontface = "bold", color="black") + 
      scale_y_continuous(labels = scales::comma) + 
      labs(title = "Συνολικός Αριθμός Likes ανά Κατηγορία Συναισθήματος", x = "Κατηγορία Συναισθήματος", y = "Συνολικός Αριθμός Likes") +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16), axis.title = element_text(face = "bold"), axis.text.x = element_text(face="bold", size=10)) +
      scale_fill_brewer(palette = "Accent")
    print(total_likes_plot)
  } else { print("likes_summary_table not suitable for total likes plot.") }
} else { print("Required columns for Likes analysis not found.") }
print("--- FINISHED SECTION 6.3 (LIKES) ---")

print("--- STARTING SECTION 6.4: RETWEETS Sentiment Correlation ---")
required_cols_retweets <- c("sentiment_syuzhet_category", "Retweets")
if (all(required_cols_retweets %in% colnames(tweets_data))) {
  print("Calculating summary table for Retweets...")
  retweets_summary_table <- tweets_data %>%
    filter(!is.na(sentiment_syuzhet_category) & !is.na(Retweets)) %>%
    group_by(sentiment_syuzhet_category) %>%
    summarise(
      avg_retweets = mean(Retweets, na.rm = TRUE),
      median_retweets = median(Retweets, na.rm = TRUE),
      total_retweets = sum(as.numeric(Retweets), na.rm = TRUE),
      .groups = 'drop'
    )
  print("Average/Median/Total Retweets per sentiment category:")
  print(retweets_summary_table)
  
  # Box Plot για Retweets
  print("Generating Box Plot for Retweets distribution...")
  plot_data_retweets <- tweets_data %>% filter(!is.na(Retweets) & !is.na(sentiment_syuzhet_category))
  if (nrow(plot_data_retweets) > 0) {
    retweets_boxplot <- ggplot(plot_data_retweets, aes(x = sentiment_syuzhet_category, y = log1p(Retweets), fill = sentiment_syuzhet_category)) +
      geom_boxplot(na.rm = TRUE, outlier.shape = NA) +
      coord_cartesian(ylim = quantile(log1p(plot_data_retweets$Retweets), c(0.01, 0.99), na.rm = TRUE)) +
      ggtitle("Κατανομή Retweets (Log Scale) ανά Κατηγορία Συναισθήματος") +
      xlab("Κατηγορία Συναισθήματος") + ylab("Retweets (Log Scale + 1)") +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(hjust = 0.5, face="bold"), axis.title = element_text(face="bold"), legend.position = "none")
    print(retweets_boxplot)
  } else { print("Not enough data for Retweets boxplot.") }
  
  # Ραβδόγραμμα για Μέσο Αριθμό Retweets
  if (exists("retweets_summary_table") && nrow(retweets_summary_table) > 0 && all(!is.na(retweets_summary_table$avg_retweets))) {
    print("Generating bar plot for Average Retweets...")
    avg_retweets_plot <- ggplot(retweets_summary_table, aes(x = reorder(sentiment_syuzhet_category, -avg_retweets), y = avg_retweets, fill = sentiment_syuzhet_category)) +
      geom_col(show.legend = FALSE, width = 0.7) +
      geom_text(aes(label = round(avg_retweets, 1)), vjust = -0.5, size = 4, fontface = "bold", color="black") +
      labs(title = "Μέσος Αριθμός Retweets ανά Κατηγορία Συναισθήματος", x = "Κατηγορία Συναισθήματος", y = "Μέσος Αριθμός Retweets") +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16), axis.title = element_text(face = "bold"), axis.text.x = element_text(face="bold", size=10)) +
      scale_fill_brewer(palette = "Pastel2")
    print(avg_retweets_plot)
  } else { print("retweets_summary_table not suitable for average retweets plot.") }
  
  # Ραβδόγραμμα για Συνολικό Αριθμό Retweets
  if (exists("retweets_summary_table") && nrow(retweets_summary_table) > 0 && all(!is.na(retweets_summary_table$total_retweets))) {
    print("Generating bar plot for Total Retweets...")
    total_retweets_plot <- ggplot(retweets_summary_table, aes(x = reorder(sentiment_syuzhet_category, -total_retweets), y = total_retweets, fill = sentiment_syuzhet_category)) +
      geom_col(show.legend = FALSE, width = 0.7) +
      geom_text(aes(label = scales::comma(total_retweets)), vjust = -0.5, size = 3.5, fontface = "bold", color="black") +
      scale_y_continuous(labels = scales::comma) +
      labs(title = "Συνολικός Αριθμός Retweets ανά Κατηγορία Συναισθήματος", x = "Κατηγορία Συναισθήματος", y = "Συνολικός Αριθμός Retweets") +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16), axis.title = element_text(face = "bold"), axis.text.x = element_text(face="bold", size=10)) +
      scale_fill_brewer(palette = "Set1")
    print(total_retweets_plot)
  } else { print("retweets_summary_table not suitable for total retweets plot.") }
} else { print("Required columns for Retweets analysis not found.") }
print("--- FINISHED SECTION 6.4 (RETWEETS) ---")


# (6.5) Εστίαση σε Λέξεις-Κλειδιά
print("--- STARTING SECTION 6.5: Sentiment Analysis for Specific Keywords ---") # Μετονομασία από 6.4
print("Performing sentiment analysis for specific keywords...")

# Προσαρμόστε τις λέξεις-κλειδιά με βάση το dataset σας και τι σας ενδιαφέρει
keywords_to_analyze <- c("biden", "trump", "democrat", "republican", "freedom", "economy", "policy", "rights", "health", "vote") 

# Δημιουργία ενός dataframe για την αποθήκευση των συγκεντρωτικών αποτελεσμάτων ανά λέξη-κλειδί
keyword_sentiment_summary_df <- data.frame(
  keyword = character(),
  num_tweets = integer(),
  avg_sentiment_syuzhet = numeric(),
  perc_positive = numeric(),
  perc_neutral = numeric(),
  perc_negative = numeric(),
  stringsAsFactors = FALSE
)

# Loop για κάθε λέξη-κλειδί
for (keyword_item in keywords_to_analyze) {
  print(paste("Analyzing tweets containing keyword:", keyword_item))
  
  keyword_indices <- grepl(keyword_item, tweet_texts, ignore.case = TRUE) 
  num_keyword_tweets <- sum(keyword_indices)
  
  if (num_keyword_tweets > 10) { # Αυξάνουμε το όριο για πιο σταθερά αποτελέσματα (π.χ., > 10 tweets)
    
    keyword_tweets_subset_data <- tweets_data[keyword_indices, ]
    
    avg_sentiment_for_keyword <- mean(keyword_tweets_subset_data$sentiment_syuzhet, na.rm = TRUE)
    
    sentiment_dist_for_keyword <- table(factor(keyword_tweets_subset_data$sentiment_syuzhet_category, 
                                               levels = c("positive", "neutral", "negative")))
    sentiment_perc_for_keyword <- prop.table(sentiment_dist_for_keyword) * 100
    
    print(paste("Keyword:", keyword_item, "- Num Tweets:", num_keyword_tweets, "- Avg Syuzhet Score:", round(avg_sentiment_for_keyword, 3)))
    print("Sentiment distribution for this keyword (%):")
    print(round(sentiment_perc_for_keyword, 1))
    
    temp_df <- data.frame(
      keyword = keyword_item,
      num_tweets = num_keyword_tweets,
      avg_sentiment_syuzhet = avg_sentiment_for_keyword,
      perc_positive = if("positive" %in% names(sentiment_perc_for_keyword)) sentiment_perc_for_keyword["positive"] else 0,
      perc_neutral = if("neutral" %in% names(sentiment_perc_for_keyword)) sentiment_perc_for_keyword["neutral"] else 0,
      perc_negative = if("negative" %in% names(sentiment_perc_for_keyword)) sentiment_perc_for_keyword["negative"] else 0
    )
    # Διόρθωση για ΝΑ αν κάποια κατηγορία δεν υπάρχει
    temp_df$perc_positive[is.na(temp_df$perc_positive)] <- 0
    temp_df$perc_neutral[is.na(temp_df$perc_neutral)] <- 0
    temp_df$perc_negative[is.na(temp_df$perc_negative)] <- 0
    
    keyword_sentiment_summary_df <- rbind(keyword_sentiment_summary_df, temp_df)
    
    # --- Γράφημα NRC για τη συγκεκριμένη λέξη-κλειδί ---
    nrc_for_keyword_texts_cleaned <- tolower(keyword_tweets_subset_data$Text)
    nrc_for_keyword_texts_cleaned <- gsub("@\\w+|^rt\\s+|^[a-zA-Z0-9_]+\\s*(re:|:)?\\s*|http\\S+|https\\S+|&amp;|&lt;|&gt;|[0-9]+", "", nrc_for_keyword_texts_cleaned, ignore.case = TRUE)
    nrc_for_keyword_texts_cleaned <- gsub("\\s+", " ", nrc_for_keyword_texts_cleaned)
    nrc_for_keyword_texts_cleaned <- trimws(nrc_for_keyword_texts_cleaned)
    
    if(length(nrc_for_keyword_texts_cleaned) > 0){
      nrc_scores_for_keyword <- get_nrc_sentiment(nrc_for_keyword_texts_cleaned)
      
      if (nrow(nrc_scores_for_keyword) > 0 && ncol(nrc_scores_for_keyword) >= 8) {
        emotion_columns_nrc <- c("anger", "anticipation", "disgust", "fear", "joy", "sadness", "surprise", "trust")
        nrc_to_plot_keyword <- nrc_scores_for_keyword[, intersect(emotion_columns_nrc, colnames(nrc_scores_for_keyword)), drop = FALSE]
        
        if(ncol(nrc_to_plot_keyword) > 0 && all(sapply(nrc_to_plot_keyword, is.numeric)) && sum(colSums(nrc_to_plot_keyword)) > 0) { # Έλεγχος αν υπάρχουν τιμές για plot
          print(paste("Generating NRC plot for keyword:", keyword_item))
          barplot(
            sort(colSums(prop.table(nrc_to_plot_keyword))), 
            horiz = TRUE, 
            cex.names = 0.7, 
            las = 1, 
            main = paste("NRC Emotions for Tweets Containing '", keyword_item, "'\n(% of emotion mentions)"),
            xlab="Percentage of Emotion Mentions", 
            col = brewer.pal(min(8, ncol(nrc_to_plot_keyword)), "Pastel2")
          )
        } else {
          print(paste("Not enough valid NRC data to plot for keyword:", keyword_item))
        }
      }
    } else {
      print(paste("No text available for NRC analysis for keyword:", keyword_item))
    }
    print("----------------------------------------------------") 
    
  } else {
    print(paste("Not enough tweets found (found", num_keyword_tweets, ") for keyword:", keyword_item, "- Skipping."))
    print("----------------------------------------------------") 
  }
} # Τέλος του loop για τις λέξεις-κλειδιά

# Εκτύπωση και οπτικοποίηση του συγκεντρωτικού πίνακα αποτελεσμάτων για τις λέξεις-κλειδιά
if (nrow(keyword_sentiment_summary_df) > 0) {
  rownames(keyword_sentiment_summary_df) <- NULL # Καθαρισμός rownames
  print("Summary of sentiment analysis by keyword:")
  print(keyword_sentiment_summary_df)
  
  # 1. Γράφημα Μέσου Συναισθήματος (Syuzhet) ανά Λέξη-Κλειδί
  print("Generating plot for average sentiment by keyword...")
  keyword_avg_sent_plot <- ggplot(keyword_sentiment_summary_df, 
                                  aes(x = reorder(keyword, -avg_sentiment_syuzhet), # Ταξινόμηση
                                      y = avg_sentiment_syuzhet, 
                                      fill = keyword)) +
    geom_col(show.legend = FALSE, width=0.7) + # geom_col αντί για geom_bar(stat="identity")
    geom_text(aes(label=round(avg_sentiment_syuzhet, 2)), vjust=-0.5, size=3.5, fontface="bold", color="black") +
    labs(
      title = "Μέσο Συναίσθημα (Syuzhet) ανά Λέξη-Κλειδί",
      subtitle = "Βασισμένο σε tweets που περιέχουν την αντίστοιχη λέξη-κλειδί",
      x = "Λέξη-Κλειδί",
      y = "Μέσο Σκορ Συναισθήματος"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, face="bold"),
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      plot.subtitle = element_text(hjust = 0.5, size=10, margin=margin(b=10)),
      axis.title = element_text(face="bold")
    )
  print(keyword_avg_sent_plot)
  
  # 2. Γράφημα Κατανομής Θετικού/Ουδέτερου/Αρνητικού (%) ανά Λέξη-Κλειδί
  print("Generating plot for sentiment distribution by keyword...")
  # Μετασχηματισμός του keyword_sentiment_summary_df σε long format για το ggplot
  library(tidyr) # Για το pivot_longer (αν δεν έχει φορτωθεί ήδη)
  
  keyword_dist_long <- keyword_sentiment_summary_df %>%
    select(keyword, perc_positive, perc_neutral, perc_negative) %>%
    pivot_longer(cols = c(perc_positive, perc_neutral, perc_negative), 
                 names_to = "sentiment_category", 
                 values_to = "percentage") %>%
    # Αλλαγή των ονομάτων για καλύτερη εμφάνιση στο legend και ταξινόμηση
    mutate(sentiment_category = recode(sentiment_category,
                                       "perc_positive" = "Θετικό",
                                       "perc_neutral" = "Ουδέτερο",
                                       "perc_negative" = "Αρνητικό")) %>%
    mutate(sentiment_category = factor(sentiment_category, levels = c("Θετικό", "Ουδέτερο", "Αρνητικό"))) # Ορίζουμε τη σειρά
  
  keyword_sentiment_dist_plot <- ggplot(keyword_dist_long, 
                                        aes(x = keyword, y = percentage, fill = sentiment_category)) +
    geom_bar(stat = "identity", position = position_dodge(width = 0.9), width=0.8) + # position="dodge" για μπάρες δίπλα-δίπλα
    geom_text(aes(label=paste0(round(percentage,0),"%")), 
              position=position_dodge(width=0.9), vjust=-0.4, size=3, fontface="bold") + # Προσθήκη ποσοστών
    labs(
      title = "Κατανομή Συναισθήματος (%) ανά Λέξη-Κλειδί",
      subtitle = "Ποσοστό θετικών, ουδέτερων και αρνητικών tweets για κάθε λέξη-κλειδί",
      x = "Λέξη-Κλειδί",
      y = "Ποσοστό Tweets (%)",
      fill = "Κατηγορία Συναισθήματος"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, face="bold"),
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      plot.subtitle = element_text(hjust = 0.5, size = 10, margin=margin(b=10)),
      axis.title = element_text(face="bold"),
      legend.title = element_text(face="bold"),
      legend.position = "top" # Το legend πάνω για να μην πιάνει χώρο στο πλάι
    ) +
    scale_fill_manual(values = c("Θετικό" = "seagreen3", "Ουδέτερο" = "lightgoldenrodyellow", "Αρνητικό" = "salmon")) + # Custom χρώματα
    scale_y_continuous(labels = scales::percent_format(scale = 1)) # Για να δείχνει τον άξονα Υ ως ποσοστό
  
  print(keyword_sentiment_dist_plot)
  
} else {
  print("No keyword sentiment summary data to plot.")
}

print("--- FINISHED SECTION 6.5 (KEYWORDS) ---")


# --- STARTING SECTION 6.6: BONUS - User Clustering based on Sentiment ---
print("--- STARTING SECTION 6.6: BONUS - User Clustering based on Sentiment ---")

# Προϋπόθεση: Το dataframe user_sentiment_summary υπάρχει από το Τμήμα 6.1
# και περιέχει τουλάχιστον τις στήλες: Username, avg_sentiment_score, num_tweets, 
# num_positive_tweets, num_negative_tweets, num_neutral_tweets

if (exists("user_sentiment_summary") && nrow(user_sentiment_summary) > 1) { # Χρειαζόμαστε τουλάχιστον 2 χρήστες για clustering
  
  print(paste("Number of users available for clustering (with >=5 tweets):", nrow(user_sentiment_summary)))
  # print(head(user_sentiment_summary)) # Για να δείτε τα δεδομένα εισόδου
  
  # 1. Προετοιμασία Δεδομένων για Clustering
  # Επιλέγουμε τις μεταβλητές που θα χρησιμοποιήσουμε.
  # Θα δημιουργήσουμε ποσοστά για τα θετικά/αρνητικά/ουδέτερα tweets
  
  user_clustering_features <- user_sentiment_summary %>%
    mutate(
      perc_positive = num_positive_tweets / num_tweets,
      perc_negative = num_negative_tweets / num_tweets,
      perc_neutral = num_neutral_tweets / num_tweets
    ) %>%
    # Επιλογή των στηλών που θα χρησιμοποιηθούν για το clustering
    # Επιλέγουμε στήλες που δείχνουν το "προφίλ συναισθήματος" του χρήστη
    # Παραδείγματα: avg_sentiment_score, perc_positive, perc_negative
    # Μπορείτε να προσθέσετε ή να αφαιρέσετε μεταβλητές εδώ
    select(Username, avg_sentiment_score, perc_positive, perc_negative) # Ας δοκιμάσουμε με αυτές τις τρεις αρχικά
  
  # Αφαίρεση χρηστών που μπορεί να έχουν NA μετά τους υπολογισμούς (π.χ., αν num_tweets ήταν 0 για κάποιο λόγο)
  user_clustering_features_clean <- na.omit(user_clustering_features) 
  
  if (nrow(user_clustering_features_clean) < 3) { # Χρειαζόμαστε τουλάχιστον k+1 χρήστες για k clusters
    print("Not enough users with complete data for meaningful clustering after NA removal (need at least 3 for k=2).")
  } else {
    print(paste("Number of users for clustering after NA removal:", nrow(user_clustering_features_clean)))
    
    # Κρατάμε τα Usernames για να τα αντιστοιχίσουμε μετά, και παίρνουμε μόνο τις αριθμητικές στήλες για το clustering
    user_ids_for_clustering <- user_clustering_features_clean$Username
    data_to_cluster <- user_clustering_features_clean %>% select(-Username) 
    
    # Έλεγχος αν όλες οι στήλες είναι αριθμητικές
    if(!all(sapply(data_to_cluster, is.numeric))) {
      print("Error: Not all columns selected for clustering are numeric. Please check data_to_cluster.")
      print(str(data_to_cluster))
    } else {
      # Κλιμάκωση (Scaling) των δεδομένων
      print("Scaling data for clustering...")
      scaled_data_to_cluster <- scale(data_to_cluster)
      # print(head(scaled_data_to_cluster))
      
      # 2. Επιλογή Αριθμού Συστάδων (k) - Μέθοδος του Αγκώνα (Elbow Method)
      # Θα δοκιμάσουμε από 1 έως max_k συστάδες
      max_k_elbow <- min(10, nrow(scaled_data_to_cluster) - 1) 
      if (max_k_elbow < 2) {
        print("Not enough distinct data points to perform Elbow method (need at least k=2). Skipping k determination.")
        chosen_k_final <- 3 # Ορίζουμε ένα default k αν δεν μπορούμε να κάνουμε elbow
      } else {
        print(paste("Determining optimal k using Elbow Method (up to k=", max_k_elbow, ")..."))
        set.seed(123) # Για αναπαραγωγιμότητα
        # total within sum of square
        wss <- sapply(1:max_k_elbow, function(k_val){kmeans(scaled_data_to_cluster, k_val, nstart=25, iter.max=15)$tot.withinss})
        
        elbow_plot_data <- data.frame(k = 1:max_k_elbow, wss = wss)
        elbow_plot <- ggplot(elbow_plot_data, aes(x = k, y = wss)) +
          geom_line(color="blue", linewidth=1) + 
          geom_point(color="blue", size=3) +
          labs(title = "Μέθοδος του Αγκώνα για Επιλογή Βέλτιστου k",
               x = "Αριθμός Συστάδων (k)", 
               y = "Total Within Sum of Squares (WSS)") +
          scale_x_continuous(breaks = 1:max_k_elbow) + 
          theme_minimal(base_size = 12) +
          theme(plot.title = element_text(hjust = 0.5, face="bold"))
        print(elbow_plot)
        
        # Ο χρήστης επιλέγει το k από το γράφημα
        # Για αυτόματη εκτέλεση, μπορείτε να ορίσετε ένα k, π.χ., chosen_k_final <- 3
        chosen_k_input <- readline(prompt=paste("Παρακαλώ, εισάγετε τον επιθυμητό αριθμό συστάδων (k) από το γράφημα του αγκώνα (π.χ., 3, 4), μέχρι", max_k_elbow, ": "))
        chosen_k_final <- suppressWarnings(as.integer(chosen_k_input)) # suppressWarnings για το NA αν ο χρήστης πατήσει enter
      }
      
      if (is.na(chosen_k_final) || chosen_k_final < 2 || chosen_k_final > max_k_elbow) {
        print(paste("Μη έγκυρη επιλογή για k. Επιλέγεται k=3 ως προεπιλογή."))
        chosen_k_final <- 3 # Προεπιλεγμένο k αν η επιλογή είναι άκυρη
      }
      
      print(paste("Performing k-means clustering with k =", chosen_k_final, "..."))
      # 3. Εφαρμογή Αλγορίθμου K-means
      set.seed(42) # Για αναπαραγωγιμότητα του k-means
      kmeans_result <- kmeans(scaled_data_to_cluster, centers = chosen_k_final, nstart = 50, iter.max = 50) # Αυξημένο nstart/iter.max
      
      # Προσθήκη της συστάδας στο dataframe user_clustering_features_clean
      user_clustering_features_clean$cluster <- factor(kmeans_result$cluster) # Μετατροπή σε factor για το ggplot
      
      print("Cluster assignments for users (first few):")
      print(head(user_clustering_features_clean))
      print("Cluster sizes:")
      print(table(user_clustering_features_clean$cluster))
      
      # 4. Επισκόπηση και Ερμηνεία των Συστάδων
      # Υπολογισμός των μέσων τιμών των αρχικών μεταβλητών (πριν το scaling) για κάθε cluster
      cluster_profile_summary <- user_clustering_features_clean %>%
        group_by(cluster) %>%
        summarise(
          count_users = n(),
          avg_sentiment_score = mean(avg_sentiment_score, na.rm=TRUE),
          avg_perc_positive = mean(perc_positive, na.rm=TRUE) * 100, # Ως ποσοστό
          avg_perc_negative = mean(perc_negative, na.rm=TRUE) * 100, # Ως ποσοστό
          # avg_perc_neutral = mean(perc_neutral, na.rm=TRUE) * 100, # Αν είχαμε το perc_neutral
          .groups = 'drop'
        )
      print("Summary characteristics for each cluster:")
      print(cluster_profile_summary)
      
      # 5. Οπτικοποίηση των Συστάδων
      # Scatter Plot (π.χ., avg_sentiment_score vs perc_positive)
      if (all(c("avg_sentiment_score", "perc_positive") %in% colnames(user_clustering_features_clean))) {
        print("Generating cluster plot (avg_sentiment vs perc_positive)...")
        
        # Κεντροειδή (πρέπει να τα "απο-κλιμακώσουμε" ή να σχεδιάσουμε τα κλιμακωμένα δεδομένα)
        # Για απλότητα, θα σχεδιάσουμε τα μη-κλιμακωμένα δεδομένα και θα σημειώσουμε τα κεντροειδή του cluster_profile_summary
        
        cluster_scatter_plot <- ggplot(user_clustering_features_clean, 
                                       aes(x = avg_sentiment_score, y = perc_positive, color = cluster, shape = cluster)) +
          geom_point(alpha = 0.7, size = 3) +
          # Σημείωση των κεντροειδών από το summary table (μέσες τιμές των μη-κλιμακωμένων χαρακτηριστικών)
          geom_point(data = cluster_profile_summary, 
                     aes(x = avg_sentiment_score, y = avg_perc_positive / 100), # Διαιρούμε με 100 αν το perc_positive στο summary είναι 0-100
                     size = 6, stroke = 1.5) + 
          geom_text(data = cluster_profile_summary,
                    aes(x = avg_sentiment_score, y = avg_perc_positive / 100, label = cluster),
                    vjust = -1, color="black", fontface="bold") + 
          scale_color_brewer(palette = "Set1", name = "Συστάδα") +
          scale_shape_discrete(name = "Συστάδα") +
          labs(
            title = paste("Ομαδοποίηση Χρηστών (k=", chosen_k_final, ") βάσει Συναισθήματος"),
            subtitle = "Προβολή: Μέσο Σκορ Συναισθήματος vs Ποσοστό Θετικών Tweets (%)",
            x = "Μέσο Σκορ Συναισθήματος (Syuzhet)",
            y = "Ποσοστό Θετικών Tweets (%)"
          ) +
          scale_y_continuous(labels = scales::percent_format(scale = 100)) + # Για να δείχνει το y ως ποσοστό (αφού το perc_positive είναι 0-1)
          theme_minimal(base_size = 12) +
          theme(
            plot.title = element_text(hjust = 0.5, face="bold"),
            plot.subtitle = element_text(hjust = 0.5),
            legend.title = element_text(face="bold")
          )
        print(cluster_scatter_plot)
      } else {
        print("Cannot create scatter plot due to missing columns for x or y aesthetics.")
      }
      
    } # Τέλος του if για έγκυρο k
  } # Τέλος του if για αριθμητικές στήλες
} # Τέλος του if για αρκετούς χρήστες μετά το NA removal
else {
  print("user_sentiment_summary dataframe not found, is empty, or has too few rows for clustering.")
  if(exists("user_sentiment_summary")) print(paste("Rows in user_sentiment_summary:", nrow(user_sentiment_summary)))
}
print("--- FINISHED SECTION 6.6 (BONUS - User Clustering) ---")


# --- STARTING SECTION 6.9: BONUS - K-means User Clustering based on Average NRC Emotions ---
print("--- STARTING SECTION 6.9: BONUS - K-means User Clustering based on Average NRC Emotions ---")

# Προϋπόθεση: Το dataframe tweets_data υπάρχει και περιέχει τις στήλες nrc_emotionname
# (π.χ., nrc_anger, nrc_anticipation, κ.λπ.) για κάθε tweet, από το Βήμα 3.

# 1. Υπολογισμός Μέσων Σκορ Συναισθημάτων NRC ανά Χρήστη
print("Calculating average NRC emotion scores per user...")

# Ονόματα των αρχικών στηλών NRC στο tweets_data (χωρίς το 'avg_')
nrc_original_columns <- c("nrc_anger", "nrc_anticipation", "nrc_disgust", "nrc_fear", 
                          "nrc_joy", "nrc_sadness", "nrc_surprise", "nrc_trust")

if (!all(nrc_original_columns %in% colnames(tweets_data))) {
  print("Error: Not all required original NRC emotion columns found in tweets_data for aggregation.")
  print(paste("Missing columns in tweets_data:", paste(nrc_original_columns[!nrc_original_columns %in% colnames(tweets_data)], collapse=", ")))
} else if (!"Username" %in% colnames(tweets_data)) {
  print("Error: 'Username' column not found in tweets_data.")
} else {
  
  user_avg_nrc_emotions <- tweets_data %>%
    filter(!is.na(Username) & Username != "") %>%
    group_by(Username) %>%
    summarise(
      num_tweets_for_nrc_user_clustering = n(), 
      avg_nrc_anger = mean(nrc_anger, na.rm = TRUE),
      avg_nrc_anticipation = mean(nrc_anticipation, na.rm = TRUE),
      avg_nrc_disgust = mean(nrc_disgust, na.rm = TRUE),
      avg_nrc_fear = mean(nrc_fear, na.rm = TRUE),
      avg_nrc_joy = mean(nrc_joy, na.rm = TRUE),
      avg_nrc_sadness = mean(nrc_sadness, na.rm = TRUE),
      avg_nrc_surprise = mean(nrc_surprise, na.rm = TRUE),
      avg_nrc_trust = mean(nrc_trust, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    filter(num_tweets_for_nrc_user_clustering >= 5) 
  
  print(paste("Number of users for NRC-based clustering (with >=5 tweets):", nrow(user_avg_nrc_emotions)))
  
  if (nrow(user_avg_nrc_emotions) < 3) { 
    print("Not enough users with sufficient tweets for meaningful NRC-based clustering.")
  } else {
    
    # 2. Προετοιμασία Δεδομένων για Clustering
    # Ονόματα των στηλών χαρακτηριστικών όπως είναι στο user_avg_nrc_emotions (με το 'avg_')
    avg_nrc_feature_names <- c("avg_nrc_anger", "avg_nrc_anticipation", "avg_nrc_disgust", "avg_nrc_fear",
                               "avg_nrc_joy", "avg_nrc_sadness", "avg_nrc_surprise", "avg_nrc_trust")
    
    if(!all(avg_nrc_feature_names %in% colnames(user_avg_nrc_emotions))) {
      stop("CRITICAL Error: Could not find all 'avg_nrc_' prefixed columns in user_avg_nrc_emotions after summarise. Check column naming.")
    }
    
    # Επιλέγουμε μόνο τα χαρακτηριστικά για clustering
    features_for_nrc_user_clustering <- user_avg_nrc_emotions %>%
      select(all_of(avg_nrc_feature_names))
    
    # Κρατάμε τα Usernames για να αντιστοιχίσουμε τις συστάδες αργότερα
    original_usernames_for_nrc_clustering <- user_avg_nrc_emotions$Username
    
    # Αφαίρεση γραμμών με NA στα επιλεγμένα χαρακτηριστικά (αν υπάρχουν)
    complete_cases_indices <- complete.cases(features_for_nrc_user_clustering)
    features_for_nrc_user_clustering_clean <- features_for_nrc_user_clustering[complete_cases_indices, ]
    usernames_actually_clustered <- original_usernames_for_nrc_clustering[complete_cases_indices]
    
    if (nrow(features_for_nrc_user_clustering_clean) < 3) {
      print("Not enough users after NA removal from NRC features for NRC-based clustering.")
    } else {
      print(paste("Number of users for NRC-based clustering after NA removal from features:", nrow(features_for_nrc_user_clustering_clean)))
      
      # 3. Κλιμάκωση (Scaling) των Δεδομένων
      print("Scaling average NRC emotion data for user clustering...")
      scaled_avg_nrc_data_for_users <- scale(features_for_nrc_user_clustering_clean)
      scaled_avg_nrc_data_for_users <- as.data.frame(scaled_avg_nrc_data_for_users)
      scaled_avg_nrc_data_for_users[is.na(scaled_avg_nrc_data_for_users)] <- 0
      
      # 4. Επιλογή Αριθμού Συστάδων (k) - Μέθοδος του Αγκώνα
      max_k_nrc_user <- min(10, nrow(scaled_avg_nrc_data_for_users) - 1)
      if (max_k_nrc_user < 2) {
        print("Not enough data points for Elbow method in NRC user clustering. Setting k=3 by default.")
        chosen_k_nrc_user <- 3
      } else {
        print(paste("Determining optimal k for NRC user clustering (Elbow Method up to k=", max_k_nrc_user, ")..."))
        set.seed(123) 
        wss_nrc_user <- sapply(1:max_k_nrc_user, function(k_val){
          kmeans(scaled_avg_nrc_data_for_users, k_val, nstart=30, iter.max=20)$tot.withinss
        })
        
        elbow_plot_nrc_user_data <- data.frame(k = 1:max_k_nrc_user, wss = wss_nrc_user)
        elbow_plot_nrc_user <- ggplot(elbow_plot_nrc_user_data, aes(x = k, y = wss)) +
          geom_line(color="darkgreen", linewidth=1) +
          geom_point(color="darkgreen", size=3) +
          labs(title = "Elbow Method for NRC User Clustering (k selection)",
               x = "Number of Clusters (k)",
               y = "Total Within Sum of Squares (WSS)") +
          scale_x_continuous(breaks = 1:max_k_nrc_user) +
          theme_minimal(base_size = 12) +
          theme(plot.title = element_text(hjust = 0.5, face="bold"))
        print(elbow_plot_nrc_user)
        
        chosen_k_input_nrc_user <- readline(prompt=paste("NRC User Clustering: Enter desired k from elbow plot (e.g., 3, up to", max_k_nrc_user, "): "))
        chosen_k_nrc_user <- suppressWarnings(as.integer(chosen_k_input_nrc_user))
      }
      
      if (is.na(chosen_k_nrc_user) || chosen_k_nrc_user < 2 || chosen_k_nrc_user > max_k_nrc_user) {
        print(paste("Invalid k for NRC User Clustering. Defaulting to k=3."))
        chosen_k_nrc_user <- 3 
      }
      print(paste("Performing k-means for NRC User Clustering with k =", chosen_k_nrc_user, "..."))
      
      # 5. Εφαρμογή Αλγορίθμου K-means
      set.seed(42) 
      kmeans_nrc_user_result <- kmeans(scaled_avg_nrc_data_for_users, centers = chosen_k_nrc_user, nstart = 50, iter.max=50)
      
      # Αντιστοίχιση των συστάδων πίσω στους χρήστες
      results_df_nrc_user_clusters <- data.frame(
        Username = usernames_actually_clustered, 
        nrc_user_cluster = factor(kmeans_nrc_user_result$cluster)
      )
      
      # Ενώνουμε τις συστάδες με το αρχικό user_avg_nrc_emotions για πλήρη ανάλυση
      user_avg_nrc_emotions_with_clusters <- left_join(user_avg_nrc_emotions, results_df_nrc_user_clusters, by = "Username")
      
      print("NRC User Cluster assignments (first few users with assigned clusters):")
      print(head(user_avg_nrc_emotions_with_clusters %>% filter(!is.na(nrc_user_cluster)) %>% select(Username, nrc_user_cluster, all_of(avg_nrc_feature_names))))
      
      print("NRC User Cluster sizes:")
      print(table(user_avg_nrc_emotions_with_clusters$nrc_user_cluster))
      
      # 6. Επισκόπηση και Ερμηνεία των Συστάδων NRC Χρηστών
      if(sum(!is.na(user_avg_nrc_emotions_with_clusters$nrc_user_cluster)) > 0) { # Ελέγχουμε αν υπάρχουν χρήστες σε συστάδες
        nrc_user_cluster_profile_summary <- user_avg_nrc_emotions_with_clusters %>%
          filter(!is.na(nrc_user_cluster)) %>% 
          group_by(nrc_user_cluster) %>%
          summarise(
            count_users_in_nrc_cluster = n(),
            across(all_of(avg_nrc_feature_names), ~mean(.x, na.rm = TRUE)),
            .groups = 'drop'
          )
        print("Summary characteristics for each NRC User Cluster:")
        print(nrc_user_cluster_profile_summary)
        
        # 7. Οπτικοποίηση των Συστάδων NRC Χρηστών
        if (nrow(nrc_user_cluster_profile_summary) > 0) {
          library(tidyr) 
          nrc_user_centroids_long <- nrc_user_cluster_profile_summary %>%
            select(-count_users_in_nrc_cluster) %>%
            pivot_longer(cols = -nrc_user_cluster, names_to = "nrc_emotion", values_to = "average_score") %>%
            mutate(nrc_emotion = sub("avg_nrc_", "", nrc_emotion)) 
          
          nrc_user_cluster_plot <- ggplot(nrc_user_centroids_long, 
                                          aes(x = nrc_emotion, y = average_score, fill = nrc_emotion)) +
            geom_col(show.legend = FALSE) +
            facet_wrap(~ nrc_user_cluster, ncol = 1, scales = "free_y") + 
            labs(
              title = "Προφίλ Συναισθημάτων NRC ανά Συστάδα Χρηστών",
              subtitle = paste("K-means Clustering με k =", chosen_k_nrc_user),
              x = "Βασικό Συναίσθημα NRC",
              y = "Μέσο Σκορ Συναισθήματος ανά Χρήστη στη Συστάδα"
            ) +
            theme_minimal(base_size = 10) +
            theme(
              axis.text.x = element_text(angle = 45, hjust = 1, face="bold"),
              plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
              plot.subtitle = element_text(hjust = 0.5, size = 12),
              strip.text = element_text(face="bold", size=12) 
            )
          print(nrc_user_cluster_plot)
        }
      } else {
        print("No users were assigned to NRC clusters. Cannot create profile summary or plot.")
      }
    } 
  } 
} 
print("--- FINISHED SECTION 6.9 (BONUS - K-means User Clustering based on Average NRC Emotions) ---")


# --- STARTING SECTION 6.7: BONUS - User Clustering with DBSCAN ---
print("--- STARTING SECTION 6.7: BONUS - User Clustering with DBSCAN ---")

# Προϋπόθεση: Το dataframe scaled_data_to_cluster υπάρχει από το Τμήμα 6.6
# και το user_clustering_features_clean επίσης (για να προσθέσουμε τα αποτελέσματα του dbscan)

if (exists("scaled_data_to_cluster") && nrow(scaled_data_to_cluster) > 1 &&
    exists("user_clustering_features_clean") && nrow(user_clustering_features_clean) == nrow(scaled_data_to_cluster)) {
  
  print(paste("Number of users available for DBSCAN clustering:", nrow(scaled_data_to_cluster)))
  
  # Φόρτωση του πακέτου (αν δεν έχει γίνει ήδη). Το fpc περιέχει dbscan. 
  # Υπάρχει και το πακέτο dbscan που είναι πιο εξειδικευμένο. Ας χρησιμοποιήσουμε το fpc όπως στο παράδειγμά σας.
  if (!requireNamespace("fpc", quietly = TRUE)) {
    install.packages("fpc")
  }
  library(fpc)
  
  # Εναλλακτικά, αν θέλετε να χρησιμοποιήσετε το πακέτο dbscan:
  # if (!requireNamespace("dbscan", quietly = TRUE)) {
  #   install.packages("dbscan")
  # }
  # library(dbscan) # Περιέχει και το kNNdistplot
  
  # 1. Καθορισμός Παραμέτρων eps και MinPts για DBSCAN
  # MinPts: Ένας κανόνας είναι να το θέτουμε σε dim(data) * 2 (διπλάσιο των διαστάσεων) ή τουλάχιστον 3.
  # Εμείς έχουμε 3 χαρακτηριστικά (avg_sentiment_score, perc_positive, perc_negative) στο data_to_cluster.
  # Άρα, dim = 3. MinPts = 3*2 = 6. Ή μπορούμε να δοκιμάσουμε MinPts = 5 όπως στο παράδειγμά σας dbscan.R.
  # Ας δοκιμάσουμε με MinPts = 5.
  min_pts_dbscan <- 5 
  print(paste("Chosen MinPts for DBSCAN:", min_pts_dbscan))
  
  # Εύρεση κατάλληλης τιμής για το eps:
  # Χρησιμοποιούμε το kNNdistplot για να μας βοηθήσει. Ψάχνουμε για ένα "γόνατο" (knee) στο γράφημα.
  # Το k στο kNNdistplot πρέπει να είναι ίσο με το MinPts-1 (ή το MinPts, ανάλογα την υλοποίηση).
  # Η συνάρτηση kNNdistplot είναι στο πακέτο dbscan. Αν δεν το έχετε, μπορείτε να δοκιμάσετε τιμές για το eps.
  if (requireNamespace("dbscan", quietly = TRUE)) {
    library(dbscan)
    print("Generating k-NN distance plot to help choose eps...")
    kNNdistplot(scaled_data_to_cluster, k = min_pts_dbscan -1 ) # k = MinPts - 1
    abline(h = 1.5, lty = 2, col = "red") # Παράδειγμα γραμμής - προσαρμόστε το h με βάση το γράφημά σας
    # Κοιτάξτε το γράφημα και επιλέξτε μια τιμή για το eps όπου η καμπύλη αρχίζει να ανεβαίνει απότομα.
    # Εδώ θα πρέπει να βάλετε την τιμή που βλέπετε από το γράφημα:
    # eps_value <- as.numeric(readline(prompt="Enter the chosen eps value based on the k-NN distance plot (e.g., 0.5, 1.0, 1.5): "))
    # Για αυτόματη εκτέλεση, θα βάλω μια τιμή, αλλά ιδανικά θα την επιλέγατε από το γράφημα.
    # Οι τιμές των scaled δεδομένων είναι συνήθως μικρές.
    eps_value_suggestion <- 1.5 # ΠΡΟΣΑΡΜΟΣΤΕ ΑΥΤΟ ΜΕ ΒΑΣΗ ΤΟ ΓΡΑΦΗΜΑ ΣΑΣ!
    print(paste("Suggested eps (based on abline, ADJUST MANUALLY):", eps_value_suggestion))
    # Εδώ μπορείτε είτε να βάλετε την τιμή χειροκίνητα είτε να συνεχίσετε με την πρόταση.
    # Για αυτό το παράδειγμα, θα χρησιμοποιήσω την πρόταση.
    eps_chosen_dbscan <- eps_value_suggestion 
  } else {
    print("Package 'dbscan' not found for kNNdistplot. Choosing a default eps value, this might need tuning.")
    eps_chosen_dbscan <- 0.5 # Default αν δεν υπάρχει το dbscan πακέτο - χρειάζεται σίγουρα ρύθμιση
  }
  
  if (is.na(eps_chosen_dbscan) || eps_chosen_dbscan <= 0) {
    print("Invalid eps value chosen. Using a default of 0.5. This might need tuning.")
    eps_chosen_dbscan <- 0.5
  }
  print(paste("Using eps =", eps_chosen_dbscan, "and MinPts =", min_pts_dbscan))
  
  # 2. Εφαρμογή DBSCAN
  print("Performing DBSCAN clustering...")
  set.seed(123) # Για αναπαραγωγιμότητα (αν και το dbscan είναι γενικά ντετερμινιστικό)
  dbscan_result <- NULL
  dbscan_error <- NULL
  tryCatch({
    # Χρησιμοποιούμε fpc::dbscan όπως στο παράδειγμά σας
    dbscan_result <- fpc::dbscan(scaled_data_to_cluster, eps = eps_chosen_dbscan, MinPts = min_pts_dbscan)
  }, error = function(e) {
    dbscan_error <<- e
  })
  
  if (!is.null(dbscan_error)) {
    print(paste("ERROR during DBSCAN execution:", dbscan_error$message))
  } else if (is.null(dbscan_result)) {
    print("DBSCAN execution did not produce a result.")
  } else {
    print("DBSCAN clustering completed.")
    # Τα αποτελέσματα είναι στο dbscan_result$cluster
    # Το Cluster 0 αναφέρεται σε outliers (noise)
    
    # Προσθήκη των αποτελεσμάτων DBSCAN στο user_clustering_features_clean
    user_clustering_features_clean$dbscan_cluster <- factor(dbscan_result$cluster)
    
    print("DBSCAN Cluster assignments for users (first few):")
    print(head(user_clustering_features_clean[, c("Username", "dbscan_cluster")]))
    print("DBSCAN Cluster sizes (Cluster 0 = Noise/Outliers):")
    print(table(user_clustering_features_clean$dbscan_cluster))
    
    # 3. Επισκόπηση και Ερμηνεία των Συστάδων DBSCAN (εξαιρώντας τον θόρυβο)
    if (any(dbscan_result$cluster != 0)) { # Αν βρέθηκαν πραγματικές συστάδες εκτός από θόρυβο
      dbscan_cluster_summary <- user_clustering_features_clean %>%
        filter(dbscan_cluster != "0") %>% # Εξαιρούμε τον θόρυβο (cluster 0) από τη σύνοψη
        group_by(dbscan_cluster) %>%
        summarise(
          count_users = n(),
          avg_sentiment_score = mean(avg_sentiment_score, na.rm=TRUE),
          avg_perc_positive = mean(perc_positive, na.rm=TRUE) * 100,
          avg_perc_negative = mean(perc_negative, na.rm=TRUE) * 100,
          .groups = 'drop'
        )
      print("Summary characteristics for each DBSCAN cluster (excluding noise):")
      print(dbscan_cluster_summary)
    } else {
      print("DBSCAN only identified noise points (cluster 0) or no clusters.")
    }
    
    # 4. Οπτικοποίηση των Συστάδων DBSCAN
    # Μπορούμε να χρησιμοποιήσουμε παρόμοιο scatter plot με του k-means
    # Χρωματίζουμε τον θόρυβο (cluster 0) με διαφορετικό τρόπο (π.χ., γκρι)
    
    if (all(c("avg_sentiment_score", "perc_positive") %in% colnames(user_clustering_features_clean))) {
      print("Generating DBSCAN cluster plot (avg_sentiment vs perc_positive)...")
      
      dbscan_plot <- ggplot(user_clustering_features_clean, 
                            aes(x = avg_sentiment_score, y = perc_positive, 
                                color = dbscan_cluster, shape = dbscan_cluster)) +
        geom_point(alpha = 0.7, size = 3) +
        scale_color_manual(name = "DBSCAN Cluster", 
                           values = c("0" = "grey50", # Χρώμα για τον θόρυβο
                                      brewer.pal(n = max(1, length(unique(dbscan_result$cluster[dbscan_result$cluster!=0]))), name = "Set1"))) + # Χρώματα για τις συστάδες
        scale_shape_manual(name = "DBSCAN Cluster",
                           values = c("0" = 4, # Σχήμα Χ για τον θόρυβο
                                      rep(16, length(unique(dbscan_result$cluster[dbscan_result$cluster!=0]))))) + # Κύκλοι για τις συστάδες
        labs(
          title = "User Clustering with DBSCAN",
          subtitle = "Avg. Sentiment Score vs. Percentage of Positive Tweets",
          x = "Average Sentiment Score (Syuzhet)",
          y = "Percentage of Positive Tweets"
        ) +
        scale_y_continuous(labels = scales::percent_format(scale = 100)) +
        theme_minimal(base_size = 12) +
        theme(
          plot.title = element_text(hjust = 0.5, face="bold"),
          plot.subtitle = element_text(hjust = 0.5),
          legend.title = element_text(face="bold")
        )
      print(dbscan_plot)
    } else {
      print("Cannot create DBSCAN scatter plot due to missing columns.")
    }
    
    # Εναλλακτική οπτικοποίηση με fpc::plotcluster (αν θέλετε να τη δοκιμάσετε)
    # Αυτή η συνάρτηση προσπαθεί να κάνει PCA για να μειώσει τις διαστάσεις αν έχετε > 2 χαρακτηριστικά
    # print("Attempting fpc::plotcluster for DBSCAN results...")
    # tryCatch({
    #   fpc::plotcluster(scaled_data_to_cluster, dbscan_result$cluster)
    # }, error = function(e_fpc) {
    #   print(paste("Error in fpc::plotcluster:", e_fpc$message))
    # })
    
  } # Τέλος του else για επιτυχή εκτέλεση dbscan
} else {
  print("scaled_data_to_cluster or user_clustering_features_clean not found, or not enough rows. Cannot perform DBSCAN.")
  if(exists("scaled_data_to_cluster")) print(paste("Rows in scaled_data_to_cluster:", nrow(scaled_data_to_cluster)))
  if(exists("user_clustering_features_clean")) print(paste("Rows in user_clustering_features_clean:", nrow(user_clustering_features_clean)))
}
print("--- FINISHED SECTION 6.7 (BONUS - User Clustering with DBSCAN) ---")

print("--- SCRIPT EXECUTION COMPLETED (PLOTS WILL APPEAR IN PLOTS PANE) ---")
# Το BONUS (Clustering χρηστών) μπορεί να προστεθεί εδώ όταν είστε έτοιμοι.