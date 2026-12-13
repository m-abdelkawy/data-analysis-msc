
# ============================================================
# WEEK 8 ACTIVITY: TEXT MINING & SOCIAL NETWORK ANALYSIS
# ============================================================

# Install once if needed:
# install.packages(c("tm", "wordcloud", "RColorBrewer", "igraph"))

# Install and load required packages
required_packages <- c("tm", "wordcloud", "RColorBrewer", "igraph")
missing_packages <- required_packages[!sapply(required_packages, requireNamespace, quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, dependencies = TRUE)
}


library(tm)
library(wordcloud)
library(RColorBrewer)
library(igraph)

# ============================================================
# PART 1: TEXT MINING
# ============================================================

# 1. Load and inspect dataset
reviews <- read.csv("../datasets/customer_reviews.csv")

dim(reviews)
colSums(is.na(reviews))
head(reviews)
length(unique(reviews$ReviewID))
length(unique(reviews$ReviewText))

# Frequency of unique reviews
table(reviews$ReviewText)


# 2. Text preprocessing
negation_words <- c("not", "no", "never", "nor")
stop_words <- setdiff(stopwords("en"), negation_words)

corpus <- VCorpus(VectorSource(reviews$ReviewText))

corpus <- tm_map(corpus, content_transformer(tolower))
corpus <- tm_map(corpus, removePunctuation)
corpus <- tm_map(corpus, removeNumbers)
corpus <- tm_map(corpus, removeWords, stop_words)
corpus <- tm_map(corpus, stripWhitespace)

# Compare original and cleaned reviews
cleaned <- sapply(corpus, as.character)

data.frame(
  Original = reviews$ReviewText,
  Cleaned = cleaned
) |> unique() |> print()


# 3. Term-Document Matrix and Word Cloud
tdm <- TermDocumentMatrix(
  corpus,
  control = list(wordLengths = c(2, Inf))
)

tdm_matrix <- as.matrix(tdm)

# Word frequencies
word_freq <- sort(rowSums(tdm_matrix), decreasing = TRUE)

head(word_freq, 10)

# Word cloud
wordcloud(
  words = names(word_freq),
  freq = word_freq,
  max.words = 50,
  colors = brewer.pal(8, "Dark2")
)


# 4. Term Associations
# Correlation between terms across documents
dtm_matrix <- t(tdm_matrix)
corr_matrix <- cor(dtm_matrix)

target_terms <- c(
  "product", "delivery", "quality", "packaging", "damaged"
)

threshold <- 0.20

for (term in target_terms) {
  if (term %in% colnames(corr_matrix)) {
    associations <- corr_matrix[, term]
    associations <- associations[names(associations) != term]
    associations <- sort(associations[associations >= threshold],
                         decreasing = TRUE)
    
    cat("\nAssociations with:", term, "\n")
    print(round(associations, 3))
  }
}

# Top 12 most frequent terms
barplot(
  head(word_freq, 12),
  las = 2,
  col = "steelblue",
  main = "Top 12 Words in Customer Reviews",
  ylab = "Frequency"
)


# ============================================================
# PART 2: SOCIAL NETWORK ANALYSIS
# ============================================================

# 1. Load connections dataset
connections <- read.csv("../datasets/customer_connections.csv")

head(connections)

# Build undirected graph
g <- graph_from_data_frame(
  connections[, 1:2],
  directed = FALSE
)

# Remove duplicate edges
g <- simplify(g)

# Network overview
cat("\nNetwork Overview\n")
cat("Nodes:", vcount(g), "\n")
cat("Edges:", ecount(g), "\n")
cat("Density:", edge_density(g), "\n")
cat("Connected Components:", components(g)$no, "\n")
cat("Global Transitivity:", transitivity(g, type = "global"), "\n")
cat("Average Clustering:", transitivity(g, type = "average"), "\n")


# 2. Degree Centrality and Clustering Coefficient
network_results <- data.frame(
  CustomerID = V(g)$name,
  Degree = degree(g),
  Degree_Centrality = degree(g) / (vcount(g) - 1),
  Clustering_Coefficient = transitivity(
    g,
    type = "local",
    isolates = "zero"
  )
)

# Top 10 most connected customers
network_results <- network_results[
  order(-network_results$Degree, -network_results$Clustering_Coefficient),
]

head(network_results, 10)


# 3. Visualize Customer Network
plot(
  g,
  layout = layout_with_fr(g),
  vertex.size = 8,
  vertex.label.cex = 0.7,
  vertex.color = "skyblue",
  edge.color = "gray",
  main = "Customer Connections Network"
)

# ============================================================
# END OF WEEK 8 ACTIVITY
# ============================================================
