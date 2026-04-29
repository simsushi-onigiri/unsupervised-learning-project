# =========================
# 0) Setup
# =========================
packages <- c(
  "tidyverse","textclean","cld3","tidytext","textstem","tm","SnowballC",
  "Matrix","irlba","uwot","dbscan","cluster","factoextra",
  "syuzhet","FSA","rstatix","effectsize","ldatuning","topicmodels","ggplot2","wordcloud"
)
installed <- rownames(installed.packages())
to_install <- setdiff(packages, installed)
if(length(to_install)) install.packages(to_install)

library(tidyverse); library(textclean); library(cld3); library(tidytext); library(textstem)
library(tm); library(SnowballC); library(Matrix); library(irlba); library(uwot)
library(dbscan); library(cluster); library(factoextra); library(syuzhet)
library(FSA); library(rstatix); library(effectsize); library(topicmodels)
library(textmineR); library(ggplot2); library(wordcloud); library(slam)

set.seed(1803)

# =========================
# 1) Load & minimal EDA
# =========================
brd_data <- read.csv("BRDFinal.csv")   # uncomment and set your path
stopifnot(all(c("review.description","reviewer.rating") %in% names(brd_data)))

df0 <- brd_data %>%
  transmute(
    id = row_number(),
    book = coalesce(as.character(book.title), ""),
    rating = suppressWarnings(as.integer(reviewer.rating)),
    price = suppressWarnings(as.numeric(book.price)),
    #genre = coalesce(as.character(genre), ""),
    #year = suppressWarnings(as.integer(`year.of.publication`)),
    text = as.character(review.description)
  ) %>%
  filter(!is.na(text), nzchar(text), !is.na(rating), rating>=1, rating<=5)

# language filter (fixes the non-English singleton your clustering created)
df0$lang <- cld3::detect_language(df0$text)
df <- df0 %>% filter(lang == "en")

# Quick plots for EDA (histogram of ratings; optional price boxplot)
ggplot(df, aes(rating)) + geom_histogram(binwidth = 1, 
                      fill = "skyblue", color = "black") +
  labs(title="Distribution of Ratings", x="Stars", y="Count")

#even capitalisation of genre
#df0 <- df0 %>%
 # mutate(genre = str_replace_all(genre, 
  #                               regex("\\bscience fiction\\b", ignore_case = TRUE), 
  #                               "Science Fiction"),
   #      genre = str_replace_all(genre,
   #        regex("\\bchildrens[, ]*literature\\b", ignore_case = TRUE),
    #       "Childrens Literature"),
     #    genre = str_replace_all(genre,
     #                            regex("Science Fiction &amp", ignore_case = TRUE),
                                 "Science Fiction"))

# Barplot of genres
df0 %>%
  count(genre, sort = TRUE) %>%
  slice_head(n = 20) %>%
  ggplot(aes(x = reorder(genre, n), y = n)) +
  geom_col(fill = "purple") +
  coord_flip() +
  labs(title = "Genre Distribution", x = "Genre", y = "Count")


# Heatmap: genre x rating
top_genres <- df0 %>%
  count(genre, sort = TRUE) %>%
  slice_head(n = 10) %>%
  pull(genre)

df0 %>%
  filter(genre %in% top_genres) %>%
  count(genre, rating) %>%
  ggplot(aes(x = factor(rating), y = genre, fill = n)) +
  geom_tile(color = "lightcyan") +
  scale_fill_gradient(low = "lightcyan", high = "darkcyan") +
  labs(title = "Heatmap of Ratings (Top 10 Genres)",
       x = "Rating", y = "Genre", fill = "Count")


# boxplot rating by price
ifgeom_bar()if(!all(is.na(df$price))){
  ggplot(df, aes(as.factor(rating), price)) + 
    geom_boxplot(fill = "pink", color = "black") +
    labs(title="Price by Rating (exploratory only)", x="Stars", y="Price")
}
# Ensure text is proper UTF-8
df$text <- iconv(df$text, from = "latin1", to = "UTF-8", sub = "")

# Make a corpus
library(tm)
corp_wc <- Corpus(VectorSource(df$text))

# Clean transformations
corp_wc <- tm_map(corp_wc, content_transformer(tolower))
corp_wc <- tm_map(corp_wc, removePunctuation)
corp_wc <- tm_map(corp_wc, removeNumbers)
corp_wc <- tm_map(corp_wc, stripWhitespace)
corp_wc <- tm_map(corp_wc, removeWords, stopwords("english"))

# Word cloud (before domain stopwords; just for visual context)
corp_wc <- Corpus(VectorSource(df$text))
corp_wc <- tm_map(corp_wc, content_transformer(tolower))
corp_wc <- tm_map(corp_wc, removePunctuation); corp_wc <- tm_map(corp_wc, removeNumbers)
corp_wc <- tm_map(corp_wc, stripWhitespace)
suppressWarnings(wordcloud(corp_wc, max.words = 120,
                           random.order = FALSE,
                           colors = brewer.pal(8, "Dark2")))

# =========================
# 2) Text cleaning for modelling
# =========================
domain_sw <- c("book","books","read","reads","reading","author","authors",
               "chapter","chapters","novel","novels","story","stories",
               "character","characters")
stop_all <- unique(c(stop_words$word, domain_sw))

clean_text <- function(x){
  x %>%
    replace_html() %>% replace_url() %>% replace_emoji() %>% replace_emoticon() %>%
    tolower() %>% str_replace_all("[^a-z\\s]", " ") %>% str_squish()
}

df$text_clean <- clean_text(df$text)

# =========================
# 3) Sentiment (Syuzhet/NRC) + stats (RQ1)
# =========================
syu <- syuzhet::get_sentiment(df$text_clean, method = "syuzhet")
len <- stringr::str_count(df$text_clean, "\\S+")
df$syu <- syu
df$syu_norm <- 100 * df$syu / pmax(len, 1)   # length-normalised per 100 words

# raw sentiment
df$syu <- syuzhet::get_sentiment(df$text_clean, method = "syuzhet")

# word counts
len <- stringr::str_count(df$text_clean, "\\S+")

# length-normalised sentiment per 100 words
df$syu_norm <- 100 * df$syu / pmax(len, 1)

# Plots
ggplot(df, aes(syu)) + geom_histogram(bins = 40,
                                      fill = "lightgreen", color = "black") +
  labs(title="Syuzhet Sentiment (raw)")

ggplot(df, aes(as.factor(rating), syu_norm)) + 
  geom_boxplot(fill = "yellow", color = "black") +
  labs(title="Length-normalised sentiment by rating", x="Stars", y="Sentiment per 100 words")

# KW test + effect size (state H0 in text: distributions equal across stars)
kw <- kruskal.test(syu_norm ~ as.factor(rating), data = df)
kw_p <- kw$p.value
kw_eff <- rstatix::kruskal_effsize(df, syu_norm ~ as.factor(rating)) # eta^2-like
kw_p; kw_eff

# Post-hoc only if KW significant
if(kw_p < 0.05){
  dunn <- FSA::dunnTest( syu_norm ~ as.factor(rating), data = df,
                         method = "holm"); 
  print(dunn)
}
#names(brd_data)

# Ordinal correlation (report exactly; if near zero, say so plainly)
cor_spear <- suppressWarnings(cor(df$rating, df$syu_norm, method = "spearman", use="pairwise"))
cor_spear

# =========================
# 4) Build TF-IDF for clustering (not for LDA)
# =========================
# tokenize → remove stopwords → lemmatise → TF-IDF
tokens <- df %>%
  select(id, text_clean) %>%
  unnest_tokens(word, text_clean) %>%
  filter(!word %in% stop_all, str_detect(word, "^[a-z]+$")) %>%
  mutate(word = textstem::lemmatize_words(word))

tf <- tokens %>% count(id, word, sort = FALSE, name = "n")
idf <- tf %>% distinct(word) %>% mutate(idf = log(n_distinct(df$id)/n()))
tfidf <- tf %>%
  inner_join(idf, by = "word") %>%
  mutate(value = n * idf) %>%
  select(id, word, value)

# Sparse matrix (rows=docs, cols=terms)
terms <- sort(unique(tfidf$word))
ids   <- sort(unique(tfidf$id))
term_index <- setNames(seq_along(terms), terms)
id_index   <- setNames(seq_along(ids), ids)
X <- Matrix::sparseMatrix(
  i = id_index[as.character(tfidf$id)],
  j = term_index[tfidf$word],
  x = tfidf$value,
  dims = c(length(ids), length(terms))
)
rownames(X) <- as.character(ids); colnames(X) <- terms

# Dimensionality reduction: truncated SVD to 100 dims (LSA-style)
k_dim <- min(100, ncol(X) - 1, nrow(X) - 1)
svd_fit <- irlba::irlba(X, nv = k_dim)
Z <- svd_fit$u %*% diag(svd_fit$d)  # document coordinates (n x k_dim)

# =========================
# 5) Clustering on Z (RQ2)
# =========================
if (!exists("dtm")) {
  stopifnot(exists("dtm_tf"))
  dtm <- dtm_tf
}
#Keep only rows with at least one term
rows_used <- row_sums(dtm) > 0

# Build Z from the used rows (e.g., tf-idf + scaling, PCA, etc.)
# Here’s a minimal example with raw term space → scale (replace with your actual pipeline)
Z <- as.matrix(dtm[rows_used, ])
Z <- scale(Z)
# Preserve mapping back to df
rownames(Z) <- as.character(which(rows_used))

# K selection via silhouette
candK <- 2:8
silv  <- numeric(length(candK))
km_models <- vector("list", length(candK))

D <- dist(Z)
set.seed(1803)
for(i in seq_along(candK)){
  km <- kmeans(Z, centers = candK[i], nstart = 20, iter.max = 50)
  km_models[[i]] <- km
  s <- silhouette(km$cluster, D)
  silv[i] <- mean(s[,3])
}

data.frame(K=candK, Silhouette=silv) %>%
  ggplot(aes(K, Silhouette)) + geom_line() + geom_point() +
  labs(title="K-means K selection (silhouette)", x="K", y="Mean silhouette")

best_idx <- which.max(silv)
bestK    <- candK[best_idx]
km       <- km_models[[best_idx]]

#Safe assignment back to df (NA for rows not used)
km_full <- rep(NA_integer_, nrow(df))
idx <- as.integer(rownames(Z))
km_full[idx] <- km$cluster
df$km_cluster <- factor(km_full, levels = sort(unique(km$cluster)))


## 5b) HDBSCAN (no K) on Z
#Stable row id
df <- df %>% mutate(.id = row_number())

#Auto-pick numeric feature columns (exclude obvious non-features if present)
non_feature_patterns <- c("title","description","review","text","genre","author","isbn")
num_cols <- names(df)[sapply(df, is.numeric)]

# Optionally drop numeric columns that are clearly IDs or counts you don't want:
drop_exact <- c(".id")  # keep .id only for mapping, not as a feature
num_cols <- setdiff(num_cols, drop_exact)

# If you want to drop by name pattern:
keep_cols <- num_cols[!grepl(paste(non_feature_patterns, collapse="|"), num_cols, ignore.case = TRUE)]

features <- keep_cols
if (length(features) < 2) {
  stop(
    sprintf("Feature auto-detect found %d usable numeric columns.\nNumeric cols: %s",
            length(features), paste(num_cols, collapse=", "))
  )
}

#Rebuild Z with mapping to original rows
rows_used <- complete.cases(df[, features, drop = FALSE])
Z <- scale(as.matrix(df[rows_used, features]))
rownames(Z) <- as.character(df$.id[rows_used])   # <-- critical mapping

# K-means with silhouette to choose K
candK <- 2:8
silv  <- numeric(length(candK))
km_models <- vector("list", length(candK))
D <- dist(Z)

set.seed(1803)
for(i in seq_along(candK)){
  km <- kmeans(Z, centers = candK[i], nstart = 20, iter.max = 50)
  km_models[[i]] <- km
  s <- silhouette(km$cluster, D)
  silv[i] <- mean(s[,3])
}

# Plot K vs silhouette (optional)
data.frame(K = candK, Silhouette = silv) %>%
  ggplot(aes(K, Silhouette)) + geom_line() + geom_point() +
  labs(title="K-means K selection (silhouette)", x="K", y="Mean silhouette")

best_idx <- which.max(silv)
km <- km_models[[best_idx]]

#Safe write-back of K-means clusters
km_full <- rep(NA_integer_, nrow(df))
idx <- as.integer(rownames(Z))
km_full[idx] <- km$cluster
df$km_cluster <- factor(km_full, levels = sort(unique(km$cluster)))

#HDBSCAN (no K) and safe write-back
hdb <- dbscan::hdbscan(Z, minPts = 15)
hdb_full <- rep(NA_integer_, nrow(df))
labs <- hdb$cluster; labs[labs == 0] <- NA_integer_  # noise -> NA
hdb_full[idx] <- labs
df$hdb_cluster <- factor(hdb_full, levels = sort(unique(na.omit(labs))))


## 5c) DBSCAN with eps from kNN distance plot
dbscan::kNNdistplot(Z, k = 15); abline(h =  quantile(dbscan::kNNdist(Z, k=15), 0.95), col="red")
eps_guess <- 1.0
db <- dbscan::dbscan(Z, eps = eps_guess, minPts = 15)
df$db_cluster <- factor(ifelse(db$cluster==0, NA_integer_, db$cluster))

# 2-D UMAP for visualising clusters (interpret visually; evidence still comes from top-terms/exemplars)
Z2 <- uwot::umap(Z, n_neighbors = 15, min_dist = 0.1)
plot_cluster_2d <- function(labels, title){
  d <- as_tibble(Z2) %>% setNames(c("x","y")) %>% mutate(cluster=labels)
  ggplot(d, aes(x,y,color=cluster)) + geom_point(alpha=.8, size=1.5) +
    labs(title=title) + theme_minimal()
}
plot_cluster_2d(df$km_cluster,  sprintf("UMAP of Z — K-means (K=%d)", bestK))
plot_cluster_2d(df$hdb_cluster, "UMAP of Z — HDBSCAN")
plot_cluster_2d(df$db_cluster,  sprintf("UMAP of Z — DBSCAN (eps=%.2f)", eps_guess))

# =========================
# 6) Cluster interpretability: top terms & exemplar review
# =========================
# Ensure a stable id
if (!"id" %in% names(df)) df$id <- seq_len(nrow(df))

# Make X rownames = df$id (works if X was built from df in order)
if (is.null(rownames(X)) && nrow(X) == nrow(df)) {
  rownames(X) <- as.character(df$id)
}

# Make Z rownames = ids that actually got clustered
used_idx <- which(!is.na(df$km_cluster) | !is.na(df$hdb_cluster) | !is.na(df$db_cluster))
stopifnot(length(used_idx) == nrow(Z))  # if this fails, use the exact rows you used for Z
rownames(Z) <- as.character(df$id[used_idx])

rows_in <- function(ids, rn) as.integer(na.omit(match(as.character(ids), rn)))

top_terms_for <- function(doc_ids, top_n = 12){
  r <- rows_in(doc_ids, rownames(X))
  if (!length(r)) return(tibble(term=character(), score=numeric()))
  v <- Matrix::colSums(X[r, , drop=FALSE])
  nz <- which(v > 0); if (!length(nz)) return(tibble(term=character(), score=numeric()))
  o <- order(v[nz], decreasing=TRUE)[seq_len(min(top_n, length(nz)))]
  tibble(term = names(v)[nz][o], score = as.numeric(v[nz][o]))
}

exemplar_for <- function(doc_ids, coords){
  r <- rows_in(doc_ids, rownames(coords))
  if (!length(r)) return(NA_character_)
  c0 <- colMeans(coords[r, , drop=FALSE])
  d  <- rowSums((coords[r,,drop=FALSE] - matrix(c0, nrow=length(r), ncol=ncol(coords), byrow=TRUE))^2)
  best_id <- rownames(coords)[r[which.min(d)]]
  i <- match(suppressWarnings(as.integer(best_id)), df$id)
  if (is.na(i)) i <- match(best_id, df$id)
  if (is.na(i)) return(NA_character_)
  stringr::str_trunc(df$text[i], 280)
}

summarise_clusters <- function(labels, title){
  message("--- ", title, " ---")
  ok <- !is.na(labels)
  cls <- sort(unique(labels[ok]))
  if (!length(cls)) return(tibble(cluster=character(), n=integer(), top_terms=character(), exemplar=character()))
  purrr::map_dfr(cls, function(cl){
    docs <- df$id[ok & labels == cl]
    tt   <- top_terms_for(docs, 12)
    tibble(
      cluster   = as.character(cl),
      n         = length(docs),
      top_terms = if (nrow(tt)) paste(tt$term, collapse=", ") else "(no salient terms)",
      exemplar  = exemplar_for(docs, Z)
    )
  })
}

km_summary  <- summarise_clusters(df$km_cluster,  "K-means")
hdb_summary <- summarise_clusters(df$hdb_cluster, "HDBSCAN")
db_summary  <- summarise_clusters(df$db_cluster,  "DBSCAN")

km_summary; hdb_summary; db_summary
# Reporting rule: if clusters have no coherent top-terms or are single huge blobs → say “no meaningful clusters”.

print(km_summary)
print(hdb_summary)
print(db_summary)

# =========================
# 7) LDA topics with K-selection (RQ3)
# =========================
# Build TF (not TF-IDF) corpus
corp <- Corpus(VectorSource(df$text_clean))
corp <- tm_map(corp, removePunctuation)
corp <- tm_map(corp, removeNumbers)
corp <- tm_map(corp, stripWhitespace)
corp <- tm_map(corp, removeWords, stop_all)

dtm_tf <- DocumentTermMatrix(corp, control = list(weighting = weightTf))
dtm_tf <- removeSparseTerms(dtm_tf, 0.995)
dtm_tf <- dtm_tf[rowSums(as.matrix(dtm_tf))>0, ]

# Safety (you already did this, but harmless if repeated)
dtm_tf <- dtm_tf[rowSums(as.matrix(dtm_tf)) > 0, ]

# --- Train / Test split for held-out perplexity
set.seed(1803)
n <- nrow(dtm_tf)
idx_train <- sample(seq_len(n), floor(0.8*n))
dtm_train <- dtm_tf[idx_train, ]
dtm_test  <- dtm_tf[-idx_train, ]
dtm_test  <- dtm_test[rowSums(as.matrix(dtm_test)) > 0, ]

# --- Grid of K values
K_grid <- c(6, 8, 10, 12)

results <- tibble(K = integer(),
                  perplexity = numeric(),
                  logLik = numeric(),
                  AIC = numeric(),
                  BIC = numeric())

models <- vector("list", length(K_grid))

for (i in seq_along(K_grid)) {
  K <- K_grid[i]
  fit <- LDA(dtm_train, k = K, method = "Gibbs",
             control = list(seed = 1803, burnin = 1000, iter = 2000, thin = 100))
  models[[i]] <- fit
  
  perp <- tryCatch(perplexity(fit, newdata = dtm_test),
                   error = function(e) NA_real_)
  ll   <- as.numeric(logLik(fit))
  results <- add_row(results,
                     K = K,
                     perplexity = perp,
                     logLik = ll,
                     AIC = AIC(fit),
                     BIC = BIC(fit))
}

print(results)

# --- Visualise selection metrics
ggplot(results, aes(K, perplexity)) +
  geom_line() + geom_point() +
  labs(title = "Held-out Perplexity vs K", y = "Perplexity (lower is better)", x = "K")

ggplot(results, aes(K, BIC)) +
  geom_line() + geom_point() +
  labs(title = "BIC vs K", y = "BIC (lower is better)", x = "K")

# --- Choose K (primary: lowest BIC; ties broken by lowest perplexity)
min_bic <- min(results$BIC, na.rm = TRUE)
cands   <- results %>% filter(BIC == min_bic)
if (nrow(cands) > 1 && any(!is.na(cands$perplexity))) {
  K <- cands$K[which.min(cands$perplexity)]
} else {
  K <- cands$K[1]
}
message(sprintf("Chosen K = %d", K))

# --- Refit LDA on ALL docs with chosen K
lda_fit <- LDA(dtm_tf, k = K, method = "Gibbs",
               control = list(seed = 1803, burnin = 1000, thin = 100, iter = 2000))

# --- Tidy outputs
beta  <- tidytext::tidy(lda_fit, matrix = "beta")    # term-topic probs
gamma <- tidytext::tidy(lda_fit, matrix = "gamma")   # doc-topic mixture

# --- Top terms per topic (β)
top_terms <- beta %>%
  group_by(topic) %>%
  slice_max(beta, n = 15, with_ties = FALSE) %>%
  arrange(topic, desc(beta))

# --- Plot: top terms per topic
top_terms %>%
  group_by(topic) %>% mutate(rank = row_number()) %>%
  ggplot(aes(x = tidytext::reorder_within(term, beta, topic), y = beta)) +
  geom_col() + coord_flip() + facet_wrap(~ topic, scales = "free") +
  tidytext::scale_x_reordered() +
  labs(title = sprintf("LDA top terms (K = %d)", K), 
       x = "Exemplar reviews (γ-distribution)", y = "Top words (β)")

# Exemplar review per topic (highest γ)
# Map tidy()'s document index back to your df rows
dtm_docs <- rownames(dtm_tf)

# Try numeric ids first
doc_index <- suppressWarnings(as.integer(dtm_docs))

# If not numeric, fall back to matching against df$id (character)
if (any(is.na(doc_index))) {
  # Ensure df$id exists
  if (!"id" %in% names(df)) df$id <- seq_len(nrow(df))
  m <- match(dtm_docs, as.character(df$id))
  doc_index <- df$id[m]
}

exemplars <- gamma %>%
  mutate(document = as.integer(document)) %>%   # tidytext returns character; coerce
  group_by(topic) %>%
  slice_max(gamma, n = 10, with_ties = FALSE) %>%
  mutate(id = doc_index[document]) %>%
  left_join(df %>% select(id, text), by = "id") %>%
  transmute(topic, exemplar = stringr::str_trunc(text, 200))

# Final objects
top_terms
exemplars

# =========================
# 8) (Optional) one-line check of price if you keep it at all
# =========================
#if(!all(is.na(df$price))){
 # cor_price <- suppressWarnings(cor(df$price, df$syu_norm, method="spearman", use="pairwise"))
  #cor_price  # If ~0, write exactly that and move on.
#}

