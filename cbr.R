# Load dependencies
if (!require(text2vec)) install.packages("text2vec", repos = "https://cloud.r-project.org")
if (!require(Matrix)) install.packages("Matrix", repos = "https://cloud.r-project.org")
library(text2vec)
library(Matrix)

# -------------------------------
# Content-Based Filtering Structure
# -------------------------------

# Create content-based recommender system
create_cbf <- function() {
  list(
    items = data.frame(
      id = integer(),
      title = character(),
      description = character(),
      stringsAsFactors = FALSE
    ),
    user_ratings = list(),        # List of rated items with scores
    item_matrix = NULL,           # TF-IDF matrix of items
    user_profile = NULL,          # User profile vector
    tfidf_model = NULL,           # TF-IDF model
    vocab = NULL                  # Vocabulary
  )
}

# Calculate cosine similarity between two vectors
cosine_similarity <- function(vec1, vec2) {
  # Handle sparse matrices
  if (is(vec1, "sparseMatrix")) vec1 <- as.vector(vec1)
  if (is(vec2, "sparseMatrix")) vec2 <- as.vector(vec2)
  
  # Calculate dot product and magnitudes
  dot_prod <- sum(vec1 * vec2)
  mag1 <- sqrt(sum(vec1^2))
  mag2 <- sqrt(sum(vec2^2))
  
  # Avoid division by zero
  if (mag1 == 0 || mag2 == 0) return(0)
  
  return(dot_prod / (mag1 * mag2))
}

# Add item to catalog
cbf_add_item <- function(cbf, id, title, description) {
  # Check if item already exists
  if (id %in% cbf$items$id) {
    cat("\033[1;31mError: Item ID", id, "already exists\033[0m\n")
    return(cbf)
  }
  
  # Add item to catalog
  new_item <- data.frame(
    id = id,
    title = title,
    description = description,
    stringsAsFactors = FALSE
  )
  
  cbf$items <- rbind(cbf$items, new_item)
  
  # Rebuild TF-IDF matrix
  cbf <- rebuild_tfidf(cbf)
  
  return(cbf)
}

# Build TF-IDF matrix from item descriptions
rebuild_tfidf <- function(cbf) {
  if (nrow(cbf$items) == 0) {
    return(cbf)
  }
  
  # Preprocess text: lowercase and tokenize
  prep_fun <- tolower
  tok_fun <- word_tokenizer
  
  # Create iterator
  it_train <- itoken(cbf$items$description, 
                     preprocessor = prep_fun, 
                     tokenizer = tok_fun,
                     ids = cbf$items$id,
                     progressbar = FALSE)
  
  # Create vocabulary
  cbf$vocab <- create_vocabulary(it_train, stopwords = c("the", "a", "an", "and", 
                                                          "or", "but", "in", "on", 
                                                          "at", "to", "for", "of", 
                                                          "with", "is", "are", "was", 
                                                          "were", "be", "been", "being"))
  
  # Prune vocabulary (remove very rare terms)
  cbf$vocab <- prune_vocabulary(cbf$vocab, term_count_min = 1)
  
  # Create vectorizer
  vectorizer <- vocab_vectorizer(cbf$vocab)
  
  # Create TF-IDF model
  it_train <- itoken(cbf$items$description, 
                     preprocessor = prep_fun, 
                     tokenizer = tok_fun,
                     ids = cbf$items$id,
                     progressbar = FALSE)
  
  # Create document-term matrix
  dtm <- create_dtm(it_train, vectorizer)
  
  # Create TF-IDF model
  tfidf <- TfIdf$new()
  cbf$item_matrix <- fit_transform(dtm, tfidf)
  cbf$tfidf_model <- tfidf
  
  return(cbf)
}

# User rates an item
cbf_rate_item <- function(cbf, item_id, rating) {
  # Check if item exists
  if (!item_id %in% cbf$items$id) {
    cat("\033[1;31mError: Item ID", item_id, "not found\033[0m\n")
    return(cbf)
  }
  
  if (rating < 0 || rating > 10) {
    cat("\033[1;31mError: Rating must be between 0 and 10\033[0m\n")
    return(cbf)
  }
  
  # Add or update rating
  cbf$user_ratings[[as.character(item_id)]] <- rating
  
  # Rebuild user profile
  cbf <- build_user_profile(cbf)
  
  return(cbf)
}

# Build user profile as weighted average of rated items
build_user_profile <- function(cbf) {
  if (length(cbf$user_ratings) == 0 || is.null(cbf$item_matrix)) {
    cbf$user_profile <- NULL
    return(cbf)
  }
  
  # Get rated item IDs
  rated_ids <- as.integer(names(cbf$user_ratings))
  ratings <- unlist(cbf$user_ratings)
  
  # Find indices in item matrix
  indices <- match(rated_ids, cbf$items$id)
  
  # Initialize user profile
  user_profile <- rep(0, ncol(cbf$item_matrix))
  total_weight <- 0
  
  # Weighted sum of item vectors
  for (i in seq_along(indices)) {
    if (!is.na(indices[i])) {
      item_vector <- cbf$item_matrix[indices[i], ]
      weight <- ratings[i]
      user_profile <- user_profile + (as.vector(item_vector) * weight)
      total_weight <- total_weight + weight
    }
  }
  
  # Normalize by total weight
  if (total_weight > 0) {
    cbf$user_profile <- user_profile / total_weight
  } else {
    cbf$user_profile <- user_profile
  }
  
  return(cbf)
}

# Get recommendations for user
cbf_recommend <- function(cbf, n = 5, exclude_rated = TRUE) {
  if (is.null(cbf$user_profile)) {
    cat("\033[1;33mNo user profile yet. Rate some items first!\033[0m\n")
    return(NULL)
  }
  
  if (is.null(cbf$item_matrix)) {
    cat("\033[1;33mNo items in catalog\033[0m\n")
    return(NULL)
  }
  
  # Calculate similarity scores
  similarities <- numeric(nrow(cbf$items))
  
  for (i in seq_len(nrow(cbf$items))) {
    item_vector <- cbf$item_matrix[i, ]
    similarities[i] <- cosine_similarity(cbf$user_profile, item_vector)
  }
  
  # Create recommendation dataframe
  recommendations <- data.frame(
    id = cbf$items$id,
    title = cbf$items$title,
    similarity = similarities,
    stringsAsFactors = FALSE
  )
  
  # Exclude rated items if requested
  if (exclude_rated) {
    rated_ids <- as.integer(names(cbf$user_ratings))
    recommendations <- recommendations[!recommendations$id %in% rated_ids, ]
  }
  
  # Sort by similarity
  recommendations <- recommendations[order(recommendations$similarity, decreasing = TRUE), ]
  
  # Return top N
  return(head(recommendations, n))
}

# -------------------------------
# Global CBF instance
# -------------------------------
cbf <- create_cbf()

# Add sample movie catalog
initialize_movie_catalog <- function() {
  movies <- list(
    list(1, "The Dark Knight", "Batman fights crime and chaos in Gotham City against the Joker, a criminal mastermind who wants to create anarchy and destruction"),
    list(2, "Inception", "A thief who steals corporate secrets through dream-sharing technology must plant an idea into someone's mind"),
    list(3, "Toy Story", "Animated adventure about toys that come to life when humans aren't around, featuring Woody and Buzz Lightyear"),
    list(4, "The Notebook", "A romantic drama about a young couple who fall in love in the 1940s, their relationship tested by social differences and war"),
    list(5, "The Matrix", "A computer hacker learns about the true nature of reality and his role in the war against machines controlling humanity"),
    list(6, "Finding Nemo", "Animated underwater adventure where a clownfish searches for his captured son across the ocean"),
    list(7, "The Avengers", "Superhero team including Iron Man, Captain America, Thor, and Hulk unite to save Earth from alien invasion"),
    list(8, "Interstellar", "Astronauts travel through a wormhole near Saturn to find a new home for humanity as Earth becomes uninhabitable"),
    list(9, "Love Actually", "Romantic comedy following multiple interconnected love stories in London during the weeks leading up to Christmas"),
    list(10, "The Hunger Games", "In a dystopian future, teens fight to the death in a televised competition while sparking a revolution")
  )
  
  for (movie in movies) {
    assign("cbf", cbf_add_item(cbf, movie[[1]], movie[[2]], movie[[3]]), envir = .GlobalEnv)
  }
  
  cat("\033[1;32m✓ Initialized catalog with", length(movies), "movies\033[0m\n\n")
}

# -------------------------------
# Interactive API
# -------------------------------
add_item <- function(id, title, description) {
  cat("\033[1;34m━━━ Adding Item ━━━\033[0m\n")
  cat("ID:", id, "\n")
  cat("Title:", title, "\n")
  cat("Description:", substr(description, 1, 60), "...\n\n")
  
  assign("cbf", cbf_add_item(cbf, id, title, description), envir = .GlobalEnv)
  
  cat("\033[1;32m✓ Item added to catalog\033[0m\n")
  cat("Total items:", nrow(cbf$items), "\n")
  cat("Vocabulary size:", nrow(cbf$vocab), "terms\n\n")
}

rate_item <- function(item_id, rating) {
  # Find item title
  item_idx <- which(cbf$items$id == item_id)
  
  if (length(item_idx) == 0) {
    cat("\033[1;31mError: Item not found\033[0m\n")
    return(invisible(NULL))
  }
  
  item_title <- cbf$items$title[item_idx]
  
  cat("\033[1;34m━━━ Rating Item ━━━\033[0m\n")
  cat("Item:", item_title, "\n")
  cat("Rating:", rating, "/ 10\n\n")
  
  assign("cbf", cbf_rate_item(cbf, item_id, rating), envir = .GlobalEnv)
  
  cat("\033[1;32m✓ Rating recorded\033[0m\n")
  cat("Total ratings:", length(cbf$user_ratings), "\n\n")
}

get_recommendations <- function(n = 5, exclude_rated = TRUE) {
  cat("\033[1;35m━━━━━━━━━━━━━━━━━━━━━━━━━━━━\033[0m\n")
  cat("\033[1;35m  RECOMMENDATIONS FOR YOU\033[0m\n")
  cat("\033[1;35m━━━━━━━━━━━━━━━━━━━━━━━━━━━━\033[0m\n\n")
  
  recs <- cbf_recommend(cbf, n, exclude_rated)
  
  if (is.null(recs) || nrow(recs) == 0) {
    cat("\033[1;33mNo recommendations available\033[0m\n\n")
    return(invisible(NULL))
  }
  
  cat("Based on your ratings:\n\n")
  
  for (i in seq_len(nrow(recs))) {
    cat(sprintf("\033[1;32m%d.\033[0m %s\n", i, recs$title[i]))
    cat(sprintf("   Similarity Score: \033[1;36m%.3f\033[0m\n", recs$similarity[i]))
    
    # Show description
    desc_idx <- which(cbf$items$id == recs$id[i])
    desc <- cbf$items$description[desc_idx]
    cat(sprintf("   %s\n\n", substr(desc, 1, 80)))
  }
}

show_catalog <- function() {
  if (nrow(cbf$items) == 0) {
    cat("\033[1;33mCatalog is empty\033[0m\n\n")
    return()
  }
  
  cat("\033[1;33m━━━ Item Catalog ━━━\033[0m\n\n")
  
  for (i in seq_len(nrow(cbf$items))) {
    cat(sprintf("\033[1;36mID %d:\033[0m %s\n", cbf$items$id[i], cbf$items$title[i]))
    
    # Show rating if exists
    if (as.character(cbf$items$id[i]) %in% names(cbf$user_ratings)) {
      rating <- cbf$user_ratings[[as.character(cbf$items$id[i])]]
      cat(sprintf("   Your Rating: \033[1;32m%d/10\033[0m ★\n", rating))
    }
  }
  
  cat("\nTotal items:", nrow(cbf$items), "\n\n")
}

show_user_profile <- function() {
  cat("\033[1;32m━━━ Your Profile ━━━\033[0m\n\n")
  
  if (length(cbf$user_ratings) == 0) {
    cat("\033[1;33mNo ratings yet\033[0m\n\n")
    return()
  }
  
  cat("Rated Items:\n")
  
  rated_ids <- as.integer(names(cbf$user_ratings))
  ratings <- unlist(cbf$user_ratings)
  
  for (i in seq_along(rated_ids)) {
    item_idx <- which(cbf$items$id == rated_ids[i])
    if (length(item_idx) > 0) {
      title <- cbf$items$title[item_idx]
      cat(sprintf("  • %s: \033[1;36m%d/10\033[0m\n", title, ratings[i]))
    }
  }
  
  cat("\nTotal ratings:", length(cbf$user_ratings), "\n")
  
  if (!is.null(cbf$user_profile)) {
    avg_rating <- mean(ratings)
    cat("Average rating:", round(avg_rating, 2), "/10\n")
  }
  
  cat("\n")
}

reset_cbf <- function() {
  assign("cbf", create_cbf(), envir = .GlobalEnv)
  cat("\033[1;36m✓ Content-based filtering system reset\033[0m\n\n")
}

# Simulate rating workflow
simulate_rating_session <- function() {
  cat("\033[1;35m━━━ Simulating Rating Session ━━━\033[0m\n\n")
  
  # Rate some movies
  cat("Rating action/sci-fi movies highly...\n\n")
  rate_item(1, 9)   # The Dark Knight
  Sys.sleep(0.5)
  rate_item(5, 9)   # The Matrix
  Sys.sleep(0.5)
  rate_item(7, 8)   # The Avengers
  Sys.sleep(0.5)
  
  cat("Rating romance movies low...\n\n")
  rate_item(4, 3)   # The Notebook
  Sys.sleep(0.5)
  rate_item(9, 4)   # Love Actually
  Sys.sleep(0.5)
  
  cat("\033[1;32m✓ Rating session complete\033[0m\n\n")
  
  show_user_profile()
  get_recommendations(5)
}

# --------------------------------
# Startup message
# --------------------------------
cat("\033[1;32m━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\033[0m\n")
cat("\033[1;32m  Content-Based Filtering System\033[0m\n")
cat("\033[1;32m━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\033[0m\n\n")
cat("Algorithm: TF-IDF + Cosine Similarity\n")
cat("Purpose: Recommend items based on content similarity\n\n")
cat("\033[1;33mAvailable Commands:\033[0m\n")
cat("  ➤ initialize_movie_catalog()         # Load sample movies\n")
cat("  ➤ show_catalog()                     # View all items\n")
cat("  ➤ rate_item(1, 9)                    # Rate an item (0-10)\n")
cat("  ➤ show_user_profile()                # View your ratings\n")
cat("  ➤ get_recommendations(5)             # Get top N recommendations\n")
cat("  ➤ simulate_rating_session()          # Run demo workflow\n")
cat("  ➤ add_item(11, 'Title', 'Desc...')   # Add new item\n")
cat("  ➤ reset_cbf()                        # Reset system\n\n")
cat("\033[1;36mQuick Start:\033[0m\n")
cat("  1. initialize_movie_catalog()\n")
cat("  2. show_catalog()\n")
cat("  3. rate_item(1, 9)\n")
cat("  4. get_recommendations()\n\n")
