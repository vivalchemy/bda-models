# Load dependencies
if (!require(Matrix)) install.packages("Matrix", repos = "https://cloud.r-project.org")
if (!require(proxy)) install.packages("proxy", repos = "https://cloud.r-project.org")
library(Matrix)
library(proxy)

# -------------------------------
# Collaborative Filtering Structure
# -------------------------------

# Create collaborative filtering system
create_cf <- function() {
  list(
    ratings = data.frame(
      user_id = integer(),
      item_id = integer(),
      rating = numeric(),
      stringsAsFactors = FALSE
    ),
    users = character(),          # List of user names
    items = data.frame(           # Item catalog with metadata
      item_id = integer(),
      title = character(),
      stringsAsFactors = FALSE
    ),
    rating_matrix = NULL,         # User-item rating matrix
    user_similarity = NULL,       # User similarity matrix
    item_similarity = NULL,       # Item similarity matrix
    method = "item-based"         # Default method
  )
}

# Calculate cosine similarity between two vectors
cosine_similarity <- function(vec1, vec2) {
  # Replace NA with 0 for calculation
  vec1[is.na(vec1)] <- 0
  vec2[is.na(vec2)] <- 0
  
  # Calculate dot product and magnitudes
  dot_prod <- sum(vec1 * vec2)
  mag1 <- sqrt(sum(vec1^2))
  mag2 <- sqrt(sum(vec2^2))
  
  # Avoid division by zero
  if (mag1 == 0 || mag2 == 0) return(0)
  
  return(dot_prod / (mag1 * mag2))
}

# Calculate Pearson correlation between two vectors
pearson_correlation <- function(vec1, vec2) {
  # Get common rated items (non-NA values)
  valid_idx <- !is.na(vec1) & !is.na(vec2)
  
  if (sum(valid_idx) < 2) return(0)  # Need at least 2 common ratings
  
  v1 <- vec1[valid_idx]
  v2 <- vec2[valid_idx]
  
  # Calculate Pearson correlation
  if (sd(v1) == 0 || sd(v2) == 0) return(0)
  
  return(cor(v1, v2, method = "pearson"))
}

# Build rating matrix from ratings dataframe
build_rating_matrix <- function(cf) {
  if (nrow(cf$ratings) == 0) {
    return(cf)
  }
  
  # Get unique users and items
  unique_users <- unique(cf$ratings$user_id)
  unique_items <- unique(cf$ratings$item_id)
  
  # Create empty matrix
  rating_matrix <- matrix(NA, 
                          nrow = length(unique_users), 
                          ncol = length(unique_items),
                          dimnames = list(unique_users, unique_items))
  
  # Fill matrix with ratings
  for (i in seq_len(nrow(cf$ratings))) {
    user <- as.character(cf$ratings$user_id[i])
    item <- as.character(cf$ratings$item_id[i])
    rating <- cf$ratings$rating[i]
    rating_matrix[user, item] <- rating
  }
  
  cf$rating_matrix <- rating_matrix
  return(cf)
}

# Calculate user similarity matrix
calculate_user_similarity <- function(cf, method = "cosine") {
  if (is.null(cf$rating_matrix)) {
    return(cf)
  }
  
  n_users <- nrow(cf$rating_matrix)
  sim_matrix <- matrix(0, nrow = n_users, ncol = n_users,
                       dimnames = list(rownames(cf$rating_matrix), 
                                     rownames(cf$rating_matrix)))
  
  # Calculate pairwise similarities
  for (i in 1:n_users) {
    for (j in i:n_users) {
      if (i == j) {
        sim_matrix[i, j] <- 1
      } else {
        if (method == "cosine") {
          sim <- cosine_similarity(cf$rating_matrix[i, ], cf$rating_matrix[j, ])
        } else if (method == "pearson") {
          sim <- pearson_correlation(cf$rating_matrix[i, ], cf$rating_matrix[j, ])
        }
        sim_matrix[i, j] <- sim
        sim_matrix[j, i] <- sim
      }
    }
  }
  
  cf$user_similarity <- sim_matrix
  return(cf)
}

# Calculate item similarity matrix
calculate_item_similarity <- function(cf, method = "cosine") {
  if (is.null(cf$rating_matrix)) {
    return(cf)
  }
  
  n_items <- ncol(cf$rating_matrix)
  sim_matrix <- matrix(0, nrow = n_items, ncol = n_items,
                       dimnames = list(colnames(cf$rating_matrix), 
                                     colnames(cf$rating_matrix)))
  
  # Calculate pairwise similarities
  for (i in 1:n_items) {
    for (j in i:n_items) {
      if (i == j) {
        sim_matrix[i, j] <- 1
      } else {
        if (method == "cosine") {
          sim <- cosine_similarity(cf$rating_matrix[, i], cf$rating_matrix[, j])
        } else if (method == "pearson") {
          sim <- pearson_correlation(cf$rating_matrix[, i], cf$rating_matrix[, j])
        }
        sim_matrix[i, j] <- sim
        sim_matrix[j, i] <- sim
      }
    }
  }
  
  cf$item_similarity <- sim_matrix
  return(cf)
}

# Add item to catalog
cf_add_item <- function(cf, item_id, title) {
  if (item_id %in% cf$items$item_id) {
    cat("\033[1;31mError: Item ID", item_id, "already exists\033[0m\n")
    return(cf)
  }
  
  new_item <- data.frame(
    item_id = item_id,
    title = title,
    stringsAsFactors = FALSE
  )
  
  cf$items <- rbind(cf$items, new_item)
  return(cf)
}

# Add rating
cf_add_rating <- function(cf, user_id, item_id, rating) {
  # Validate rating
  if (rating < 0 || rating > 10) {
    cat("\033[1;31mError: Rating must be between 0 and 10\033[0m\n")
    return(cf)
  }
  
  # Check if item exists
  if (!item_id %in% cf$items$item_id) {
    cat("\033[1;31mError: Item ID", item_id, "not found\033[0m\n")
    return(cf)
  }
  
  # Add or update rating
  existing_idx <- which(cf$ratings$user_id == user_id & 
                       cf$ratings$item_id == item_id)
  
  if (length(existing_idx) > 0) {
    # Update existing rating
    cf$ratings$rating[existing_idx] <- rating
  } else {
    # Add new rating
    new_rating <- data.frame(
      user_id = user_id,
      item_id = item_id,
      rating = rating,
      stringsAsFactors = FALSE
    )
    cf$ratings <- rbind(cf$ratings, new_rating)
  }
  
  # Add user to list if new
  if (!user_id %in% cf$users) {
    cf$users <- c(cf$users, user_id)
  }
  
  # Rebuild matrices
  cf <- build_rating_matrix(cf)
  
  return(cf)
}

# Predict rating using user-based collaborative filtering
predict_user_based <- function(cf, user_id, item_id, k = 5, sim_method = "cosine") {
  if (is.null(cf$user_similarity)) {
    cf <- calculate_user_similarity(cf, method = sim_method)
  }
  
  user_idx <- which(rownames(cf$rating_matrix) == as.character(user_id))
  item_idx <- which(colnames(cf$rating_matrix) == as.character(item_id))
  
  if (length(user_idx) == 0 || length(item_idx) == 0) {
    return(list(cf = cf, prediction = NA))
  }
  
  # Get similarities to other users
  similarities <- cf$user_similarity[user_idx, ]
  
  # Get users who rated this item
  rated_users <- which(!is.na(cf$rating_matrix[, item_idx]))
  rated_users <- rated_users[rated_users != user_idx]
  
  if (length(rated_users) == 0) {
    return(list(cf = cf, prediction = NA))
  }
  
  # Get top-k similar users who rated the item
  sim_scores <- similarities[rated_users]
  ratings <- cf$rating_matrix[rated_users, item_idx]
  
  # Sort by similarity
  order_idx <- order(sim_scores, decreasing = TRUE)
  top_k <- head(order_idx, k)
  
  # Weighted average prediction
  top_sims <- sim_scores[top_k]
  top_ratings <- ratings[top_k]
  
  if (sum(abs(top_sims)) == 0) {
    prediction <- mean(top_ratings)
  } else {
    prediction <- sum(top_sims * top_ratings) / sum(abs(top_sims))
  }
  
  return(list(cf = cf, prediction = prediction))
}

# Predict rating using item-based collaborative filtering
predict_item_based <- function(cf, user_id, item_id, k = 5, sim_method = "cosine") {
  if (is.null(cf$item_similarity)) {
    cf <- calculate_item_similarity(cf, method = sim_method)
  }
  
  user_idx <- which(rownames(cf$rating_matrix) == as.character(user_id))
  item_idx <- which(colnames(cf$rating_matrix) == as.character(item_id))
  
  if (length(user_idx) == 0 || length(item_idx) == 0) {
    return(list(cf = cf, prediction = NA))
  }
  
  # Get similarities to other items
  similarities <- cf$item_similarity[item_idx, ]
  
  # Get items that user rated
  rated_items <- which(!is.na(cf$rating_matrix[user_idx, ]))
  rated_items <- rated_items[rated_items != item_idx]
  
  if (length(rated_items) == 0) {
    return(list(cf = cf, prediction = NA))
  }
  
  # Get top-k similar items
  sim_scores <- similarities[rated_items]
  ratings <- cf$rating_matrix[user_idx, rated_items]
  
  # Sort by similarity
  order_idx <- order(sim_scores, decreasing = TRUE)
  top_k <- head(order_idx, k)
  
  # Weighted average prediction
  top_sims <- sim_scores[top_k]
  top_ratings <- ratings[top_k]
  
  if (sum(abs(top_sims)) == 0) {
    prediction <- mean(top_ratings)
  } else {
    prediction <- sum(top_sims * top_ratings) / sum(abs(top_sims))
  }
  
  return(list(cf = cf, prediction = prediction))
}

# Get recommendations for a user
cf_recommend <- function(cf, user_id, n = 5, method = "item-based", k = 5, sim_method = "cosine") {
  user_idx <- which(rownames(cf$rating_matrix) == as.character(user_id))
  
  if (length(user_idx) == 0) {
    cat("\033[1;33mUser has no ratings yet\033[0m\n")
    return(NULL)
  }
  
  # Get unrated items
  user_ratings <- cf$rating_matrix[user_idx, ]
  unrated_items <- which(is.na(user_ratings))
  
  if (length(unrated_items) == 0) {
    cat("\033[1;33mUser has rated all items\033[0m\n")
    return(NULL)
  }
  
  # Predict ratings for unrated items
  predictions <- numeric(length(unrated_items))
  
  for (i in seq_along(unrated_items)) {
    item_id <- as.integer(colnames(cf$rating_matrix)[unrated_items[i]])
    
    if (method == "user-based") {
      result <- predict_user_based(cf, user_id, item_id, k, sim_method)
    } else {
      result <- predict_item_based(cf, user_id, item_id, k, sim_method)
    }
    
    cf <- result$cf
    predictions[i] <- result$prediction
  }
  
  # Create recommendations dataframe
  item_ids <- as.integer(colnames(cf$rating_matrix)[unrated_items])
  recommendations <- data.frame(
    item_id = item_ids,
    predicted_rating = predictions,
    stringsAsFactors = FALSE
  )
  
  # Add titles
  recommendations$title <- sapply(recommendations$item_id, function(id) {
    idx <- which(cf$items$item_id == id)
    if (length(idx) > 0) cf$items$title[idx] else "Unknown"
  })
  
  # Remove NA predictions and sort
  recommendations <- recommendations[!is.na(recommendations$predicted_rating), ]
  recommendations <- recommendations[order(recommendations$predicted_rating, decreasing = TRUE), ]
  
  return(list(cf = cf, recommendations = head(recommendations, n)))
}

# -------------------------------
# Global CF instance
# -------------------------------
cf <- create_cf()

# Initialize with movie catalog
initialize_movie_catalog <- function() {
  movies <- list(
    list(1, "The Dark Knight"),
    list(2, "Inception"),
    list(3, "Toy Story"),
    list(4, "The Notebook"),
    list(5, "The Matrix"),
    list(6, "Finding Nemo"),
    list(7, "The Avengers"),
    list(8, "Interstellar"),
    list(9, "Love Actually"),
    list(10, "The Hunger Games"),
    list(11, "Pulp Fiction"),
    list(12, "Frozen"),
    list(13, "Titanic"),
    list(14, "Star Wars"),
    list(15, "The Lion King")
  )
  
  for (movie in movies) {
    assign("cf", cf_add_item(cf, movie[[1]], movie[[2]]), envir = .GlobalEnv)
  }
  
  cat("\033[1;32m✓ Initialized catalog with", length(movies), "movies\033[0m\n\n")
}

# Add sample users with ratings
initialize_sample_data <- function() {
  # User 1: Likes action/sci-fi
  ratings_u1 <- list(
    list(1, 1, 9), list(1, 2, 9), list(1, 5, 10), list(1, 7, 8), 
    list(1, 8, 9), list(1, 14, 9)
  )
  
  # User 2: Likes animation
  ratings_u2 <- list(
    list(2, 3, 9), list(2, 6, 10), list(2, 12, 9), list(2, 15, 10),
    list(2, 1, 6), list(2, 4, 5)
  )
  
  # User 3: Likes romance
  ratings_u3 <- list(
    list(3, 4, 10), list(3, 9, 9), list(3, 13, 10), list(3, 2, 5),
    list(3, 7, 4), list(3, 3, 7)
  )
  
  # User 4: Likes action/sci-fi (similar to User 1)
  ratings_u4 <- list(
    list(4, 1, 8), list(4, 5, 9), list(4, 7, 9), list(4, 14, 10),
    list(4, 11, 8), list(4, 4, 3)
  )
  
  all_ratings <- c(ratings_u1, ratings_u2, ratings_u3, ratings_u4)
  
  for (rating in all_ratings) {
    assign("cf", cf_add_rating(cf, rating[[1]], rating[[2]], rating[[3]]), 
           envir = .GlobalEnv)
  }
  
  cat("\033[1;32m✓ Added sample ratings for 4 users\033[0m\n\n")
}

# -------------------------------
# Interactive API
# -------------------------------
add_item <- function(item_id, title) {
  cat("\033[1;34m━━━ Adding Item ━━━\033[0m\n")
  cat("ID:", item_id, "\n")
  cat("Title:", title, "\n\n")
  
  assign("cf", cf_add_item(cf, item_id, title), envir = .GlobalEnv)
  
  cat("\033[1;32m✓ Item added\033[0m\n")
  cat("Total items:", nrow(cf$items), "\n\n")
}

rate_item <- function(user_id, item_id, rating) {
  # Find item title
  item_idx <- which(cf$items$item_id == item_id)
  
  if (length(item_idx) == 0) {
    cat("\033[1;31mError: Item not found\033[0m\n")
    return(invisible(NULL))
  }
  
  item_title <- cf$items$title[item_idx]
  
  cat("\033[1;34m━━━ Rating Item ━━━\033[0m\n")
  cat("User:", user_id, "\n")
  cat("Item:", item_title, "\n")
  cat("Rating:", rating, "/ 10\n\n")
  
  assign("cf", cf_add_rating(cf, user_id, item_id, rating), envir = .GlobalEnv)
  
  cat("\033[1;32m✓ Rating added\033[0m\n")
  cat("Total ratings:", nrow(cf$ratings), "\n\n")
}

get_recommendations <- function(user_id, n = 5, method = "item-based", k = 5) {
  cat("\033[1;35m━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\033[0m\n")
  cat("\033[1;35m  RECOMMENDATIONS FOR USER", user_id, "\033[0m\n")
  cat("\033[1;35m━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\033[0m\n\n")
  cat("Method:", method, "\n")
  cat("Neighbors (k):", k, "\n\n")
  
  result <- cf_recommend(cf, user_id, n, method, k, sim_method = "cosine")
  
  if (is.null(result)) {
    return(invisible(NULL))
  }
  
  assign("cf", result$cf, envir = .GlobalEnv)
  recs <- result$recommendations
  
  if (is.null(recs) || nrow(recs) == 0) {
    cat("\033[1;33mNo recommendations available\033[0m\n\n")
    return(invisible(NULL))
  }
  
  cat("Top recommendations:\n\n")
  
  for (i in seq_len(nrow(recs))) {
    cat(sprintf("\033[1;32m%d.\033[0m %s\n", i, recs$title[i]))
    cat(sprintf("   Predicted Rating: \033[1;36m%.2f\033[0m / 10\n\n", 
                recs$predicted_rating[i]))
  }
}

show_rating_matrix <- function() {
  if (is.null(cf$rating_matrix)) {
    cat("\033[1;33mNo ratings yet\033[0m\n\n")
    return()
  }
  
  cat("\033[1;33m━━━ User-Item Rating Matrix ━━━\033[0m\n\n")
  
  # Create displayable matrix with item titles
  display_matrix <- cf$rating_matrix
  colnames(display_matrix) <- sapply(colnames(cf$rating_matrix), function(id) {
    idx <- which(cf$items$item_id == as.integer(id))
    if (length(idx) > 0) {
      title <- cf$items$title[idx]
      if (nchar(title) > 15) {
        paste0(substr(title, 1, 12), "...")
      } else {
        title
      }
    } else {
      id
    }
  })
  
  # Show matrix
  print(display_matrix)
  
  cat("\n")
  cat("Matrix dimensions:", nrow(cf$rating_matrix), "users ×", 
      ncol(cf$rating_matrix), "items\n")
  cat("Total ratings:", sum(!is.na(cf$rating_matrix)), "\n")
  cat("Sparsity:", round(sum(is.na(cf$rating_matrix)) / 
                         (nrow(cf$rating_matrix) * ncol(cf$rating_matrix)) * 100, 2), "%\n\n")
}

show_user_ratings <- function(user_id) {
  user_idx <- which(rownames(cf$rating_matrix) == as.character(user_id))
  
  if (length(user_idx) == 0) {
    cat("\033[1;33mUser", user_id, "has no ratings\033[0m\n\n")
    return()
  }
  
  cat("\033[1;32m━━━ Ratings for User", user_id, "━━━\033[0m\n\n")
  
  user_ratings <- cf$rating_matrix[user_idx, ]
  rated_items <- which(!is.na(user_ratings))
  
  if (length(rated_items) == 0) {
    cat("\033[1;33mNo ratings\033[0m\n\n")
    return()
  }
  
  for (item_idx in rated_items) {
    item_id <- as.integer(colnames(cf$rating_matrix)[item_idx])
    item_title <- cf$items$title[cf$items$item_id == item_id]
    rating <- user_ratings[item_idx]
    
    cat(sprintf("  • %s: \033[1;36m%.1f\033[0m/10\n", item_title, rating))
  }
  
  cat("\nTotal ratings:", length(rated_items), "\n")
  cat("Average rating:", round(mean(user_ratings, na.rm = TRUE), 2), "/10\n\n")
}

compare_methods <- function(user_id, n = 5) {
  cat("\033[1;35m━━━ Comparing Recommendation Methods ━━━\033[0m\n\n")
  
  cat("\033[1;36m▸ Item-Based Collaborative Filtering:\033[0m\n")
  get_recommendations(user_id, n, method = "item-based", k = 5)
  
  cat("\n\033[1;36m▸ User-Based Collaborative Filtering:\033[0m\n")
  get_recommendations(user_id, n, method = "user-based", k = 5)
}

simulate_new_user <- function() {
  cat("\033[1;35m━━━ Simulating New User (User 5) ━━━\033[0m\n\n")
  
  # New user rates some movies
  cat("User 5 rates some movies...\n\n")
  
  rate_item(5, 1, 9)   # The Dark Knight
  Sys.sleep(0.3)
  rate_item(5, 5, 10)  # The Matrix
  Sys.sleep(0.3)
  rate_item(5, 14, 9)  # Star Wars
  Sys.sleep(0.3)
  
  cat("\n\033[1;32m✓ Ratings complete\033[0m\n\n")
  
  show_user_ratings(5)
  
  cat("Getting recommendations based on similar users...\n\n")
  get_recommendations(5, 5, method = "item-based")
}

reset_cf <- function() {
  assign("cf", create_cf(), envir = .GlobalEnv)
  cat("\033[1;36m✓ Collaborative filtering system reset\033[0m\n\n")
}

# --------------------------------
# Startup message
# --------------------------------
cat("\033[1;32m━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\033[0m\n")
cat("\033[1;32m  Collaborative Filtering System\033[0m\n")
cat("\033[1;32m━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\033[0m\n\n")
cat("Algorithm: User-Based & Item-Based CF\n")
cat("Similarity: Cosine Similarity / Pearson Correlation\n")
cat("Purpose: Recommend based on user behavior patterns\n\n")
cat("\033[1;33mAvailable Commands:\033[0m\n")
cat("  ➤ initialize_movie_catalog()           # Load movies\n")
cat("  ➤ initialize_sample_data()             # Add sample users\n")
cat("  ➤ rate_item(user_id, item_id, rating)  # Add rating\n")
cat("  ➤ show_rating_matrix()                 # View matrix\n")
cat("  ➤ show_user_ratings(user_id)           # View user ratings\n")
cat("  ➤ get_recommendations(user_id, 5)      # Get recommendations\n")
cat("  ➤ compare_methods(user_id)             # Compare CF methods\n")
cat("  ➤ simulate_new_user()                  # Demo new user\n")
cat("  ➤ reset_cf()                           # Reset system\n\n")
cat("\033[1;36mQuick Start:\033[0m\n")
cat("  1. initialize_movie_catalog()\n")
cat("  2. initialize_sample_data()\n")
cat("  3. show_rating_matrix()\n")
cat("  4. get_recommendations(5, method='item-based')\n\n")
