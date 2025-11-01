# Load dependencies
if (!require(digest)) install.packages("digest", repos = "https://cloud.r-project.org")
library(digest)

create_bloom_filter <- function(size = 20, hash_count = 3) {
  list(
    filter = rep(FALSE, size),
    size = size,
    hash_count = hash_count
  )
}

# Correct double hashing implementation
hash_indices <- function(item, size, hash_count) {
  # Generate two base hashes using different algorithms
  # Convert to raw bytes to avoid overflow issues
  hash1_raw <- digest(item, algo = "md5", serialize = FALSE, raw = TRUE)
  hash2_raw <- digest(item, algo = "sha256", serialize = FALSE, raw = TRUE)

  # Convert first 4 bytes to integer for each hash
  h1 <- sum(as.integer(hash1_raw[1:4]) * 256^(0:3))
  h2 <- sum(as.integer(hash2_raw[1:4]) * 256^(0:3))
  
  # Use double hashing: g_i(x) = (h1(x) + i*h2(x)) mod m
  indices <- numeric(hash_count)
  for (i in 1:hash_count) {
    # Ensure non-negative and within range [1, size]
    indices[i] <- ((h1 + (i - 1) * h2) %% size) + 1
  }
  
  return(unique(indices))
}

bloom_add <- function(bloom, item) {
  indices <- hash_indices(item, bloom$size, bloom$hash_count)
  bloom$filter[indices] <- TRUE
  return(bloom)
}

bloom_check <- function(bloom, item) {
  indices <- hash_indices(item, bloom$size, bloom$hash_count)
  res <- all(bloom$filter[indices])
  return(isTRUE(res))
}

# -------------------------------
# Global Bloom Filter instance
# -------------------------------
bf <- create_bloom_filter(size = 20, hash_count = 3)

# -------------------------------
# Interactive API for users
# -------------------------------
add_item <- function(item) {
  indices <- hash_indices(item, bf$size, bf$hash_count)
  cat("\033[1;34mAdding:\033[0m", item, "\n")
  cat("  Hash indices:", paste(indices, collapse = ", "), "\n")
  assign("bf", bloom_add(bf, item), envir = .GlobalEnv)
  show_filter()
}

check_item <- function(item) {
  indices <- hash_indices(item, bf$size, bf$hash_count)
  res <- bloom_check(bf, item)
  color <- if (isTRUE(res)) "\033[1;32m" else "\033[1;31m"
  message <- if (isTRUE(res)) "Possibly in set" else "Definitely not in set"
  cat(color, item, ":", message, "\033[0m\n")
  cat("  Checked indices:", paste(indices, collapse = ", "), "\n")
}

show_filter <- function() {
  cat("\n\033[1;33mCurrent Bloom Filter State:\033[0m\n")
  cat(ifelse(bf$filter, "🟩", "⬛"), "\n\n")
}

reset_filter <- function(size = 20, hash_count = 3) {
  assign("bf", create_bloom_filter(size, hash_count), envir = .GlobalEnv)
  cat("\033[1;36mBloom filter reset.\033[0m\n")
  show_filter()
}

# --------------------------------
# Helper message for interactive use
# --------------------------------
cat("\033[1;32mBloom Filter model loaded!\033[0m\n")
cat("Available commands:\n")
cat("  ➤ add_item('apple')     # Add an element\n")
cat("  ➤ check_item('grape')   # Check membership\n")
cat("  ➤ show_filter()         # Display bit array\n")
cat("  ➤ reset_filter()        # Reset the model\n\n")

