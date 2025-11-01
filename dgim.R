# Load dependencies (none needed for basic DGIM)

# -------------------------------
# DGIM Algorithm Structure & Logic
# -------------------------------

# Bucket structure: list(timestamp, size)
# Buckets are stored from NEWEST to OLDEST (right to left)
create_dgim <- function(window_size = 32) {
  list(
    buckets = list(),         # List of buckets: newest first
    window_size = window_size,
    current_time = 0,
    stream = c()
  )
}

# Add a new bit to the stream
dgim_update <- function(dgim, bit) {
  dgim$current_time <- dgim$current_time + 1
  dgim$stream <- c(dgim$stream, bit)
  
  # Remove buckets outside window (oldest buckets at the end of list)
  dgim$buckets <- Filter(function(bucket) {
    bucket$timestamp > dgim$current_time - dgim$window_size
  }, dgim$buckets)
  
  # If bit is 0, nothing to do
  if (bit == 0) {
    return(dgim)
  }
  
  # If bit is 1, create new bucket of size 1 at the front (most recent)
  new_bucket <- list(timestamp = dgim$current_time, size = 1)
  dgim$buckets <- c(list(new_bucket), dgim$buckets)
  
  # Merge buckets to maintain DGIM rules
  dgim <- merge_buckets(dgim)
  
  return(dgim)
}

# Correct merge logic: keep newest bucket, merge two oldest of same size
merge_buckets <- function(dgim) {
  if (length(dgim$buckets) < 3) {
    return(dgim)
  }
  
  # Continue merging while there are 3 buckets of same size
  merged <- TRUE
  while (merged) {
    merged <- FALSE
    sizes <- sapply(dgim$buckets, function(b) b$size)
    
    # Find sizes that appear 3 or more times
    for (sz in unique(sizes)) {
      indices <- which(sizes == sz)
      
      if (length(indices) >= 3) {
        # Get the two OLDEST buckets of this size (last two in indices)
        # These are at the END of the list since list is newest->oldest
        idx1 <- indices[length(indices) - 1]  # Second oldest
        idx2 <- indices[length(indices)]       # Oldest
        
        # Merge: new bucket has size doubled and timestamp of the NEWER one
        merged_bucket <- list(
          timestamp = dgim$buckets[[idx1]]$timestamp,  # Timestamp of newer bucket
          size = sz * 2
        )
        
        # Remove both old buckets
        dgim$buckets <- dgim$buckets[-c(idx1, idx2)]
        
        # Insert merged bucket at position idx1 (maintaining order)
        dgim$buckets <- append(dgim$buckets, list(merged_bucket), after = idx1 - 1)
        
        merged <- TRUE
        break  # Start over to check for new violations
      }
    }
  }
  
  return(dgim)
}

# Corrected query: find oldest bucket that's at least partially in range
dgim_query <- function(dgim, k = NULL) {
  if (is.null(k)) {
    k <- dgim$window_size
  }
  
  if (length(dgim$buckets) == 0) {
    return(0)
  }
  
  # Cutoff timestamp: bits after this are in the query range
  cutoff_time <- dgim$current_time - k
  count <- 0
  partial_bucket_found <- FALSE
  
  # Iterate from newest to oldest
  for (i in seq_along(dgim$buckets)) {
    bucket <- dgim$buckets[[i]]
    
    # Bucket is fully inside the query window
    if (bucket$timestamp > cutoff_time) {
      count <- count + bucket$size
    } else {
      # This is the oldest bucket partially in window
      # Add half its size (DGIM estimation rule)
      count <- count + bucket$size / 2
      partial_bucket_found <- TRUE
      break  # No need to check older buckets
    }
  }
  
  return(count)
}

# -------------------------------
# Global DGIM instance
# -------------------------------
dgim <- create_dgim(window_size = 32)

# -------------------------------
# Interactive API for users
# -------------------------------
add_bit <- function(bit) {
  if (!bit %in% c(0, 1)) {
    cat("\033[1;31mError: bit must be 0 or 1\033[0m\n")
    return(invisible(NULL))
  }
  
  cat("\033[1;34mAdding bit:\033[0m", bit, "at time", dgim$current_time + 1, "\n")
  assign("dgim", dgim_update(dgim, bit), envir = .GlobalEnv)
  
  if (bit == 1 && length(dgim$buckets) > 0) {
    cat("  Buckets (newest→oldest):", 
        paste(sapply(dgim$buckets, function(b) 
          paste0("[", b$size, "@", b$timestamp, "]")), collapse = " "), "\n")
  }
}

query_ones <- function(k = NULL) {
  if (is.null(k)) {
    k <- dgim$window_size
  }
  
  if (k > dgim$window_size) {
    cat("\033[1;31mError: k cannot exceed window size\033[0m\n")
    return(invisible(NULL))
  }
  
  if (length(dgim$stream) == 0) {
    cat("\033[1;33mNo data in stream yet\033[0m\n")
    return(invisible(NULL))
  }
  
  estimate <- dgim_query(dgim, k)
  
  # Calculate true count
  window_start <- max(1, length(dgim$stream) - k + 1)
  window_end <- length(dgim$stream)
  window_bits <- dgim$stream[window_start:window_end]
  true_count <- sum(window_bits)
  
  cat("\n\033[1;32m━━━ Query Results ━━━\033[0m\n")
  cat("Query range: last", k, "bits (positions", window_start, "to", window_end, ")\n")
  cat("Estimated count:", estimate, "\n")
  cat("True count:     ", true_count, "\n")
  
  if (true_count > 0) {
    error_pct <- abs(estimate - true_count) / true_count * 100
    cat("Relative error: ", round(error_pct, 2), "%\n", sep = "")
  } else {
    cat("Relative error:  N/A (no ones in range)\n")
  }
  cat("\n")
}

show_stream <- function(show_last = NULL) {
  if (length(dgim$stream) == 0) {
    cat("\n\033[1;33mStream is empty\033[0m\n\n")
    return()
  }
  
  if (is.null(show_last)) {
    show_last <- min(dgim$window_size, length(dgim$stream))
  }
  
  window_start <- max(1, length(dgim$stream) - show_last + 1)
  window_bits <- dgim$stream[window_start:length(dgim$stream)]
  
  cat("\n\033[1;33mStream Window\033[0m (last", length(window_bits), "bits):\n")
  
  # Show in groups of 8 for readability
  for (i in seq(1, length(window_bits), by = 8)) {
    end_idx <- min(i + 7, length(window_bits))
    chunk <- window_bits[i:end_idx]
    pos <- window_start + i - 1
    cat(sprintf("  [%3d-%3d]: %s\n", pos, pos + length(chunk) - 1, 
                paste(chunk, collapse = "")))
  }
  
  cat("  Total ones:", sum(window_bits), "\n")
  cat("  Buckets stored:", length(dgim$buckets), "\n\n")
}

show_buckets <- function() {
  if (length(dgim$buckets) == 0) {
    cat("\033[1;33mNo buckets (no ones in current window)\033[0m\n\n")
    return()
  }
  
  cat("\033[1;32m━━━ Current Buckets ━━━\033[0m\n")
  cat("Order: Newest → Oldest\n")
  cat("Size | Timestamp | Age | Position\n")
  cat("-----|-----------|-----|----------\n")
  
  for (i in seq_along(dgim$buckets)) {
    bucket <- dgim$buckets[[i]]
    age <- dgim$current_time - bucket$timestamp
    cat(sprintf("%4d | %9d | %3d | %s\n", 
                bucket$size, 
                bucket$timestamp, 
                age,
                if(i == 1) "← newest" else if(i == length(dgim$buckets)) "← oldest" else ""))
  }
  cat("\n")
}

reset_dgim <- function(window_size = 32) {
  assign("dgim", create_dgim(window_size), envir = .GlobalEnv)
  cat("\033[1;36m✓ DGIM algorithm reset\033[0m\n")
  cat("Window size:", window_size, "bits\n\n")
}

# Simulate a stream of bits with visualization
simulate_stream <- function(bits, delay = 0.05) {
  if (is.character(bits)) {
    bits <- as.integer(strsplit(bits, "")[[1]])
  }
  
  cat("\033[1;35m━━━ Simulating Stream ━━━\033[0m\n")
  cat("Processing", length(bits), "bits...\n\n")
  
  for (bit in bits) {
    add_bit(bit)
    if (delay > 0) {
      Sys.sleep(delay)
    }
  }
  
  cat("\n\033[1;32m✓ Stream simulation complete\033[0m\n\n")
  show_buckets()
  show_stream()
}

# Test with known pattern
test_dgim <- function() {
  reset_dgim(32)
  
  cat("\033[1;36m━━━ Testing DGIM Algorithm ━━━\033[0m\n\n")
  
  # Test case: specific pattern
  test_bits <- "11110011001111000011110000111100"
  
  cat("Test pattern:", test_bits, "\n")
  cat("Pattern length:", nchar(test_bits), "bits\n")
  cat("Actual ones:", sum(as.integer(strsplit(test_bits, "")[[1]])), "\n\n")
  
  simulate_stream(test_bits, delay = 0)
  
  cat("\n\033[1;36m━━━ Running Queries ━━━\033[0m\n")
  
  # Test different window sizes
  for (k in c(8, 16, 24, 32)) {
    query_ones(k)
  }
}

# --------------------------------
# Startup message
# --------------------------------
cat("\033[1;32m━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\033[0m\n")
cat("\033[1;32m DGIM Algorithm Implementation\033[0m\n")
cat("\033[1;32m━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\033[0m\n\n")
cat("Algorithm: Datar-Gionis-Indyk-Motwani\n")
cat("Purpose: Count ones in binary stream windows\n")
cat("Window size:", dgim$window_size, "bits\n")
cat("Error bound: ≤50% (theoretical)\n\n")
cat("\033[1;33mAvailable Commands:\033[0m\n")
cat("  ➤ add_bit(1)                      # Add single bit\n")
cat("  ➤ simulate_stream('110010110')    # Add multiple bits\n")
cat("  ➤ query_ones(16)                  # Estimate ones in last k bits\n")
cat("  ➤ show_stream()                   # Display current window\n")
cat("  ➤ show_buckets()                  # Show bucket structure\n")
cat("  ➤ test_dgim()                     # Run comprehensive test\n")
cat("  ➤ reset_dgim(32)                  # Reset with new window size\n\n")

