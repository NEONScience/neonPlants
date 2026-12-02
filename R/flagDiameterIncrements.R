#' @title Identify anomalous NEON Vegetation Structure stemDiameter values
#'
#' @author Courtney L Meier \email{cmeier@BattelleEcology.org} \cr
#'
#' @description Identifies anomalous stemDiameter values per individualID by comparing time series data that result in increments > 3.5 cm/year (e.g., data entry errors). Rows with a stemDiameter that contribute to increments > 3.5 cm/year are iteratively flagged until none remain.
#'
#' @details This is a helper function for the estimateWoodProd() function, called within calculateTransitions().
#'
#' @param appIndTable Table (generated in estimateWoodProd()) containing records with stemDiameter for individual trees. Input data must be grouped by individualID and arranged by date within group. [data.frame]
#' 
#' @param threshold The increment threshold in cm/year beyond which stemDiameter values are flagged.
#' 
#' @param flaggedColumn The name of the logical (TRUE/FALSE) column that holds function output. If it does not exist, the function creates the column and sets the initial value to FALSE for all rows.
#'
#' @return A table with one record per observation per individual, with anomalous values identified in the column specified by the "flaggedColumn" argument.
#'
#' @keywords internal

flagDiameterIncrements <- function(appIndTable, 
                                   threshold = 3.5, 
                                   flaggedColumn = "incrementFlag") {
  
  #   Create the flag column as FALSE if it doesn't already exist
  if (!flaggedColumn %in% names(appIndTable)) {
    appIndTable[[flaggedColumn]] <- FALSE
  }
  
  repeat {
    idx <- which(!appIndTable[[flaggedColumn]])
    if (length(idx) < 2) break
    
    d <- appIndTable[idx, ]
    
    rateOf <- function(x) {
      yrs <- lubridate::time_length(x$estimatedDate - dplyr::lag(x$estimatedDate), unit = "year")
      abs((x$stemDiameter - dplyr::lag(x$stemDiameter)) / yrs)
    }
    
    absRate <- rateOf(d)
    if (all(is.na(absRate)) || max(absRate, na.rm = TRUE) <= threshold) break
    
    i <- which.max(absRate)   # offending pair is (i - 1, i)
    
    #   Function: Identify largest rate left after dropping a candidate; removal bridges the gap
    #--> Note: If no rate can be computed (fewer than two rows left), return 0 so there is no evidence against that candidate.
    worstAfterDrop <- function(drop) {
      r <- rateOf(d[-drop, ])
      if (all(is.na(r))) 0 else max(r, na.rm = TRUE)
    }
    
    flagPos <- if (worstAfterDrop(i - 1) <= worstAfterDrop(i)) i - 1 else i
    appIndTable[[flaggedColumn]][idx[flagPos]] <- TRUE
  }
  
  appIndTable
} # end function



#--> Function above doesn't get the flagging right for NEON.PLA.D01.BART.02781, in that stemDiameter = 22 in 2016 is inappropriately flagged. Code below may be a way to get around this, need to test.

# flag_stem_outliers <- function(df,
#                                threshold = 3.5,
#                                value_col = "stemDiameter",
#                                time_col = "predictedDate",
#                                flag_col = "incrementFlag",
#                                combine = c("intersect", "union"),
#                                max_drop = 2,
#                                min_keep = 3) {
#   
#   combine <- match.arg(combine)
#   n_rows <- nrow(df)
#   flags_out <- rep(FALSE, n_rows)
#   
#   # Convert time to decimal years so the rate is in cm/year
#   time_raw <- df[[time_col]]
#   time_yr <- if (lubridate::is.Date(time_raw) || lubridate::is.POSIXt(time_raw)) {
#     lubridate::decimal_date(time_raw)
#   } else {
#     as.numeric(time_raw)
#   }
#   value <- as.numeric(df[[value_col]])
#   
#   # Only usable rows take part in the calculations; sort by time
#   keep_idx <- which(!is.na(time_yr) & !is.na(value))
#   if (length(keep_idx) < 2) {
#     df[[flag_col]] <- flags_out
#     return(df)
#   }
#   ord <- keep_idx[order(time_yr[keep_idx])]
#   t <- time_yr[ord]
#   v <- value[ord]
#   m <- length(ord)
#   
#   # Stage 1: rate flag. Both endpoints of any steep adjacent increment
#   dt <- diff(t)
#   dv <- diff(v)
#   rate <- ifelse(dt > 0, abs(dv) / dt, NA_real_)
#   steep <- !is.na(rate) & rate > threshold
#   flag_rate <- c(FALSE, steep) | c(steep, FALSE)
#   
#   # Quick screen: with intersect, no steep rate means no flags, so skip the fit
#   if (combine == "intersect" && !any(flag_rate)) {
#     df[[flag_col]] <- flags_out
#     return(df)
#   }
#   
#   # Stage 2: robust outlier flag using LTS, then a refit on retained points
#   flag_outlier <- rep(FALSE, m)
#   if (m > min_keep - 1) {
#     h <- max(min_keep, m - max_drop)
#     nsamp <- if (choose(m, h) <= 20000) "exact" else 500
#     d <- data.frame(t = t, v = v)
#     
#     fit <- tryCatch(
#       robustbase::ltsReg(v ~ t, data = d, h = h, nsamp = nsamp),
#       error = function(e) NULL
#     )
#     
#     if (!is.null(fit)) {
#       retained <- which(fit$lts.wt > 0)
#       if (length(retained) >= 2) {
#         ols <- stats::lm(v ~ t, data = d[retained, , drop = FALSE])
#         pred <- stats::predict(ols, newdata = d)
#         deviation <- abs(v - pred)
#         
#         # Distance from each point to its nearest neighbour in time
#         gap_mat <- abs(outer(t, t, "-"))
#         diag(gap_mat) <- Inf
#         nearest_gap <- apply(gap_mat, 1, min)
#         
#         tolerance <- threshold * nearest_gap
#         flag_outlier <- !is.na(deviation) & deviation > tolerance
#       }
#     }
#   }
#   
#   # Combine the two stages
#   flag_sorted <- if (combine == "intersect") {
#     flag_rate & flag_outlier
#   } else {
#     flag_rate | flag_outlier
#   }
#   
#   # Map the flags back to the original row order
#   flags_out[ord] <- flag_sorted
#   df[[flag_col]] <- flags_out
#   df
# }


