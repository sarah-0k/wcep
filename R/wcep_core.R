# Function: wcep_core
#
# Analyze Weighted Composite EndPoints for one data set and produce life table, survival
# probabilities, variances, and 95% C.I. by given alpha or by default alpha = 0.05.
#
# Authors: Majid Nabipoor, Jeff Bakal
# revised: Sep. 2019, Jan. 2020, Oct. 2020

 wcep_core <- function(x, ew, alpha, simplify, group_n) {

   out <- list(); class(out) <- "wcep"

   ID <- TIME <- EVENT <- event <- weight <- i_key <- evtp_h <- event_base <- evtm_h <- censor_time <- NULL

   setnames(x,  c("ID", "EVENT", "TIME"))
   setnames(ew, c("event", "weight"))
   x[, `:=`(EVENT = as.character(EVENT), TIME = as.numeric(TIME))]
   ew[, event := as.character(event)]

   # --- Event matching ---
   missing_evts <- setdiff(unique(x$EVENT), ew$event)
   if (length(missing_evts))
     stop("Error: Data contains events not in weight file: ",
          paste(missing_evts, collapse = ", "), call. = F)

   max_time <- max(x$TIME)

   term_events <- ew$event[which(ew$weight == 1)]
   cens_events <- ew$event[which(ew$weight == 0)]
   term_ind <- if (length(term_events)) term_events[1] else NA_character_
   cens_ind <- if (length(cens_events)) cens_events[1] else NA_character_

   # --- Consolidate events ---
   x[EVENT %in% term_events, EVENT := term_ind]
   x[EVENT %in% cens_events, EVENT := cens_ind]

   # -- Integer key, sort, n ---
   x[, i_key := as.integer(frank(ID, ties.method = "dense"))]
   setorder(x, i_key, TIME)
   n <- max(x$i_key)

   # --- Helper function for sorting ---
   first_per_subject <- function(idx) idx[!duplicated(x$i_key[idx])]


   # --- Data validation: collect all problems, then stop once ---
   show_ids <- function(rows) {
     ids <- unique(x$ID[rows])
     paste0(paste(ids[seq_len(min(5, length(ids)))], collapse = ", "),
            if (length(ids) > 5) paste0(" ... (", length(ids), " IDs in total)") else "")
   }

   # rows (in sorted order) whose subject and time match the previous row in `rows`
   adjacent_dups <- function(rows) {
     if (length(rows) < 2L) return(integer(0))
     a <- rows[-length(rows)]
     b <- rows[-1L]
     b[x$i_key[a] == x$i_key[b] & x$TIME[a] == x$TIME[b]]
   }

   errs <- character(0)

   is_cens <- x$EVENT %in% cens_ind          # FALSE everywhere if cens_ind is NA
   is_term <- x$EVENT %in% term_ind

   # 1-3. Multiple events for the same ID at the same TIME, reported as one error:
   #      - two non-censoring events at the same TIME
   #      - two censoring events at the same TIME
   #      - a terminal event at the same TIME as a censoring event
   dup    <- adjacent_dups(which(!is_cens))
   dup_c  <- adjacent_dups(which(is_cens))
   key    <- x$i_key * (max_time + 1) + x$TIME
   tc_bad <- which(is_term & key %in% key[is_cens])

   same_time <- c(dup, dup_c, tc_bad)
   if (length(same_time))
     errs <- c(errs, paste0("Multiple events for the same ID at the same time interval. Affected ID(s): ",
                            show_ids(same_time)))

   # 4. Nothing may occur at a LATER time than a terminal or censoring event
   for (chk in list(list(ind = term_ind, lab = "terminal"),
                    list(ind = cens_ind, lab = "censoring"))) {
     if (is.na(chk$ind)) next
     fr <- first_per_subject(which(x$EVENT == chk$ind))   # earliest such event per subject
     stop_time <- rep(Inf, n)
     stop_time[x$i_key[fr]] <- x$TIME[fr]
     bad <- which(x$TIME > stop_time[x$i_key])
     if (length(bad))
       errs <- c(errs, paste0("A ", chk$lab, " event is followed by another event at a later time interval. ",
                              "Affected ID(s): ", show_ids(bad)))
   }

   if (length(errs))
     stop("Data validation failed with ", length(errs), " problem(s):\n",
          paste0("  ", seq_along(errs), ". ", errs, collapse = "\n"),
          call. = FALSE)



   # --- Event renaming: vectorized replacement for nam(), with "_" separator ---
   x[, evtp_h := paste0(EVENT, "_", rowid(i_key, EVENT))]

   # --- Censor bump: a censoring event at max_time moves to max_time + 1 ---
   x[, evtm_h := TIME]
   x[EVENT %in% cens_ind & evtm_h == max_time, evtm_h := max_time + 1]
   x2 <- x

   # --- Time matrix: direct fill instead of pivot_wider ---
   cols <- unique(x2$evtp_h)
   cj   <- match(x2$evtp_h, cols)
   xx   <- matrix(max_time + 1, nrow = n, ncol = length(cols),
                  dimnames = list(NULL, cols))
   xx[cbind(x2$i_key, cj)] <- x2$evtm_h

   # weight per column, taken from the base event directly (no regex)
   col_weight <- ew$weight[match(x2$EVENT[match(cols, x2$evtp_h)], ew$event)]
   tmat <- cbind(t(xx), col_weight)

   # --- Risk set ---
   all_cens_times <- rep(max_time + 1, n)
   all_term_times <- rep(max_time + 1, n)
   fc <- first_per_subject(which(x$EVENT %in% cens_ind))
   ft <- first_per_subject(which(x$EVENT %in% term_ind))
   all_cens_times[x$i_key[fc]] <- x$TIME[fc] + 1
   all_term_times[x$i_key[ft]] <- x$TIME[ft] + 1

   n_riskset <- n - cumsum(tabulate(all_cens_times, max_time) +
                             tabulate(all_term_times, max_time))
   n_riskset[n_riskset <= 0] <- 1e-6

   # --- Variance parameters: one tabulate call instead of apply over columns ---
   valid_cols_idx <- which(!is.na(col_weight) & col_weight != 0)
   W_valid <- col_weight[valid_cols_idx]
   k <- length(valid_cols_idx)

   vcol <- match(cj, valid_cols_idx)
   keep <- !is.na(vcol) & x2$evtm_h >= 1 & x2$evtm_h <= max_time
   event_timepoints <- matrix(
     tabulate((vcol[keep] - 1L) * max_time + as.integer(x2$evtm_h[keep]),
              nbins = max_time * k),
     nrow = max_time, ncol = k)

   pj <- event_timepoints / n_riskset
   uj <- as.vector(pj %*% W_valid)

   # ============================================================================
   # CALL SuRV/VAR FuNCTIONS
   # ============================================================================

   if(simplify == FALSE){
     # 1. Compute Survival Table
     s_table <- survtab(tmat,
                        n,
                        max_time,
                        all_cens_times,
                        uj)

     # 2. Compute Variance (using Optimized C++ Function)
     surv_squared <- colMeans(s_table)^2
     v_vector <- varvec(
       W = W_valid,
       uj = uj,
       pj = pj,
       s_sq = surv_squared,
       censor_times = all_cens_times,
       n_riskset = n_riskset,
       n = n,
       max_time = max_time
     )

     out$life_table <- s_table
     out$survival_probabilities <- colMeans(s_table)
     out$variance <- v_vector
   }

   if(simplify == TRUE){
     # 1. Compute Survival Vector
     surv_simple = cumprod(1-uj)

     # 2. Compute Simplified Variance (using Optimized C++ Function)
     surv_squared = surv_simple^2
     v_vector = varvec_simple(
       W = W_valid,
       uj = uj,
       pj = pj,
       s_sq = surv_squared,
       n_riskset = n_riskset,
       max_time = max_time
     )

     out$survival_probabilities <- surv_simple
     out$variance <- v_vector
   }

   z <- qnorm(1 - alpha / 2)
   out$upper <- pmin(pmax(out$survival_probabilities + z * sqrt(v_vector), 0), 1)
   out$lower <- pmin(pmax(out$survival_probabilities - z * sqrt(v_vector), 0), 1)

   if (!is.null(group_n)) {
     out$n_riskset <- n_riskset
     out$w <- W_valid
     out$pj <- pj
     out$group_n <- group_n
   }

   return(out)
 }
