# ------------------------------------------------------------
# B. Original bootstrap: readily available checks (NO rerun)
# ------------------------------------------------------------
if (exists("boot_fear_final")) {
  b <- boot_fear_final$t
  colnames(b) <- names(coef(model_fear_final))
  cat("\n--- Existing bootstrap coefficient checks ---\n")
  cat("Number of resamples:", nrow(b), "\n")
  cat("Rows with all finite coefficients:",
      sum(apply(b, 1, function(x) all(is.finite(x)))), "\n")
  cat("Rows with any |slope beta| > 10:",
      sum(apply(b[, -1, drop = FALSE], 1,
                function(x) any(abs(x) > 10, na.rm = TRUE))), "\n")
  for (term in c("trained_othersYes", "sex_cleanMale")) {
    x <- b[, term]
    x <- x[is.finite(x)]
    if (length(x) > 0) {
      cat(term, "\n")
      cat("  Bootstrap 95% OR CI:",
          paste(round(exp(quantile(x, c(0.025, 0.975))), 3),
                collapse = " to "), "\n")
      cat("  Fraction with beta > 0:", round(mean(x > 0), 3), "\n")
    }
  }
  cat("IMPORTANT: finite coefficients are NOT proof of GLM convergence.\n")
}

# ------------------------------------------------------------
# C. Bootstrap diagnostics: 2,000 stratified refits (NEW run)
# ------------------------------------------------------------
# Set FALSE if you only need the results from part B.
RUN_BOOT_DIAGNOSTICS <- TRUE

if (RUN_BOOT_DIAGNOSTICS) {
  expected <- names(coef(model_fear_final))
  extras <- c("converged", "complete_coefs", "warning_01",
              "large_beta", "fit_error")

  boot_diagnostic_function <- function(data, indices) {
    d <- data[indices, , drop = FALSE]
    result <- setNames(rep(NA_real_, length(expected) + length(extras)),
                       c(expected, extras))
    warning_text <- character(0)

    fit <- tryCatch(
      withCallingHandlers(
        glm(
          ai_fears_bin ~ expertise_3 + use_frequency_2 + rural +
            trained_others + sex_clean,
          data = d,
          family = binomial(link = "logit")
        ),
        warning = function(w) {
          warning_text <<- c(warning_text, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) NULL
    )

    if (is.null(fit)) {
      result[extras] <- c(0, 0, NA, NA, 1)
      return(result)
    }

    beta <- coef(fit)
    result[expected] <- beta[expected]
    result["converged"] <- as.numeric(isTRUE(fit$converged))
    result["complete_coefs"] <- as.numeric(
      fit$rank == length(expected) &&
        all(is.finite(beta[expected]))
    )
    result["warning_01"] <- as.numeric(any(grepl(
      "fitted probabilities numerically 0 or 1|algorithm did not converge",
      warning_text, ignore.case = TRUE
    )))
    result["large_beta"] <- as.numeric(any(
      abs(beta[names(beta) != "(Intercept)"]) > 10, na.rm = TRUE
    ))
    result["fit_error"] <- 0
    result
  }

  set.seed(2026)
  boot_diag <- boot::boot(
    data = fear_model_data,
    statistic = boot_diagnostic_function,
    R = 2000,
    strata = fear_model_data$ai_fears_bin
  )

  diag_table <- as.data.frame(boot_diag$t)
  names(diag_table) <- names(boot_diag$t0)

  cat("\n--- 2,000-resample bootstrap diagnostics ---\n")
  cat("GLM converged:", sum(diag_table$converged == 1, na.rm = TRUE), "/ 2000\n")
  cat("Converged AND complete coefficients:",
      sum(diag_table$converged == 1 & diag_table$complete_coefs == 1,
          na.rm = TRUE), "/ 2000\n")
  cat("Fit errors:", sum(diag_table$fit_error == 1, na.rm = TRUE), "\n")
  cat("Warnings suggesting fitting/separation problems:",
      sum(diag_table$warning_01 == 1, na.rm = TRUE), "\n")
  cat("Very large slopes (|beta| > 10):",
      sum(diag_table$large_beta == 1, na.rm = TRUE), "\n")

  good <- diag_table$converged == 1 & diag_table$complete_coefs == 1
  for (term in c("trained_othersYes", "sex_cleanMale")) {
    x <- diag_table[good, term]
    x <- x[is.finite(x)]
    if (length(x) > 0) {
      cat("\n", term, "\n", sep = "")
      cat("  Fraction beta > 0:", round(mean(x > 0), 3), "\n")
      cat("  95% percentile bootstrap OR CI:",
          paste(round(exp(quantile(x, c(0.025, 0.975))), 3),
                collapse = " to "), "\n")
    }
  }

  write.csv(diag_table, "Bootstrap_diagnostic_2000.csv", row.names = FALSE)
  cat("\nSaved: Bootstrap_diagnostic_2000.csv\n")
  cat("Warning/large beta indicators are only screening flags;\n")
  cat("they do not formally establish or rule out separation.\n")
}

# Optional formal check on the ORIGINAL model only:
# install.packages("detectseparation")
# sep_original <- glm(
#   formula(model_fear_final), data = fear_model_data,
#   family = binomial(link = "logit"),
#   method = detectseparation::detect_separation
# )
# print(sep_original)
