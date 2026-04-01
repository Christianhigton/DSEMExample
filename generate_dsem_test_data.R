set.seed(20260331)

simulate_dsem_data <- function(
    n_id,
    n_time,
    include_extra = FALSE,
    irregular = FALSE,
    varying_n_time = FALSE,
    missing_rate = 0
) {
    age <- pmax(18, round(rnorm(n_id, mean = 29, sd = 8)))
    traitStress <- pmin(10, pmax(0, round(rnorm(n_id, mean = 4.8, sd = 1.7), 1)))

    ri_dep <- rnorm(n_id, mean = 0, sd = 0.8)
    ri_sm <- rnorm(n_id, mean = 0, sd = 18)
    ri_anx <- rnorm(n_id, mean = 0, sd = 0.7)
    ri_sleep <- rnorm(n_id, mean = 0, sd = 0.6)

    panels <- vector("list", n_id)

    for (i in seq_len(n_id)) {
        time_i <- if (varying_n_time) sample((n_time - 5):(n_time + 5), 1) else n_time
        time_i <- max(8, time_i)

        if (irregular) {
            gaps <- c(1, sample(c(1, 1, 1, 2, 2, 3), time_i - 1, replace = TRUE))
            time <- cumsum(gaps)
        } else {
            time <- seq_len(time_i)
        }

        weekend <- as.integer((time %% 7) %in% c(6, 0))

        dep <- numeric(time_i)
        sm <- numeric(time_i)
        anx <- numeric(time_i)
        stress <- numeric(time_i)
        sleep <- numeric(time_i)

        dep[1] <- rnorm(1, 0, 0.8)
        sm[1] <- rnorm(1, 0, 0.9)
        anx[1] <- rnorm(1, 0, 0.7)
        stress[1] <- rnorm(1, 0, 0.7)
        sleep[1] <- rnorm(1, 0, 0.4)

        if (time_i > 1) {
            for (tt in 2:time_i) {
                stress[tt] <- 0.55 * stress[tt - 1] + 0.18 * dep[tt - 1] + rnorm(1, 0, 0.75)
                sleep[tt] <- 0.65 * sleep[tt - 1] - 0.15 * stress[tt - 1] - 0.10 * sm[tt - 1] + rnorm(1, 0, 0.45)

                dep[tt] <- 0.55 * dep[tt - 1] +
                    0.12 * sm[tt - 1] +
                    0.18 * anx[tt - 1] +
                    0.20 * stress[tt] -
                    0.18 * sleep[tt] +
                    0.04 * traitStress[i] +
                    rnorm(1, 0, 0.7)

                sm[tt] <- 0.45 * sm[tt - 1] +
                    0.10 * dep[tt - 1] +
                    0.08 * anx[tt - 1] +
                    0.16 * weekend[tt] +
                    rnorm(1, 0, 0.85)

                anx[tt] <- 0.50 * anx[tt - 1] +
                    0.15 * dep[tt - 1] +
                    0.22 * stress[tt] -
                    0.14 * sleep[tt] +
                    rnorm(1, 0, 0.65)
            }
        }

        phq2 <- pmin(6, pmax(0, round(1.8 + ri_dep[i] + dep + 0.20 * anx + rnorm(time_i, 0, 0.5))))
        gad2 <- pmin(6, pmax(0, round(1.7 + ri_anx[i] + anx + 0.15 * dep + rnorm(time_i, 0, 0.5))))
        socialMedia <- pmax(
            0,
            round(95 + ri_sm[i] + 16 * sm + 8 * stress + 12 * weekend + stats::rgamma(time_i, shape = 2, scale = 4))
        )
        stressDaily <- pmin(10, pmax(0, round(5 + traitStress[i] + 1.2 * stress + rnorm(time_i, 0, 0.7), 1)))
        sleepHours <- pmin(10, pmax(3, round(7 + ri_sleep[i] + sleep - 0.10 * stress + rnorm(time_i, 0, 0.25), 1)))

        panel <- data.frame(
            id = i,
            time = time,
            phq2 = phq2,
            socialMedia = socialMedia,
            age = age[i],
            traitStress = traitStress[i]
        )

        if (include_extra) {
            panel$gad2 <- gad2
            panel$stressDaily <- stressDaily
            panel$sleepHours <- sleepHours
            panel$weekend <- weekend
        }

        panels[[i]] <- panel
    }

    dat <- do.call(rbind, panels)
    rownames(dat) <- NULL

    if (missing_rate > 0) {
        miss_cols <- intersect(c("phq2", "socialMedia", "gad2", "stressDaily", "sleepHours"), names(dat))
        base_prob <- rep(missing_rate, nrow(dat))

        if ("stressDaily" %in% names(dat))
            base_prob <- pmin(0.45, base_prob + 0.02 * (dat$stressDaily > 8))

        for (col in miss_cols) {
            probs <- if (col %in% c("phq2", "gad2")) pmin(0.50, base_prob + 0.02) else base_prob
            miss_idx <- runif(nrow(dat)) < probs
            dat[miss_idx, col] <- NA
        }
    }

    dat
}

basic_equal <- simulate_dsem_data(
    n_id = 50,
    n_time = 30,
    include_extra = FALSE,
    irregular = FALSE,
    varying_n_time = FALSE,
    missing_rate = 0
)

extended_equal <- simulate_dsem_data(
    n_id = 70,
    n_time = 35,
    include_extra = TRUE,
    irregular = FALSE,
    varying_n_time = FALSE,
    missing_rate = 0
)

irregular_missing <- simulate_dsem_data(
    n_id = 60,
    n_time = 30,
    include_extra = TRUE,
    irregular = TRUE,
    varying_n_time = TRUE,
    missing_rate = 0.10
)

out_dir <- "dsem_test_data"
dir.create(out_dir, showWarnings = FALSE)

utils::write.csv(basic_equal, file.path(out_dir, "dsem_test_basic_equal.csv"), row.names = FALSE)
utils::write.csv(extended_equal, file.path(out_dir, "dsem_test_extended_equal.csv"), row.names = FALSE)
utils::write.csv(irregular_missing, file.path(out_dir, "dsem_test_irregular_missing.csv"), row.names = FALSE)

readme_lines <- c(
    "DSEM module test datasets",
    "",
    "1. dsem_test_basic_equal.csv",
    "   Use for the simplest module check.",
    "   id = id",
    "   time = time",
    "   vars = phq2, socialMedia",
    "",
    "2. dsem_test_extended_equal.csv",
    "   Use to test more than two dynamic variables plus covariates and time-varying predictors.",
    "   id = id",
    "   time = time",
    "   vars = phq2, socialMedia, gad2",
    "   covariates = age, traitStress",
    "   tvPredictors = stressDaily, sleepHours, weekend",
    "",
    "3. dsem_test_irregular_missing.csv",
    "   Use to test unequal intervals and missing data handling.",
    "   id = id",
    "   time = time",
    "   vars = phq2, socialMedia, gad2",
    "   covariates = age, traitStress",
    "   tvPredictors = stressDaily, sleepHours, weekend",
    "   allowUnequalIntervals = TRUE",
    "   maxInterval = 3",
    "   missingMethod = fiml"
)

writeLines(readme_lines, file.path(out_dir, "README.txt"))


simulate_mh_conspiracy_dsem <- function(
    n_id = 120,
    n_time = 30,
    irregular = FALSE,
    missing_rate = 0
) {
    age <- pmax(18, round(rnorm(n_id, mean = 30, sd = 9)))
    traitVulnerability <- pmin(10, pmax(0, round(rnorm(n_id, mean = 4.9, sd = 1.8), 1)))

    panels <- vector("list", n_id)

    for (i in seq_len(n_id)) {
        if (irregular) {
            gaps <- c(1, sample(c(1, 1, 1, 2, 2, 3), n_time - 1, replace = TRUE))
            time <- cumsum(gaps)
        } else {
            time <- seq_len(n_time)
        }

        weekend <- as.integer((time %% 7) %in% c(6, 0))

        dep_state <- numeric(n_time)
        anx_state <- numeric(n_time)
        par_state <- numeric(n_time)
        con_state <- numeric(n_time)
        stressDaily <- numeric(n_time)
        sleepHours <- numeric(n_time)

        ri_dep <- rnorm(1, 0, 0.55)
        ri_anx <- rnorm(1, 0, 0.55)
        ri_par <- rnorm(1, 0, 0.45)
        ri_con <- rnorm(1, 0, 0.45)

        dep_state[1] <- rnorm(1, 0, 0.60)
        anx_state[1] <- rnorm(1, 0, 0.60)
        par_state[1] <- rnorm(1, 0, 0.50)
        con_state[1] <- rnorm(1, 0, 0.50)
        stressDaily[1] <- pmin(10, pmax(0, round(5.5 + 0.8 * traitVulnerability[i] + rnorm(1, 0, 1.1), 1)))
        sleepHours[1] <- pmin(10, pmax(3.5, round(7.2 - 0.15 * stressDaily[1] + rnorm(1, 0, 0.6), 1)))

        if (n_time > 1) {
            for (tt in 2:n_time) {
                stressDaily[tt] <- pmin(
                    10,
                    pmax(
                        0,
                        round(
                            0.45 * stressDaily[tt - 1] +
                            4.0 +
                            0.30 * dep_state[tt - 1] +
                            0.35 * anx_state[tt - 1] +
                            0.20 * par_state[tt - 1] +
                            0.15 * traitVulnerability[i] +
                            rnorm(1, 0, 1.0),
                            1
                        )
                    )
                )

                sleepHours[tt] <- pmin(
                    10,
                    pmax(
                        3.5,
                        round(
                            0.55 * sleepHours[tt - 1] +
                            3.0 -
                            0.18 * stressDaily[tt] -
                            0.12 * dep_state[tt - 1] +
                            rnorm(1, 0, 0.5),
                            1
                        )
                    )
                )

                dep_state[tt] <- 0.52 * dep_state[tt - 1] +
                    0.12 * anx_state[tt - 1] +
                    0.08 * par_state[tt - 1] +
                    0.05 * con_state[tt - 1] +
                    0.10 * stressDaily[tt] -
                    0.12 * sleepHours[tt] +
                    0.08 * weekend[tt] +
                    rnorm(1, 0, 0.55)

                anx_state[tt] <- 0.50 * anx_state[tt - 1] +
                    0.14 * dep_state[tt - 1] +
                    0.10 * par_state[tt - 1] +
                    0.10 * stressDaily[tt] -
                    0.10 * sleepHours[tt] +
                    rnorm(1, 0, 0.55)

                par_state[tt] <- 0.48 * par_state[tt - 1] +
                    0.10 * dep_state[tt - 1] +
                    0.08 * anx_state[tt - 1] +
                    0.16 * con_state[tt - 1] +
                    0.06 * stressDaily[tt] +
                    rnorm(1, 0, 0.45)

                con_state[tt] <- 0.55 * con_state[tt - 1] +
                    0.12 * par_state[tt - 1] +
                    0.05 * dep_state[tt - 1] +
                    0.03 * anx_state[tt - 1] +
                    rnorm(1, 0, 0.42)
            }
        }

        phq_item1 <- pmin(3, pmax(0, round(0.8 + ri_dep + 0.55 * dep_state + 0.12 * anx_state + rnorm(n_time, 0, 0.55))))
        phq_item2 <- pmin(3, pmax(0, round(0.8 + ri_dep + 0.50 * dep_state + 0.10 * par_state + rnorm(n_time, 0, 0.55))))
        phq_total <- phq_item1 + phq_item2

        gad_item1 <- pmin(3, pmax(0, round(0.8 + ri_anx + 0.55 * anx_state + 0.10 * dep_state + rnorm(n_time, 0, 0.55))))
        gad_item2 <- pmin(3, pmax(0, round(0.8 + ri_anx + 0.50 * anx_state + 0.10 * par_state + rnorm(n_time, 0, 0.55))))
        gad_total <- gad_item1 + gad_item2

        paranoia_score <- pmin(5, pmax(1, round(2.4 + ri_par + 0.55 * par_state + 0.10 * dep_state + 0.08 * anx_state + rnorm(n_time, 0, 0.35), 2)))
        conspiracy_belief <- pmin(5, pmax(1, round(2.5 + ri_con + 0.60 * con_state + 0.18 * par_state + rnorm(n_time, 0, 0.35), 2)))

        panel <- data.frame(
            id = i,
            time = time,
            phq_item1 = phq_item1,
            phq_item2 = phq_item2,
            phq_total = phq_total,
            gad_item1 = gad_item1,
            gad_item2 = gad_item2,
            gad_total = gad_total,
            paranoia_score = paranoia_score,
            conspiracy_belief = conspiracy_belief,
            age = age[i],
            traitVulnerability = traitVulnerability[i],
            stressDaily = stressDaily,
            sleepHours = sleepHours,
            weekend = weekend
        )

        panels[[i]] <- panel
    }

    dat <- do.call(rbind, panels)
    rownames(dat) <- NULL

    if (missing_rate > 0) {
        miss_cols <- c(
            "phq_item1", "phq_item2", "phq_total",
            "gad_item1", "gad_item2", "gad_total",
            "paranoia_score", "conspiracy_belief",
            "stressDaily", "sleepHours"
        )

        base_prob <- rep(missing_rate, nrow(dat))
        base_prob <- pmin(0.40, base_prob + 0.02 * (dat$stressDaily > 8))

        for (col in miss_cols) {
            miss_idx <- runif(nrow(dat)) < base_prob
            dat[miss_idx, col] <- NA
        }
    }

    dat
}

mh_conspiracy_equal <- simulate_mh_conspiracy_dsem(
    n_id = 120,
    n_time = 30,
    irregular = FALSE,
    missing_rate = 0
)

mh_conspiracy_irregular <- simulate_mh_conspiracy_dsem(
    n_id = 90,
    n_time = 30,
    irregular = TRUE,
    missing_rate = 0.08
)

utils::write.csv(
    mh_conspiracy_equal,
    file.path(out_dir, "dsem_mental_health_conspiracy_long.csv"),
    row.names = FALSE
)

utils::write.csv(
    mh_conspiracy_irregular,
    file.path(out_dir, "dsem_mental_health_conspiracy_irregular_missing.csv"),
    row.names = FALSE
)

readme_lines_mh <- c(
    "",
    "4. dsem_mental_health_conspiracy_long.csv",
    "   DSEM-ready long-format file matching your mental health variables.",
    "   id = id",
    "   time = time",
    "   vars = phq_total, gad_total, paranoia_score, conspiracy_belief",
    "   covariates = age, traitVulnerability",
    "   tvPredictors = stressDaily, sleepHours, weekend",
    "   Note: phq_item1/phq_item2 and gad_item1/gad_item2 are included for reference,",
    "   but for a first DSEM test use the totals rather than totals plus items together.",
    "",
    "5. dsem_mental_health_conspiracy_irregular_missing.csv",
    "   Same construct set, but with irregular spacing and missing data.",
    "   id = id",
    "   time = time",
    "   vars = phq_total, gad_total, paranoia_score, conspiracy_belief",
    "   covariates = age, traitVulnerability",
    "   tvPredictors = stressDaily, sleepHours, weekend",
    "   allowUnequalIntervals = TRUE",
    "   maxInterval = 3",
    "   missingMethod = fiml"
)

write(readme_lines_mh, file.path(out_dir, "README.txt"), append = TRUE)
