set.seed(20260330)

n_id <- 50
n_time <- 30

id <- rep(seq_len(n_id), each = n_time)
time <- rep(seq_len(n_time), times = n_id)

ri_sm <- rnorm(n_id, mean = 90, sd = 25)
ri_phq <- rnorm(n_id, mean = 2.0, sd = 0.9)

phq2 <- numeric(length(id))
socialMedia <- numeric(length(id))

for (i in seq_len(n_id)) {
    idx <- ((i - 1) * n_time + 1):(i * n_time)
    w_phq <- numeric(n_time)
    w_sm <- numeric(n_time)

    w_phq[1] <- rnorm(1, 0, 0.7)
    w_sm[1] <- rnorm(1, 0, 0.8)

    if (n_time > 1) {
        for (tt in 2:n_time) {
            w_phq[tt] <- 0.55 * w_phq[tt - 1] + 0.12 * w_sm[tt - 1] + rnorm(1, 0, 0.7)
            w_sm[tt] <- 0.48 * w_sm[tt - 1] + 0.08 * w_phq[tt - 1] + rnorm(1, 0, 0.8)
        }
    }

    phq_raw <- pmin(6, pmax(0, round(ri_phq[i] + 1.4 * w_phq + rnorm(n_time, 0, 0.5))))
    sm_raw <- pmax(0, round(ri_sm[i] + 18 * w_sm + rgamma(n_time, shape = 2, scale = 6)))

    phq2[idx] <- phq_raw
    socialMedia[idx] <- sm_raw
}

example_data <- data.frame(
    id = id,
    time = time,
    phq2 = phq2,
    socialMedia = socialMedia
)

dir.create("inst/extdata", recursive = TRUE, showWarnings = FALSE)
utils::write.csv(example_data, "inst/extdata/dsem_sample_long.csv", row.names = FALSE)
