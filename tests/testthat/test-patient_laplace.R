test_that("patient Laplace cache keys include code and toolchain", {
    key <- patient_laplace_cache_key(
        "stan code",
        "adapter source",
        list(compiler = "clang")
    )

    expect_identical(
        key,
        patient_laplace_cache_key(
            "stan code",
            "adapter source",
            list(compiler = "clang")
        )
    )
    expect_false(identical(
        key,
        patient_laplace_cache_key(
            "changed Stan code",
            "adapter source",
            list(compiler = "clang")
        )
    ))
    expect_false(identical(
        key,
        patient_laplace_cache_key(
            "stan code",
            "adapter source",
            list(compiler = "different")
        )
    ))
})

test_that("patient Laplace evaluation batches draws with one data binding", {
    cache_dir <- tempfile("patient-laplace-")
    dir.create(cache_dir)
    on.exit(unlink(cache_dir, recursive = TRUE))
    received <- new.env(parent = emptyenv())
    compiled <- structure(
        list(
            kernel = function(
                data_file,
                population,
                sampled,
                patient_id,
                draw_ids,
                stationarity_tolerance,
                ad_hessian
            ) {
                received$data <- jsonlite::fromJSON(data_file)
                received$population <- population
                received$sampled <- sampled
                received$patient_id <- patient_id
                received$draw_ids <- draw_ids
                received$stationarity_tolerance <- stationarity_tolerance
                received$ad_hessian <- ad_hessian
                matrix(0, nrow = ncol(sampled), ncol = 3)
            },
            inputs = list(n_subjects = list(type = "int", dimensions = 0)),
            cache_dir = cache_dir
        ),
        class = "PatientLaplaceAdapter"
    )
    population <- matrix(c(0.1, 0.2), nrow = 1)
    sampled <- matrix(c(-0.5, 0.5), nrow = 1)

    result <- evaluatePatientLaplace(
        compiled,
        list(n_subjects = 2L, extension_value = 10),
        population,
        sampled,
        patient_id = "subject-2",
        draw_ids = c("chain-1-iteration-3", "chain-2-iteration-3")
    )

    expect_equal(as.integer(received$data$n_subjects), 2L)
    expect_equal(dim(received$population), c(1L, 2L))
    expect_equal(received$sampled, sampled)
    expect_identical(received$patient_id, "subject-2")
    expect_identical(
        received$draw_ids,
        c("chain-1-iteration-3", "chain-2-iteration-3")
    )
    expect_equal(dim(result), c(2L, 3L))
    expect_equal(colnames(result), c(
        "marginal_log_lik",
        "sampled_conditional_target",
        "max_abs_mode_gradient"
    ))
})
