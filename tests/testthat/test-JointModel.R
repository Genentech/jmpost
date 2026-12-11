test_that("JointModel smoke tests", {
    jm <- JointModel(
        longitudinal = LongitudinalRandomSlope(),
        survival = SurvivalWeibullPH(),
        link = linkDSLD()
    )

    jm_char <- as.character(jm)
    expect_equal(length(jm_char), 1)
    expect_true(nchar(jm_char) > 3000)
})

test_that(
    "patient effects retain their source prior and parameter declaration",
    {
        source_stan <- StanModule("")
        longitudinal <- LongitudinalModel(
            stan = source_stan,
            scaled_variance = FALSE,
            parameters = ParameterList(
                Parameter(prior_normal(0, 1), "patient_effect", "n_subjects")
            )
        )
        model <- JointModel(
            longitudinal = longitudinal,
            patient_effects = "patient_effect"
        )

        expect_equal(longitudinal@source_stan@model, source_stan@model)
        expect_match(
            paste(patient_prior_module(model)@model, collapse = "\n"),
            "patient_effect ~ normal\\("
        )
        expect_match(
            paste(as.StanModule(model)@model, collapse = "\n"),
            "patient_effect ~ normal\\("
        )
    }
)

test_that(
    "explicit patient priors are fitted once and replace the source prior",
    {
        longitudinal <- LongitudinalModel(
            stan = StanModule("model {\n    target += 0;\n}"),
            scaled_variance = FALSE,
            parameters = ParameterList(
                Parameter(
                    prior_init_only(prior_normal(0, 1)),
                    "patient_effect",
                    "n_subjects"
                )
            )
        )
        patient_prior <- StanModule(
            "model {\n    patient_effect ~ normal(0, 1);\n}"
        )
        model <- JointModel(
            longitudinal = longitudinal,
            patient_effects = "patient_effect",
            patient_prior = patient_prior
        )
        fitted_model <- as.StanModule(model)
        fitted_model_code <- paste(fitted_model@model, collapse = "\n")
        integration_prior <- paste(
            patient_prior_module(model)@model,
            collapse = "\n"
        )

        expect_stan_syntax(fitted_model)
        expect_equal(
            stringr::str_count(fitted_model_code, fixed("target += 0;")),
            1L
        )
        expect_equal(
            stringr::str_count(
                fitted_model_code,
                fixed("patient_effect ~ normal(0, 1);")
            ),
            1L
        )
        expect_false(grepl("target += 0;", integration_prior, fixed = TRUE))
        expect_match(integration_prior, "patient_effect ~ normal\\(0, 1\\);")
    }
)

test_that("patient effects must name subject-indexed parameters", {
    parameters <- ParameterList(
        Parameter(prior_normal(0, 1), "patient_effect", "n_subjects"),
        Parameter(prior_normal(0, 1), "population_effect", "n_arms")
    )
    longitudinal <- LongitudinalModel(
        parameters = parameters,
        scaled_variance = FALSE
    )

    expect_error(
        JointModel(longitudinal, patient_effects = "unknown_effect"),
        "must identify exactly one parameter"
    )
    expect_error(
        JointModel(longitudinal, patient_effects = "population_effect"),
        "must have size"
    )
    expect_error(
        JointModel(longitudinal, patient_effects = c(
            "patient_effect",
            "patient_effect"
        )),
        "unique"
    )
})


test_that("horseshoe coefficients compose in joint and single-component models", {
    longitudinal <- LongitudinalSteinFojoCov(
        mu_s_coefficients_prior = prior_horseshoe(),
        mu_g_coefficients_prior = prior_horseshoe()
    )
    survival <- SurvivalWeibullPH(beta = prior_horseshoe())
    models <- list(
        JointModel(longitudinal, survival, link = linkDSLD()),
        JointModel(longitudinal = longitudinal),
        JointModel(survival = survival)
    )

    for (model in models) {
        module <- as.StanModule(model)
        expect_true(any(grepl("<multiplier=", module@parameters, fixed = TRUE)))
        expect_stan_syntax(module)
    }
})


# Keep declaration snapshots focused on semantic Stan declarations, rather than
# churn from blank lines or source comments introduced by StanModule merging.
normalise_stan_declarations <- function(x) {
    x <- trimws(x)
    x <- x[nzchar(x)]
    x[!grepl("^//", x)]
}

# Snapshot only the assembled parameter declarations and constant-parameter
# declarations. This catches regressions in dynamic parameter insertion without
# snapshotting the full generated Stan program.
snapshot_joint_model_parameter_decl <- function(object) {
    stan <- as.StanModule(object)
    cat("parameters\n")
    cat(normalise_stan_declarations(stan@parameters), sep = "\n")

    const_declarations <- normalise_stan_declarations(
        stan@transformed_parameters
    )
    const_declarations <- const_declarations[grepl(
        "prior_const_",
        const_declarations,
        fixed = TRUE
    )]

    cat("\ntransformed parameter constants\n")
    if (length(const_declarations) == 0) {
        cat("<none>\n")
    } else {
        cat(const_declarations, sep = "\n")
    }
}


test_that("JointModel snapshots assembled parameter declarations", {
    expect_snapshot(
        snapshot_joint_model_parameter_decl(JointModel(
            longitudinal = LongitudinalRandomSlope(),
            survival = SurvivalWeibullPH(),
            link = linkDSLD()
        ))
    )

    expect_snapshot(
        snapshot_joint_model_parameter_decl(JointModel(
            longitudinal = LongitudinalGSF(centred = FALSE),
            survival = SurvivalWeibullPH(),
            link = Link(linkTTG(), linkDSLD(), linkGrowth())
        ))
    )

    expect_snapshot(
        snapshot_joint_model_parameter_decl(JointModel(
            survival = SurvivalExponential(lambda = prior_const(0.5))
        ))
    )
})


test_that("JointModel print method works as expected", {
    expect_snapshot({
        x <- JointModel(
            longitudinal = LongitudinalRandomSlope(),
            survival = SurvivalWeibullPH(),
            link = linkDSLD()
        )
        print(x)
    })

    expect_snapshot({
        x <- JointModel(
            longitudinal = LongitudinalRandomSlope(),
            survival = SurvivalWeibullPH(),
            link = Link(
                linkDSLD(),
                linkIdentity()
            )
        )
        print(x)
    })

    expect_snapshot({
        x <- JointModel(
            survival = SurvivalWeibullPH()
        )
        print(x)
    })

    expect_snapshot({
        x <- JointModel(
            longitudinal = LongitudinalGSF()
        )
        print(x)
    })

    expect_snapshot({
        x <- JointModel(
            longitudinal = LongitudinalRandomSlope(),
            survival = SurvivalWeibullPH(),
            link = Link()
        )
        print(x)
    })
})


test_that("Log_Lik variables are produced correctly", {
    x <- JointModel(
        longitudinal = LongitudinalRandomSlope(),
        survival = SurvivalWeibullPH()
    )
    stan_code <- as.character(x)
    expect_true(grepl("target \\+= sum\\(long_obvs_log_lik\\)", stan_code))
    expect_true(grepl("target \\+= sum\\(os_subj_log_lik\\)", stan_code))
    expect_true(grepl(
        "vector[n_subjects] log_lik = os_subj_log_lik + long_subj_log_lik;",
        stan_code,
        fixed = TRUE
    ))
    expect_false(grepl("log_lik = long_obvs_log_lik", stan_code))
    expect_false(grepl("log_lik = os_subj_log_lik;", stan_code, fixed = TRUE))

    x <- JointModel(
        longitudinal = LongitudinalRandomSlope()
    )
    stan_code <- as.character(x)
    expect_true(grepl("target \\+= sum\\(long_obvs_log_lik\\)", stan_code))
    expect_false(grepl("target \\+= sum\\(os_subj_log_lik\\)", stan_code))
    expect_true(grepl(
        "vector[n_tumour_all] log_lik = long_obvs_log_lik;",
        stan_code,
        fixed = TRUE
    ))
    expect_false(grepl("log_lik = os_subj_log_lik", stan_code))

    x <- JointModel(
        survival = SurvivalWeibullPH()
    )
    stan_code <- as.character(x)
    expect_false(grepl("target \\+=sum\\(long_obvs_log_lik\\)", stan_code))
    expect_true(grepl("target \\+= sum\\(os_subj_log_lik\\)", stan_code))
    expect_false(grepl("log_lik = long_obvs_log_lik", stan_code))
    expect_true(grepl("log_lik = os_subj_log_lik", stan_code))
})

test_that("longitudinal-only likelihood is recorded per observation", {
    skip_if_not(is_full_test())

    subject <- data.frame(subject = c("S1", "S2"), arm = "A", study = "X")
    longitudinal <- data.frame(
        subject = c("S2", "S1", "S1", "S2", "S1"),
        time = c(0, 0, 1, 1, 2),
        y = c(2, 1.7, 2.1, 2.2, 2.3)
    )
    data <- DataJoint(
        DataSubject(subject, "subject", "arm", "study"),
        longitudinal = DataLongitudinal(longitudinal, y ~ time, threshold = 1.8)
    )
    model <- JointModel(longitudinal = LongitudinalRandomSlope())
    samples <- run_quietly(sampleStanModel(
        model,
        data = data,
        seed = 3519,
        chains = 1,
        iter_warmup = 50,
        iter_sampling = 50,
        refresh = 0
    ))
    fit <- cmdstanr::as.CmdStanMCMC(samples)
    likelihood <- fit$draws("log_lik", format = "draws_matrix")
    observation_likelihood <- fit$draws(
        "long_obvs_log_lik",
        format = "draws_matrix"
    )
    expect_equal(ncol(likelihood), nrow(longitudinal))
    expect_equal(as.numeric(likelihood), as.numeric(observation_likelihood))
})


test_that("built-in models render separate prior and likelihood densities", {
    longitudinal <- list(
        LongitudinalRandomSlope(),
        LongitudinalRandomSlopeCov(),
        LongitudinalGSF(),
        LongitudinalGSF(centred = TRUE),
        LongitudinalGSFCov(),
        LongitudinalSteinFojo(),
        LongitudinalSteinFojoCov(),
        LongitudinalClaretBruno(),
        LongitudinalClaretBrunoCov()
    )
    models <- c(
        lapply(longitudinal, function(x) {
            JointModel(x, SurvivalWeibullPH(), linkDSLD())
        }),
        list(
            JointModel(longitudinal = LongitudinalRandomSlope()),
            JointModel(survival = SurvivalExponential()),
            JointModel(survival = SurvivalGamma()),
            JointModel(survival = SurvivalLogLogistic()),
            JointModel(survival = SurvivalWeibullPH(beta = prior_horseshoe())),
            JointModel(
                survival = SurvivalExponential(
                    lambda = prior_const(0.5),
                    beta = prior_flat()
                )
            ),
            JointModel(
                longitudinal = LongitudinalRandomSlope(
                    sigma = prior_normal(
                        2,
                        1,
                        transform = prior_transform_square()
                    )
                )
            )
        )
    )
    for (model in models) {
        module <- as.StanModule(model)
        generated <- paste(module@generated_quantities, collapse = "\n")
        expect_match(generated, "real lprior = 0;", fixed = TRUE)
        expect_false(grepl("target|~", generated))
        expect_false(grepl("lprior += sum(", generated, fixed = TRUE))
        expect_stan_syntax(model)
    }
})
