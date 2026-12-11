test_that("patient Stan programs retain the composed likelihood and links", {
    model <- JointModel(
        longitudinal = LongitudinalRandomSlope(),
        survival = SurvivalWeibullPH(),
        link = linkDSLD(),
        patient_effects = "lm_rs_ind_rnd_slope"
    )
    program <- patient_stan_program(model)
    code <- as.character(program$stan)

    expect_stan_syntax(program$stan)
    expect_equal(program$patient_effects, "lm_rs_ind_rnd_slope")
    expect_true("lm_rs_slope_mu" %in% program$fixed_parameters)
    expect_false("lm_rs_ind_rnd_slope" %in% program$fixed_parameters)
    expect_match(code, "target += log_lik[1];", fixed = TRUE)
    expect_match(code, "link_contribution")
    expect_match(code, "int<lower=0> n_subject_event;")
})

test_that("patient programs retain extra prior parameters as fixed data", {
    model <- JointModel(
        longitudinal = LongitudinalRandomSlope(
            slope_mu = prior_horseshoe()
        ),
        patient_effects = "lm_rs_ind_rnd_slope"
    )
    program <- patient_stan_program(model)

    expect_stan_syntax(program$stan)
    expect_true("prior_local_lm_rs_slope_mu" %in% program$fixed_parameters)
    expect_true("prior_global_lm_rs_slope_mu" %in% program$fixed_parameters)
    expect_match(
        paste(program$stan@model, collapse = "\n"),
        "target += sum(log_lik);",
        fixed = TRUE
    )
})

test_that("patient programs accept population draws as fixed arguments", {
    model <- JointModel(
        longitudinal = LongitudinalRandomSlope(),
        patient_effects = "lm_rs_ind_rnd_slope"
    )
    program <- patient_stan_program(model, draw_arguments = TRUE)
    blocks <- as.list(program$stan)

    expect_stan_syntax(program$stan)
    expect_equal(program$patient_effects, "lm_rs_ind_rnd_slope")
    expect_match(
        paste(blocks$parameters, collapse = "\n"),
        "lm_rs_slope_mu",
        fixed = TRUE
    )
    expect_false(
        grepl(
            " lm_rs_slope_mu;",
            paste(blocks$data, collapse = "\n"),
            fixed = TRUE
        )
    )
    expect_lt(
        regexpr(
            "lm_rs_ind_rnd_slope",
            paste(blocks$parameters, collapse = "\n"),
            fixed = TRUE
        ),
        regexpr(
            "lm_rs_slope_mu",
            paste(blocks$parameters, collapse = "\n"),
            fixed = TRUE
        )
    )
})

test_that("patient programs preserve centred effect declarations", {
    effects <- c(
        "lm_gsf_psi_bsld",
        "lm_gsf_psi_ks",
        "lm_gsf_psi_kg",
        "lm_gsf_psi_phi_logit"
    )
    model <- JointModel(
        longitudinal = LongitudinalGSF(centred = TRUE),
        patient_effects = effects
    )
    program <- patient_stan_program(model)

    expect_stan_syntax(program$stan)
    expect_equal(program$patient_effects, effects)
    expect_match(
        paste(program$stan@parameters, collapse = "\n"),
        "vector<lower=0>[n_subjects] lm_gsf_psi_bsld;",
        fixed = TRUE
    )
})

test_that("patient programs use an explicit conditional-prior module", {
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
    model <- JointModel(
        longitudinal = longitudinal,
        patient_effects = "patient_effect",
        patient_prior = StanModule(
            "model {\n    patient_effect ~ normal(0, 1);\n}"
        )
    )
    program <- patient_stan_program(model)
    model_code <- paste(program$stan@model, collapse = "\n")

    expect_stan_syntax(program$stan)
    expect_match(model_code, "patient_effect ~ normal(0, 1);", fixed = TRUE)
    expect_false(grepl("target += 0;", model_code, fixed = TRUE))
})

test_that("patient Stan data preserve original levels and slice extensions", {
    subject <- DataSubject(
        data.frame(
            id = c("S1", "S2"),
            arm = c("A", "B"),
            study = c("X", "Y")
        ),
        "id",
        "arm",
        "study"
    )
    survival <- DataSurvival(
        data.frame(
            id = c("S1", "S2"),
            time = c(5, 8),
            event = c(1, 0)
        ),
        survival::Surv(time, event) ~ 1
    )
    longitudinal <- DataLongitudinal(
        data.frame(
            id = c("S1", "S1", "S2"),
            time = c(0, 1, 0),
            value = c(2, 3, 4)
        ),
        value ~ time
    )
    data <- DataJoint(
        subject,
        survival = survival,
        longitudinal = longitudinal
    )
    model <- JointModel(
        longitudinal = LongitudinalModel(
            scaled_variance = FALSE,
            parameters = ParameterList(
                Parameter(
                    prior_normal(0, 1),
                    "patient_effect",
                    "n_subjects"
                )
            )
        ),
        patient_effects = "patient_effect"
    )
    stan_data <- as_stan_list(data, model)
    stan_data$lm_extension_design <- matrix(
        c(10, 20, 30, 40),
        nrow = 2,
        dimnames = list(NULL, c("x", "z"))
    )

    patient <- patient_stan_data(model, stan_data, 2L)

    expect_equal(patient$n_subjects, 1L)
    expect_equal(patient$subject_arm_index, stan_data$subject_arm_index[2])
    expect_equal(patient$subject_study_index, stan_data$subject_study_index[2])
    expect_equal(patient$subject_event_index, integer())
    expect_equal(patient$n_subject_event, 0L)
    expect_equal(patient$subject_tumour_index, 1L)
    expect_equal(patient$tumour_value, stan_data$tumour_value[3])
    expect_equal(
        patient$lm_extension_design,
        stan_data$lm_extension_design[2, , drop = FALSE]
    )
})
