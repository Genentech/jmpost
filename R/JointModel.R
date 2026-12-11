#' @include StanModule.R
#' @include generics.R
#' @include ParameterList.R
#' @include DataJoint.R
#' @include DataSurvival.R
#' @include DataLongitudinal.R
#' @include LongitudinalModel.R
#' @include SurvivalModel.R
#' @include Link.R
#' @include constants.R
NULL


#' Re-used documentation for `JointModel-Shared`
#'
#' @typed object: JointModel
#'   Joint model specification.
#' @typed x: JointModel
#'   Joint model specification.
#' @param ... Not Used.
#'
#' @name JointModel-Shared
#' @keywords internal
NULL

setClassUnion("LongitudinalModel_OR_NULL", c("LongitudinalModel", "NULL"))
setClassUnion("SurvivalModel_OR_NULL", c("SurvivalModel", "NULL"))
setClassUnion("PatientPriorModule_OR_NULL", c("StanModule", "NULL"))

# JointModel-class ----

#' Joint Model Object and Constructor Function
#'
#' @slot longitudinal ([`LongitudinalModel`] or `NULL`)\cr the longitudinal model.
#' @slot survival ([`SurvivalModel`] or `NULL`)\cr the survival model.
#' @slot link (`Link`)\cr the link.
#' @slot parameters (`ParameterList`)\cr the parameter declaration and prior specification.
#' @slot patient_effects (`character`)\cr names of subject-indexed parameters to
#'   integrate jointly for each patient.
#' @slot patient_prior (`StanModule` or `NULL`)\cr an optional module containing
#'   the conditional prior when it is not the entire source module's model
#'   block.
#'
#' @family JointModel
#' @export JointModel
#' @exportClass JointModel
.JointModel <- setClass(
    Class = "JointModel",
    slots = list(
        longitudinal = "LongitudinalModel_OR_NULL",
        survival = "SurvivalModel_OR_NULL",
        link = "Link",
        parameters = "ParameterList",
        patient_effects = "character",
        patient_prior = "PatientPriorModule_OR_NULL"
    )
)

#' @typed longitudinal: "`LongitudinalModel` or `NULL`"
#'   the longitudinal model.
#' @typed survival: "`SurvivalModel` or `NULL`"
#'   the survival model.
#' @typed link: Link
#'   the link.
#' @param patient_effects Names of subject-indexed parameters to integrate
#'   jointly for each patient. Each name must identify a non-constant parameter
#'   with size `"n_subjects"`. The default, `character()`, leaves patient-level
#'   integration disabled.
#' @param patient_prior Optional [`StanModule`] containing the conditional
#'   patient prior. By default, the source longitudinal module's entire `model`
#'   block is treated as that prior. If that block also contains other
#'   contributions, move the conditional prior into `patient_prior`; its model
#'   block is added once to the fitted model and used for patient integration.
#'   Prior statements generated from the selected parameter declarations are
#'   included as well. Keep the prior normalised and do not add a separate
#'   parameter-transform Jacobian; the unconstrained evaluator must apply
#'   Stan's declared transform Jacobian exactly once.
#' @rdname JointModel-class
#'
#' @returns A `JointModel` object.
#'
#' @examples
#' JointModel(LongitudinalGSF(), SurvivalWeibullPH(), linkDSLD())
JointModel <- function(
    longitudinal = NULL,
    survival = NULL,
    link = Link(),
    patient_effects = character(),
    patient_prior = NULL
) {
    assert_that(
        is.character(patient_effects),
        !anyNA(patient_effects),
        all(nzchar(patient_effects)),
        all(patient_effects == trimws(patient_effects)),
        !anyDuplicated(patient_effects),
        msg = "`patient_effects` must contain unique, non-empty parameter names"
    )
    assert_that(
        is.null(patient_prior) || is(patient_prior, "StanModule"),
        msg = "`patient_prior` must be a `StanModule` or `NULL`"
    )
    assert_that(
        length(patient_effects) > 0 || is.null(patient_prior),
        msg = "`patient_prior` can only be supplied with `patient_effects`"
    )

    link <- resolvePromise(Link(link), longitudinal)

    if (length(link) > 0) {
        longitudinal <- enableLink(longitudinal)
    }

    parameters <- Reduce(
        merge,
        list(
            getParameters(longitudinal),
            getParameters(survival),
            getParameters(link)
        )
    )

    if (length(patient_effects) > 0) {
        parameter_names <- vapply(
            parameters@parameters,
            \(parameter) parameter@name,
            character(1)
        )
        for (effect in patient_effects) {
            matching <- which(parameter_names == effect)
            assert_that(
                length(matching) == 1,
                msg = sprintf(
                    paste(
                        "`patient_effects` name '%s' must identify",
                        "exactly one parameter"
                    ),
                    effect
                )
            )
            parameter <- parameters@parameters[[matching]]
            assert_that(
                identical(parameter@size, "n_subjects"),
                msg = sprintf(
                    "Patient effect '%s' must have size \"n_subjects\"",
                    effect
                )
            )
            assert_that(
                !parameter@prior@.is_const,
                msg = sprintf(
                    "Patient effect '%s' cannot have a constant prior",
                    effect
                )
            )
        }
        assert_that(
            !is.null(longitudinal) || !is.null(patient_prior),
            msg = paste(
                "`patient_effects` requires a longitudinal model to provide",
                "its source model block, or an explicit `patient_prior`"
            )
        )
    }

    .JointModel(
        longitudinal = longitudinal,
        survival = survival,
        link = link,
        parameters = parameters,
        patient_effects = patient_effects,
        patient_prior = patient_prior
    )
}

#' Resolve the conditional patient prior for a joint model
#'
#' @param object A [`JointModel`] with patient effects enabled.
#'
#' @returns A [`StanModule`] containing the patient-prior model statements,
#'   including prior statements generated from the selected parameter
#'   declarations.
#' @keywords internal
patient_prior_module <- function(object) {
    if (length(object@patient_effects) == 0) {
        return(NULL)
    }

    model_code <- if (is.null(object@patient_prior)) {
        object@longitudinal@source_stan@model
    } else {
        object@patient_prior@model
    }
    parameter_names <- vapply(
        object@parameters@parameters,
        \(parameter) parameter@name,
        character(1)
    )
    effect_parameters <- object@parameters@parameters[
        match(object@patient_effects, parameter_names)
    ]
    parameter_priors <- lapply(effect_parameters, function(parameter) {
        as.StanModule.Parameter(parameter)@model
    })
    model_code <- c(model_code, unlist(parameter_priors, use.names = FALSE))

    StanModule(as_stan_file(model = model_code))
}

#' Generate a one-patient Stan program
#'
#' Reduces a composed joint model to the conditional target for one patient.
#' The declared patient effects remain parameters. By default all other sampled
#' parameters become data; `draw_arguments = TRUE` instead retains them as
#' unconstrained parameters following the patient effects. The composed
#' likelihood, transformed parameters and link functions are retained.
#'
#' @param object A [`JointModel`] with `patient_effects` enabled.
#' @param draw_arguments If `TRUE`, retain non-patient parameters as unconstrained
#'   parameters after the patient effects, allowing a compiled adapter to supply
#'   posterior draws without rebinding patient data.
#'
#' @returns A list containing the reduced [`StanModule`], the names of fixed
#'   parameters, and the selected patient effects.
#' @keywords internal
patient_stan_program <- function(object, draw_arguments = FALSE) {
    assert_that(
        length(object@patient_effects) > 0,
        msg = "Patient Stan program generation requires `patient_effects`"
    )
    assert_that(
        is.logical(draw_arguments) &&
            length(draw_arguments) == 1L &&
            !is.na(draw_arguments),
        msg = "`draw_arguments` must be a single non-missing logical value"
    )

    fitted <- add_missing_stan_blocks(as.list(as.StanModule(object)))
    declared_parameters <- trimws(
        unlist(strsplit(fitted$parameters, "\n", fixed = TRUE))
    )
    declared_parameters <- declared_parameters[
        nzchar(declared_parameters) &
            !startsWith(declared_parameters, "//")
    ]
    declaration_pattern <- "^.*\\b(\\w+)\\s*;\\s*(?://.*)?$"
    valid_declarations <- grepl(
        declaration_pattern,
        declared_parameters,
        perl = TRUE
    )
    assert_that(
        all(valid_declarations),
        msg = paste(
            "Cannot generate a patient Stan program from a parameter",
            "declaration that spans lines or has an unsupported form"
        )
    )
    declared_names <- sub(
        declaration_pattern,
        "\\1",
        declared_parameters,
        perl = TRUE
    )
    parameter_names <- vapply(
        object@parameters@parameters,
        \(parameter) parameter@name,
        character(1)
    )
    sampled_names <- parameter_names[!vapply(
        object@parameters@parameters,
        \(parameter) parameter@prior@.is_const,
        logical(1)
    )]
    assert_that(
        !anyDuplicated(declared_names) &&
            all(sampled_names %in% declared_names) &&
            all(object@patient_effects %in% declared_names),
        msg = paste(
            "Cannot generate a patient Stan program because the composed",
            "parameter declarations do not include the sampled parameters"
        )
    )
    selected <- match(object@patient_effects, declared_names)
    fixed <- setdiff(seq_along(declared_parameters), selected)
    selected_declarations <- declared_parameters[selected]
    fixed_declarations <- sub("//.*$", "", declared_parameters[fixed])
    fixed_declarations <- gsub(
        "<multiplier=[^>]+>",
        "",
        fixed_declarations
    )
    assert_that(
        !any(grepl("multiplier\\s*=", fixed_declarations)),
        msg = paste(
            "Cannot move an unsupported multiplier declaration",
            "into patient data"
        )
    )
    fixed_declarations <- paste0("    ", fixed_declarations)
    if (draw_arguments) {
        fixed_arguments <- sub("<[^>]+>", "", fixed_declarations)
        fitted$parameters <- c(selected_declarations, fixed_arguments)
    } else {
        fitted$data <- c(fitted$data, fixed_declarations)
        fitted$parameters <- selected_declarations
    }
    fitted$model <- c(
        patient_prior_module(object)@model,
        if (is.null(object@longitudinal) && is.null(object@survival)) {
            "target += 0;"
        } else if (is.null(object@longitudinal) || !is.null(object@survival)) {
            "target += log_lik[1];"
        } else {
            "target += sum(log_lik);"
        }
    )
    fitted$generated_quantities <- ""
    if (!is.null(object@survival)) {
        fitted$data <- sub(
            "int<lower=1> n_subject_event;",
            "int<lower=0> n_subject_event;",
            fitted$data,
            fixed = TRUE
        )
    }

    list(
        stan = StanModule(as_stan_file(
            functions = fitted$functions,
            data = fitted$data,
            transformed_data = fitted$transformed_data,
            parameters = fitted$parameters,
            transformed_parameters = fitted$transformed_parameters,
            model = fitted$model
        )),
        fixed_parameters = declared_names[fixed],
        patient_effects = object@patient_effects
    )
}

#' Slice Stan data to one patient
#'
#' Selects the survival and longitudinal observations for one subject,
#' remapping their indices to the one-patient model. Model extensions can
#' declare additional subject- or observation-indexed data with
#' [`patient_data_slices()`].
#'
#' @param object A [`JointModel`] describing the fitted model.
#' @param data A named Stan data list for the full fitted model.
#' @param subject_index A one-based index identifying the patient in `data`.
#'
#' @returns A named Stan data list for the selected patient. Original arm and
#'   study indices and their level counts are retained.
#' @keywords internal
patient_stan_data <- function(object, data, subject_index) {
    assert_that(
        is.list(data) &&
            length(data$n_subjects) == 1L &&
            length(subject_index) == 1L &&
            is.numeric(subject_index) &&
            is.finite(subject_index) &&
            subject_index == as.integer(subject_index) &&
            subject_index %in% seq_len(data$n_subjects),
        msg = "`subject_index` must identify a subject in the Stan data"
    )
    n_subjects <- data$n_subjects
    observation_rows <- integer()
    if ("subject_tumour_index" %in% names(data)) {
        observation_rows <- which(data$subject_tumour_index == subject_index)
    }
    assert_that(
        is.null(object@longitudinal) || length(observation_rows) > 0,
        msg = "The selected subject has no longitudinal observations"
    )
    patient <- data
    patient$n_subjects <- 1L
    for (field in c(
        "subject_study_index",
        "subject_arm_index",
        "event_times"
    )) {
        if (field %in% names(patient)) {
            patient[[field]] <- data[[field]][subject_index]
        }
    }
    if ("os_cov_design" %in% names(patient)) {
        patient$os_cov_design <- data$os_cov_design[
            subject_index,
            ,
            drop = FALSE
        ]
    }
    if ("subject_event_index" %in% names(patient)) {
        has_event <- subject_index %in% data$subject_event_index
        patient$subject_event_index <- if (has_event) 1L else integer()
        patient$n_subject_event <- as.integer(has_event)
    }
    if (length(observation_rows) > 0) {
        observed_rows <- data$subject_tumour_index_obs
        censored_rows <- data$subject_tumour_index_cens
        observed <- which(observed_rows %in% observation_rows)
        censored <- which(censored_rows %in% observation_rows)
        patient$n_tumour_all <- length(observation_rows)
        patient$n_tumour_obs <- length(observed)
        patient$n_tumour_cens <- length(censored)
        patient$tumour_value <- data$tumour_value[observation_rows]
        patient$tumour_time <- data$tumour_time[observation_rows]
        patient$subject_tumour_index <- rep(1L, length(observation_rows))
        patient$subject_tumour_index_obs <- match(
            observed_rows[observed],
            observation_rows
        )
        patient$subject_tumour_index_cens <- match(
            censored_rows[censored],
            observation_rows
        )
        for (group in c("all", "obs", "cens")) {
            count <- patient[[paste0("n_tumour_", group)]]
            suffix <- paste0("_mat_inds_", group, "_y")
            patient[[paste0("n", suffix)]] <- c(count, count, 2L)
            patient[[paste0("w", suffix)]] <- rep(1, count)
            patient[[paste0("v", suffix)]] <- seq_len(count)
            patient[[paste0("u", suffix)]] <- c(1L, count + 1L)
        }
    }

    components <- Filter(
        Negate(is.null),
        c(
            list(object@longitudinal, object@survival),
            object@link@components
        )
    )
    slice_declarations <- unlist(lapply(
        components,
        patient_data_slices,
        data = data
    ), use.names = TRUE)
    assert_that(
        length(slice_declarations) == 0L ||
            (
                is.character(slice_declarations) &&
                    !is.null(names(slice_declarations)) &&
                    all(nzchar(names(slice_declarations))) &&
                    all(slice_declarations %in% c("subject", "observation"))
            ),
        msg = paste(
            "`patient_data_slices()` must return a named character vector",
            "with values `\"subject\"` or `\"observation\"`"
        )
    )
    assert_that(
        !anyDuplicated(names(slice_declarations)),
        msg = "`patient_data_slices()` returned duplicate data field names"
    )
    for (field in names(slice_declarations)) {
        assert_that(
            field %in% names(data),
            msg = sprintf(
                "`patient_data_slices()` refers to missing Stan data '%s'",
                field
            )
        )
        index <- if (slice_declarations[[field]] == "subject") {
            subject_index
        } else {
            assert_that(
                "subject_tumour_index" %in% names(data),
                msg = sprintf(
                    paste(
                        "Stan data '%s' is observation-indexed but no",
                        "longitudinal data exist"
                    ),
                    field
                )
            )
            observation_rows
        }
        value <- data[[field]]
        if (is.matrix(value)) {
            assert_that(
                nrow(value) == if (slice_declarations[[field]] == "subject") {
                    n_subjects
                } else {
                    length(data$subject_tumour_index)
                },
                msg = sprintf(
                    "Stan data '%s' has an unexpected number of rows",
                    field
                )
            )
            patient[[field]] <- value[index, , drop = FALSE]
        } else {
            expected_length <- if (slice_declarations[[field]] == "subject") {
                n_subjects
            } else {
                length(data$subject_tumour_index)
            }
            assert_that(
                is.atomic(value) && length(value) == expected_length,
                msg = sprintf(
                    "Stan data '%s' must be a vector or matrix indexed by %s",
                    field,
                    slice_declarations[[field]]
                )
            )
            patient[[field]] <- value[index]
        }
    }
    patient
}


#' @export
#'
#' @returns A `StanModule` object containing the generated-quantities code.
enableGQ.JointModel <- function(object, ...) {
    merge(
        enableGQ(object@survival, ...),
        enableGQ(object@longitudinal, ...)
    )
}


#' `JointModel` -> `StanModule`
#'
#' Converts a [`JointModel`] object to a [`StanModule`] object
#'
#' @inheritParams JointModel-Shared
#' @family JointModel
#' @family as.StanModule
#' @export
#'
#' @returns A `StanModule` object.
as.StanModule.JointModel <- function(object, ...) {
    base_model <- read_stan("base/base.stan")

    longitudinal <- add_missing_stan_blocks(as.list(object@longitudinal))
    survival <- add_missing_stan_blocks(as.list(object@survival))
    link <- add_missing_stan_blocks(as.list(object@link))
    priors_module <- as.StanModule(object@parameters)
    if (!is.null(object@patient_prior)) {
        priors_module <- merge(priors_module, object@patient_prior)
    }
    priors <- add_missing_stan_blocks(as.list(priors_module))

    # Evaluate the same prior statements in generated quantities, including
    # hierarchical distributions and explicit Jacobian adjustments. The two
    # base likelihood increments are already represented by log_lik.
    prior_code <- paste(
        longitudinal$model,
        link$model,
        survival$model,
        priors$model,
        collapse = "\n"
    )
    prior_code <- gsub(
        "target\\s*\\+=\\s*sum\\((long_obvs_log_lik|os_subj_log_lik)\\);",
        "",
        prior_code
    )
    log_prior <- stan_prior_density(prior_code)

    stan_full <- decorated_render(
        .x = base_model,
        longitudinal = longitudinal,
        survival = survival,
        link = link,
        priors = priors,
        log_prior = log_prior,
        has_os_submodel = !is.null(object@survival),
        has_long_submodel = !is.null(object@longitudinal)
    )
    # Unresolved Jinja code within the longitudinal / Survival / Link
    # models won't be resolved by the above call to `decorated_render`.
    # Instead they it will just be inserted into the template asis. Thus
    # we run `decorated_render` again to resolve any lingering Jinja code
    # Main example being models that don't have any Jinja code but still
    # use the `decorated_render` constants `machine_double_eps`.
    stan_full <- decorated_render(.x = stan_full)

    merge(
        StanModule("base/functions.stan"),
        StanModule(stan_full)
    )
}


#' Render Stan Prior Density Accumulation
#'
#' Converts the continuous prior statements used by `jmpost` into explicit
#' log-density evaluations for the generated quantities block.
#'
#' @typed code: string
#'   Stan model-block contents containing only prior contributions. The caller
#'   must remove likelihood contributions before calling this function.
#'
#' @details
#' Sampling statements of the form `x ~ distribution(arguments);` become
#' `lprior += distribution_lpdf(x | arguments);`. Distributions with no
#' arguments, such as `std_normal()`, omit the vertical bar. Explicit
#' `target +=` statements are redirected to `lprior`, retaining adjustments
#' such as transformed-prior Jacobians. Line comments starting with `//` are
#' removed; surrounding braced control flow and local declarations are retained.
#'
#' The model block already evaluates these priors for sampling. Re-evaluating
#' them in generated quantities deliberately adds work once per saved draw to
#' keep the extra logging calculation out of HMC leapfrog and gradient
#' evaluations. The original sampling statements also let Stan omit terms that
#' are constant with respect to the parameters. Computing `lprior` in
#' transformed parameters and adding it to `target` would avoid the repeated
#' prior evaluation when saving draws, but would evaluate the full logged
#' density at every leapfrog step. Likelihood outputs reuse the existing
#' likelihood evaluations and only add aggregation.
#'
#' For truncation with scalar bounds (`T[lower, upper]`, including either
#' one-sided form), the output subtracts the log normalising probability for
#' each element of `x`. Lower-only truncation uses the log complementary CDF,
#' upper-only truncation uses the log CDF, and two-sided truncation uses
#' `log_diff_exp()` of the two log CDFs. Distribution arguments are accessed
#' elementwise, broadcasting scalars and length-one vectors. The loop is guarded
#' so that an empty vector contributes zero. Parameter-dependent normalisation,
#' such as that of a bounded horseshoe prior, is therefore retained.
#'
#' This helper handles the well-formed continuous prior syntax emitted by the
#' package templates, rather than arbitrary Stan programs. Sampling statements
#' must end in semicolons; control-flow bodies must be braced. Block comments,
#' discrete distributions and brace-delimited array literals are unsupported.
#' The caller must declare and initialise `lprior` and include the
#' `prior_density_size()` and `prior_density_element()` overloads from
#' `base/functions.stan` when truncation is present. The original model code is
#' not modified by this conversion.
#'
#' @returns A length-one character vector containing Stan statements that
#'   accumulate the joint log prior in `lprior`.
#' @seealso [stan_density_arguments()]
#' @keywords internal
stan_prior_density <- function(code) {
    code <- gsub("//[^\n]*", "", code)
    code <- stringr::str_replace_all(
        code,
        paste0(
            "([^;{}]+?)\\s*~\\s*([a-zA-Z][a-zA-Z0-9_]*)",
            "\\s*\\(([^;]*)\\)\\s*(?:T\\s*\\[[^;]*\\])?\\s*;"
        ),
        function(statement) {
            parts <- stringr::str_match(
                statement,
                paste0(
                    "(?s)^(.*?)\\s*~\\s*([a-zA-Z][a-zA-Z0-9_]*)",
                    "\\s*\\((.*?)\\)\\s*(?:T\\s*\\[([^;]*)\\])?\\s*;$"
                )
            )
            arguments <- trimws(parts[, 4])
            vapply(
                seq_len(nrow(parts)),
                function(i) {
                    value <- trimws(parts[i, 2])
                    distribution <- parts[i, 3]
                    args <- arguments[i]
                    density <- paste0(
                        "\n    lprior += ",
                        distribution,
                        "_lpdf(",
                        value,
                        if (nzchar(args)) paste0(" | ", args) else "",
                        ");"
                    )
                    if (is.na(parts[i, 5])) {
                        return(density)
                    }

                    bounds <- trimws(strsplit(parts[i, 5], ",", fixed = TRUE)[[
                        1
                    ]])
                    # strsplit drops a trailing empty upper bound.
                    lower <- bounds[1]
                    upper <- if (length(bounds) == 2) bounds[2] else ""
                    scalar_args <- vapply(
                        stan_density_arguments(args),
                        function(x) {
                            paste0("prior_density_element(", x, ", prior_j)")
                        },
                        character(1)
                    )
                    scalar_args <- if (length(scalar_args)) {
                        paste0(" | ", paste(scalar_args, collapse = ", "))
                    } else {
                        ""
                    }
                    cdf <- function(bound, suffix) {
                        paste0(
                            distribution,
                            suffix,
                            "(",
                            bound,
                            scalar_args,
                            ")"
                        )
                    }
                    normalisation <- if (!nzchar(lower)) {
                        cdf(upper, "_lcdf")
                    } else if (!nzchar(upper)) {
                        cdf(lower, "_lccdf")
                    } else {
                        paste0(
                            "log_diff_exp(",
                            cdf(upper, "_lcdf"),
                            ", ",
                            cdf(lower, "_lcdf"),
                            ")"
                        )
                    }
                    paste0(
                        density,
                        "\n    if (prior_density_size(",
                        value,
                        ") > 0) {",
                        "\n        for (prior_j in 1:prior_density_size(",
                        value,
                        ")) {\n            lprior -= ",
                        normalisation,
                        ";",
                        "\n        }\n    }"
                    )
                },
                character(1)
            )
        }
    )
    gsub("target\\s*\\+=", "lprior +=", code)
}


#' Split a Stan Density Argument List
#'
#' Splits a comma-separated Stan argument list at its outermost level, retaining
#' commas inside nested function calls and indexing expressions.
#'
#' @typed code: string
#'   Contents of a Stan function's argument list, without its enclosing
#'   parentheses. Empty or whitespace-only input is allowed.
#'
#' @details
#' Leading and trailing whitespace is removed from each argument; internal
#' whitespace, argument order and repeated arguments are preserved. Nesting is
#' determined by parentheses and square brackets, including multidimensional
#' indexes. The input is assumed to contain well-formed expressions with
#' balanced delimiters. String literals, comments and brace-delimited array
#' literals are not parsed.
#'
#' @returns A character vector with one element per argument, or `character(0)`
#'   for an empty or whitespace-only argument list.
#' @seealso [stan_prior_density()]
#' @keywords internal
stan_density_arguments <- function(code) {
    if (!nzchar(trimws(code))) {
        return(character())
    }
    characters <- strsplit(code, "", fixed = TRUE)[[1]]
    depth <- cumsum(
        as.integer(characters %in% c("(", "[")) -
            as.integer(characters %in% c(")", "]"))
    )
    separators <- which(characters == "," & depth == 0)
    starts <- c(1, separators + 1)
    ends <- c(separators - 1, length(characters))
    trimws(substring(code, starts, ends))
}


#' `JointModel` -> `character`
#'
#' Renders a [`JointModel`] object to a stan program
#'
#' @inheritParams JointModel-Shared
#' @family JointModel
#' @export
#'
#' @returns A character vector.
as.character.JointModel <- function(x, ...) {
    as.character(as.StanModule(x))
}


# write_stan-JointModel ----

#' @rdname write_stan
#' @export
write_stan.JointModel <- function(object, destination, ...) {
    if (is_connection(destination)) {
        return(writeLines(as.character(object), con = destination))
    }
    fi <- file(destination, open = "w")
    writeLines(as.character(object), con = fi)
    close(fi)
    invisible()
}


# compileStanModel-JointModel ----

#' @rdname compileStanModel
#' @export
compileStanModel.JointModel <- function(object) {
    object |>
        as.StanModule() |>
        compileStanModel() |>
        invisible()
}


# sampleStanModel-JointModel ----

#' @rdname sampleStanModel
#'
#' @typed data: "`DataJoint` or `list`"
#'   input data.
#' @export
sampleStanModel.JointModel <- function(object, data, ...) {
    assert_class(data, "DataJoint")

    if (!is.null(object@survival)) {
        assert_that(
            !is.null(data@survival),
            msg = "`DataSurvival` can't be missing if a `SurvivalModel` has been specified"
        )
    }
    if (!is.null(object@longitudinal)) {
        assert_that(
            !is.null(data@longitudinal),
            msg = "`DataLongitudinal` can't be missing if a `LongitudinalModel` has been specified"
        )
    }

    args <- list(...)

    args[["data"]] <- append(
        as_stan_list(data, object),
        as_stan_list(object@parameters)
    )

    args[["chains"]] <- if ("chains" %in% names(args)) {
        args[["chains"]]
    } else {
        # Magic constant from R/constants.R
        CMDSTAN_DEFAULT_CHAINS
    }

    initial_values <- if ("init" %in% names(args)) {
        args[["init"]]
    } else {
        initialValues(object, n_chains = args[["chains"]])
    }

    args[["init"]] <- ensure_initial_values(
        initial_values,
        args[["data"]],
        object@parameters
    )

    model <- compileStanModel(object)

    results <- do.call(
        model$sample,
        args
    )

    .JointModelSamples(
        model = object,
        data = data,
        results = results
    )
}


#' Ensure that initial values are correctly specified
#'
#' @typed initial_values: list
#'   A list of lists containing the initial values
#'   must be 1 list per desired chain. All elements should have identical names
#' @typed data: list
#'   specifies the size to expand each of our initial values to be.
#'   That is elements of size 1 in `initial_values` will be expanded to be the same
#'   size as the corresponding element in `data` by broadcasting the value.
#' @typed parameters: ParameterList
#'   the parameters object
#'
#' @details
#' This function is mostly a thin wrapper around `expand_initial_values` to
#' enable easier unit testing.
#'
#' @keywords internal
#'
#' @returns A list of initial values, one element per chain.
ensure_initial_values <- function(initial_values, data, parameters) {
    if (is.function(initial_values)) {
        return(initial_values)
    }

    assert_class(data, "list")
    assert_class(parameters, "ParameterList")
    assert_class(initial_values, "list")

    values_sizes <- size(parameters)
    values_sizes_complete <- replace_with_lookup(
        values_sizes,
        data
    )
    lapply(
        initial_values,
        expand_initial_values,
        sizes = values_sizes_complete
    )
}


#' @rdname initialValues
#' @export
initialValues.JointModel <- function(object, n_chains, ...) {
    initialValues(object@parameters, n_chains)
}


pad_with_white_space <- function(x, pad = 4) {
    padding <- paste0(rep(" ", each = pad), collapse = "")
    x_sep <- x |>
        strsplit(split = "\n") |>
        unlist()
    x_padded <- paste(padding, x_sep) |>
        paste(collapse = "\n")
    return(x_padded)
}


#' @rdname show-object
#' @export
setMethod(
    f = "show",
    signature = "JointModel",
    definition = function(object) {
        survival_string <- if (is.null(object@survival)) {
            "\n     Not Specified\n"
        } else {
            as_print_string(object@survival) |> pad_with_white_space()
        }

        longitudinal_string <- if (is.null(object@longitudinal)) {
            "\n     Not Specified\n"
        } else {
            as_print_string(object@longitudinal) |> pad_with_white_space()
        }

        link_string <- as_print_string(object@link) |> pad_with_white_space()

        string <- "\nA Joint Model with:\n\n  Survival:%s\n  Longitudinal:%s\n  Link:%s\n"
        cat(sprintf(
            string,
            survival_string,
            longitudinal_string,
            link_string
        ))
    }
)


#' @rdname getRandomEffectsNames
#' @export
getRandomEffectsNames.JointModel <- function(object, ...) {
    if (is.null(object@longitudinal)) {
        return(NULL)
    }
    getRandomEffectsNames(object@longitudinal)
}
