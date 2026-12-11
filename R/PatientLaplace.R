.patient_laplace_cache <- new.env(parent = emptyenv())

#' Identify the toolchain for a patient Laplace adapter
#'
#' @returns A list of CmdStan, R, compiler and package versions/settings used
#'   to compile the adapter.
#' @keywords internal
patient_laplace_toolchain <- function() {
    r_executable <- file.path(R.home("bin"), "R")
    config_output <- system2(
        r_executable,
        c("CMD", "config", "--all"),
        stdout = TRUE,
        stderr = TRUE
    )
    config_lines <- grep(
        "^[[:alnum:]_]+[[:space:]]*=",
        config_output,
        value = TRUE
    )
    config_names <- sub(
        "^([[:alnum:]_]+)[[:space:]]*=.*$",
        "\\1",
        config_lines
    )
    config_values <- sub(
        "^[[:alnum:]_]+[[:space:]]*=[[:space:]]*",
        "",
        config_lines
    )
    config <- as.list(setNames(config_values, config_names))
    compiler_config <- unlist(
        config[intersect(
            c(
                "CXX14", "CXX14FLAGS", "CXX17", "CXX17FLAGS",
                "CXX20", "CXX20FLAGS", "CXX", "CXXFLAGS",
                "CPPFLAGS", "LDFLAGS"
            ),
            names(config)
        )],
        use.names = TRUE
    )
    compiler_setting <- config$CXX14
    if (is.null(compiler_setting) || !nzchar(compiler_setting)) {
        compiler_setting <- config$CXX17
    }
    if (is.null(compiler_setting) || !nzchar(compiler_setting)) {
        compiler_setting <- config$CXX
    }
    compiler_tokens <- if (is.null(compiler_setting)) {
        character()
    } else {
        strsplit(trimws(compiler_setting), "[[:space:]]+")[[1]]
    }
    compiler <- if (length(compiler_tokens) > 0L) {
        compiler_tokens[[1]]
    } else {
        ""
    }
    compiler_path <- Sys.which(compiler)
    compiler_version <- if (nzchar(compiler_path)) {
        system2(compiler_path, "--version", stdout = TRUE, stderr = TRUE)
    } else {
        character()
    }

    list(
        cmdstan_path = cmdstanr::cmdstan_path(),
        cmdstan_version = as.character(cmdstanr::cmdstan_version()),
        cmdstanr_version = as.character(utils::packageVersion("cmdstanr")),
        rcpp_version = as.character(utils::packageVersion("Rcpp")),
        r_version = as.character(getRversion()),
        platform = R.version$platform,
        compiler_version = compiler_version,
        compiler_config = compiler_config,
        compiler_environment = Sys.getenv(
            c(
                "CXX", "CXX14", "CXX14FLAGS", "PKG_CPPFLAGS",
                "PKG_CXXFLAGS", "MAKEFLAGS"
            ),
            unset = ""
        )
    )
}

#' Build a cache key for the compiled patient Laplace adapter
#'
#' @param stan_code The rendered one-patient Stan program.
#' @param adapter_source The C++ adapter source.
#' @param toolchain The toolchain fingerprint.
#'
#' @returns A SHA-256 cache key.
#' @keywords internal
patient_laplace_cache_key <- function(stan_code, adapter_source, toolchain) {
    digest::digest(
        list(
            stan_code = stan_code,
            adapter_source = adapter_source,
            adapter_version = 2L,
            toolchain = toolchain
        ),
        algo = "sha256"
    )
}

#' Compile a Stan Math patient Laplace adapter
#'
#' The generated Stan program is cached by its rendered code, adapter version
#' and compilation toolchain. Patient data can then be bound once while the
#' adapter evaluates multiple posterior draws.
#'
#' @param object A [`JointModel`] with `patient_effects` enabled.
#'
#' @returns A compiled internal patient Laplace adapter.
#' @keywords internal
compilePatientLaplace <- function(object) {
    if (!requireNamespace("cmdstanr", quietly = TRUE)) {
        stop("Compiling a patient adapter requires the `cmdstanr` package.")
    }
    if (!requireNamespace("jsonlite", quietly = TRUE)) {
        stop("Compiling a patient adapter requires the `jsonlite` package.")
    }
    if (!requireNamespace("Rcpp", quietly = TRUE)) {
        stop("Compiling a patient adapter requires the `Rcpp` package.")
    }

    program <- patient_stan_program(object, draw_arguments = TRUE)
    stan_code <- as.character(program$stan)
    adapter_path <- system.file(
        "cpp", "patient_laplace.cpp",
        package = "jmpost",
        mustWork = TRUE
    )
    adapter_source <- readLines(adapter_path, warn = FALSE)
    toolchain <- patient_laplace_toolchain()
    key <- patient_laplace_cache_key(
        stan_code,
        adapter_source,
        toolchain
    )
    if (exists(key, envir = .patient_laplace_cache, inherits = FALSE)) {
        return(get(key, envir = .patient_laplace_cache, inherits = FALSE))
    }

    cache_root <- getOption("jmpost.cache_dir", tempdir())
    cache_dir <- file.path(cache_root, "patient-laplace", key)
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    stan_path <- tempfile(fileext = ".stan")
    header_path <- tempfile(fileext = ".hpp")
    on.exit(unlink(c(stan_path, header_path)))
    writeLines(stan_code, stan_path)

    stanc <- file.path(toolchain$cmdstan_path, "bin", "stanc")
    stanc_output <- system2(
        stanc,
        c(
            "--name=patient",
            paste0("--o=", shQuote(header_path)),
            shQuote(stan_path)
        ),
        stdout = TRUE,
        stderr = TRUE
    )
    stanc_status <- attr(stanc_output, "status", exact = TRUE)
    if (!is.null(stanc_status) && stanc_status != 0L) {
        stop(
            paste(stanc_output, collapse = "\n"),
            call. = FALSE
        )
    }
    info_output <- system2(
        stanc,
        c("--info", shQuote(stan_path)),
        stdout = TRUE,
        stderr = TRUE
    )
    info_status <- attr(info_output, "status", exact = TRUE)
    if (!is.null(info_status) && info_status != 0L) {
        stop(
            paste(info_output, collapse = "\n"),
            call. = FALSE
        )
    }
    info <- jsonlite::fromJSON(
        paste(info_output, collapse = "\n"),
        simplifyVector = FALSE
    )
    inputs <- names(info$inputs)
    if (is.null(inputs)) {
        stop("CmdStan stanc did not report patient-model data inputs.")
    }

    code <- paste(c(
        "#include <stan/math/mix.hpp>",
        readLines(header_path, warn = FALSE),
        adapter_source,
        paste0("// cache key: ", key)
    ), collapse = "\n")
    env <- new.env(parent = globalenv())
    source_stan <- getFromNamespace("rcpp_source_stan", "cmdstanr")
    source_stan(
        code = code,
        env = env,
        cacheDir = file.path(cache_dir, "rcpp")
    )
    if (!is.function(env$stan_patient_laplace)) {
        stop("The compiled adapter did not expose its evaluation function.")
    }
    compiled <- structure(
        list(
            kernel = env$stan_patient_laplace,
            inputs = info$inputs,
            fixed_parameters = program$fixed_parameters,
            patient_effects = program$patient_effects,
            cache_key = key,
            cache_dir = cache_dir
        ),
        class = "PatientLaplaceAdapter"
    )
    assign(key, compiled, envir = .patient_laplace_cache)
    compiled
}

#' Evaluate patient Laplace integrals for a batch of posterior draws
#'
#' Patient data are written and parsed once per call. Population and patient
#' effect draws are passed as columns and evaluated by the same compiled Stan
#' model instance.
#'
#' @param compiled A result returned by `compilePatientLaplace()`.
#' @param patient_data Named Stan data for one patient, excluding fixed
#'   population parameters.
#' @param population Numeric matrix of fixed population parameter values, one
#'   draw per column.
#' @param sampled Numeric matrix of unconstrained patient effects, one draw per
#'   column.
#' @param patient_id A scalar patient identifier for diagnostic errors.
#' @param draw_ids Identifiers corresponding to the columns of `population`
#'   and `sampled`.
#' @param stationarity_tolerance Maximum allowed absolute mode-gradient
#'   component.
#' @param ad_hessian If `TRUE`, calculate the Hessian with Stan autodiff;
#'   otherwise finite-difference the autodiff gradient.
#'
#' @returns A matrix with marginal log likelihood, sampled conditional target
#'   and maximum absolute mode-gradient columns.
#' @keywords internal
evaluatePatientLaplace <- function(
    compiled,
    patient_data,
    population,
    sampled,
    patient_id,
    draw_ids = seq_len(ncol(sampled)),
    stationarity_tolerance = 1e-3,
    ad_hessian = TRUE
) {
    assert_that(
        inherits(compiled, "PatientLaplaceAdapter") &&
            is.function(compiled$kernel),
        msg = "`compiled` must be a compiled patient Laplace adapter"
    )
    assert_that(
        is.list(patient_data) &&
            !is.null(names(patient_data)) &&
            !anyNA(names(patient_data)) &&
            all(nzchar(names(patient_data))) &&
            !anyDuplicated(names(patient_data)),
        msg = "`patient_data` must be a named list"
    )
    input_names <- names(compiled$inputs)
    missing_inputs <- setdiff(input_names, names(patient_data))
    assert_that(
        length(missing_inputs) == 0,
        msg = sprintf(
            "Patient data are missing Stan inputs: %s",
            paste(missing_inputs, collapse = ", ")
        )
    )
    assert_that(
        is.matrix(population) &&
            is.numeric(population) &&
            is.matrix(sampled) &&
            is.numeric(sampled) &&
            nrow(sampled) > 0L &&
            ncol(sampled) > 0L &&
            ncol(population) == ncol(sampled) &&
            all(is.finite(population)) &&
            all(is.finite(sampled)),
        msg = "`population` and `sampled` must be finite numeric draw matrices"
    )
    assert_that(
        length(patient_id) == 1L &&
            !is.na(patient_id) &&
            nzchar(as.character(patient_id)),
        msg = "`patient_id` must be a non-empty scalar identifier"
    )
    draw_ids <- as.character(draw_ids)
    assert_that(
        length(draw_ids) == ncol(sampled) &&
            !anyNA(draw_ids) &&
            all(nzchar(draw_ids)),
        msg = "`draw_ids` must identify every draw column"
    )
    assert_that(
        length(stationarity_tolerance) == 1L &&
            is.numeric(stationarity_tolerance) &&
            is.finite(stationarity_tolerance) &&
            stationarity_tolerance > 0,
        msg = "`stationarity_tolerance` must be a finite positive number"
    )
    assert_that(
        length(ad_hessian) == 1L &&
            is.logical(ad_hessian) &&
            !is.na(ad_hessian),
        msg = "`ad_hessian` must be a single non-missing logical value"
    )

    storage.mode(population) <- "double"
    storage.mode(sampled) <- "double"
    data_file <- tempfile(fileext = ".json", tmpdir = compiled$cache_dir)
    on.exit(unlink(data_file))
    cmdstanr::write_stan_json(
        patient_data[input_names],
        data_file,
        variables = compiled$inputs
    )
    result <- compiled$kernel(
        data_file,
        population,
        sampled,
        as.character(patient_id),
        draw_ids,
        stationarity_tolerance,
        ad_hessian
    )
    colnames(result) <- c(
        "marginal_log_lik",
        "sampled_conditional_target",
        "max_abs_mode_gradient"
    )
    result
}
