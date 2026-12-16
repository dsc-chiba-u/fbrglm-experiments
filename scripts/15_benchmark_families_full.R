## 15_benchmark_families_full.R
##
## Reviewer 2 (second round) Comment 1 asks for a consolidated summary of
## coefficient-level, fitted-value-level, and prediction-level comparisons
## between `fbrglm` and raw `glmnet` under identical modelling conditions.
## This script extends 12_benchmark_families_small.R to record all three
## metrics in a single long-form CSV.
##
## For every scenario built by build_scenarios() we fit (a) fbrglm and
## (b) raw glmnet on the same (formula, data, family, lambda) triple, then
## compare:
##   - coefficient vector (max |diff|),
##   - fitted values on the training design matrix (max |diff|),
##   - predictions on a held-out test dataset generated with a different
##     seed (max |diff|).
##
## Writes:
##   results/raw/families_full_raw.csv     -- long form, one row per (family, metric)
##   results/summary/families_full.csv     -- same, deduplicated / canonical

suppressPackageStartupMessages({
    library(fbrglm)
    library(glmnet)
    if (requireNamespace("survival", quietly = TRUE)) library(survival)
    if (requireNamespace("MASS",     quietly = TRUE)) library(MASS)
})

here_root <- (function() {
    e <- Sys.getenv("FBRGLM_EXP_ROOT")
    if (nzchar(e))                                          return(e)
    if (file.exists("environment.yml") && dir.exists("R")) return(getwd())
    cur <- normalizePath(getwd(), mustWork = FALSE)
    for (i in seq_len(8)) {
        if (file.exists(file.path(cur, "environment.yml")) &&
            dir.exists(file.path(cur, "R"))) return(cur)
        parent <- dirname(cur); if (parent == cur) break
        cur <- parent
    }
    stop("Cannot locate the fbrglm-experiments repository root.",
         call. = FALSE)
})()
source(file.path(here_root, "R", "data_generators.R"), local = TRUE)
source(file.path(here_root, "R", "benchmark_helpers.R"), local = TRUE)

lam       <- 0.05
n_default <- 200

flat_mat <- function(x) {
    if (is.null(x)) return(NULL)
    if (is.list(x)) return(unlist(lapply(x, flat_mat)))
    if (!is.null(dim(x))) return(as.numeric(as.matrix(x)))
    as.numeric(x)
}
diff_max <- function(a, b) {
    av <- flat_mat(a); bv <- flat_mat(b)
    if (is.null(av) || is.null(bv) || length(av) == 0 || length(av) != length(bv))
        return(NA_real_)
    max(abs(av - bv))
}

## Each scenario carries two independent datasets:
##   train_data -- used to fit + measure fitted values
##   test_data  -- used to measure out-of-sample predictions
## Train/test share the same column schema so predict() can run on test.
build_scenarios_full <- function() {
    has_MASS     <- requireNamespace("MASS",     quietly = TRUE)
    has_survival <- requireNamespace("survival", quietly = TRUE)
    make_pair <- function(gen, seed_train, seed_test)
        list(train = gen(n = n_default, seed = seed_train),
             test  = gen(n = n_default, seed = seed_test))

    scns <- list(
        gaussian = list(
            data = make_pair(make_family_gaussian_data, 11, 111),
            x_formula = ~ x1 + x2 + x3 + x4,
            formula   = y ~ x1 + x2 + x3 + x4,
            y_for_glmnet = function(d) d$y,
            family = "gaussian",
            predict_type = "response"),
        binomial = list(
            data = make_pair(make_family_binomial_data, 12, 112),
            x_formula = ~ x1 + x2 + x3 + x4,
            formula   = y ~ x1 + x2 + x3 + x4,
            y_for_glmnet = function(d) d$y,
            family = "binomial",
            predict_type = "response"),
        poisson = list(
            data = make_pair(make_family_poisson_data, 13, 113),
            x_formula = ~ x1 + x2 + x3 + x4,
            formula   = y ~ x1 + x2 + x3 + x4,
            y_for_glmnet = function(d) d$y,
            family = "poisson",
            predict_type = "response"),
        gamma = list(
            data = make_pair(make_family_gamma_data, 14, 114),
            x_formula = ~ x1 + x2 + x3 + x4,
            formula   = y ~ x1 + x2 + x3 + x4,
            y_for_glmnet = function(d) d$y,
            family = stats::Gamma(link = "log"),
            predict_type = "response"),
        negbin_fixed_theta = list(
            data = make_pair(make_family_negbin_data, 15, 115),
            x_formula = ~ x1 + x2 + x3 + x4,
            formula   = y ~ x1 + x2 + x3 + x4,
            y_for_glmnet = function(d) d$y,
            family = if (has_MASS) MASS::negative.binomial(theta = 2) else NULL,
            predict_type = "response"),
        cox = list(
            data = if (has_survival)
                make_pair(make_family_cox_data, 16, 116) else NULL,
            x_formula = ~ x1 + x2 + x3 + x4,
            formula   = if (has_survival)
                survival::Surv(t_obs, delta) ~ x1 + x2 + x3 + x4 else NULL,
            y_for_glmnet = if (has_survival)
                function(d) survival::Surv(d$t_obs, d$delta) else NULL,
            family = "cox",
            predict_type = "link"),
        multinomial = list(
            data = make_pair(make_family_multinomial_data, 17, 117),
            x_formula = ~ x1 + x2 + x3 + x4,
            formula   = y ~ x1 + x2 + x3 + x4,
            y_for_glmnet = function(d) d$y,
            family = "multinomial",
            predict_type = "response"),
        mgaussian = list(
            data = make_pair(make_family_mgaussian_data, 18, 118),
            x_formula = ~ x1 + x2 + x3 + x4,
            formula   = cbind(y1, y2) ~ x1 + x2 + x3 + x4,
            y_for_glmnet = function(d) cbind(d$y1, d$y2),
            family = "mgaussian",
            predict_type = "response")
    )
    scns
}

## Extract coefficients from glmnet result with family-safe stacking.
coef_glmnet <- function(fit, lam) {
    co <- tryCatch(coef(fit, s = lam), error = function(e) NULL)
    if (is.null(co)) return(NULL)
    if (is.list(co)) return(unlist(lapply(co, function(x) as.numeric(as.matrix(x)))))
    as.numeric(as.matrix(co))
}
## Extract coefficients from fbrglm result -- same path shape as glmnet.
coef_fbrglm <- function(fit) {
    ## fbrglm's coef() returns a numeric vector (or matrix for multinomial/mgaussian)
    co <- tryCatch(coef(fit), error = function(e) NULL)
    if (is.null(co)) return(NULL)
    if (is.list(co)) return(unlist(lapply(co, function(x) as.numeric(as.matrix(x)))))
    as.numeric(as.matrix(co))
}

glmnet_predict <- function(fit, newd, x_formula, lam, type) {
    X <- stats::model.matrix(x_formula, data = newd)[, -1, drop = FALSE]
    pr <- suppressWarnings(predict(fit, newx = X, s = lam, type = type))
    if (length(dim(pr)) == 3L && dim(pr)[3L] == 1L) pr <- pr[, , 1]
    if (is.matrix(pr) && ncol(pr) == 1L) pr <- as.vector(pr)
    pr
}
fbrglm_predict <- function(fit, newd, type) {
    pr <- suppressWarnings(predict(fit, newdata = newd, type = type))
    if (length(dim(pr)) == 3L && dim(pr)[3L] == 1L) pr <- pr[, , 1]
    if (is.matrix(pr) && ncol(pr) == 1L) pr <- as.vector(pr)
    pr
}

scenarios <- build_scenarios_full()
raw_rows  <- list()

for (fid in names(scenarios)) {
    sc <- scenarios[[fid]]
    if (is.null(sc$family) || is.null(sc$data)) {
        message(sprintf("[15] %s SKIP (support package missing)", fid))
        next
    }
    message(sprintf("[15] family %s", fid))

    train <- sc$data$train
    test  <- sc$data$test

    ## --- fit fbrglm on train ---
    fb <- tryCatch(
        fbrglm(sc$formula, data = train, family = sc$family,
               lambda = "fix", lambda_value = lam),
        error = function(e) e
    )
    ## --- fit raw glmnet on train ---
    X_train <- stats::model.matrix(sc$x_formula, data = train)[, -1, drop = FALSE]
    y_train <- sc$y_for_glmnet(train)
    gl <- tryCatch(suppressWarnings(
        glmnet::glmnet(X_train, y_train, family = sc$family,
                       alpha = 1, lambda = lam)),
        error = function(e) e
    )

    push <- function(metric, mad, note = NA_character_, support = TRUE) {
        raw_rows[[length(raw_rows) + 1]] <<- data.frame(
            family_id = fid, metric = metric,
            max_abs_diff_vs_glmnet = mad,
            support = support, note = note,
            stringsAsFactors = FALSE
        )
    }

    if (inherits(fb, "error") || inherits(gl, "error")) {
        msg <- paste(c(if (inherits(fb, "error")) paste0("fbrglm: ", conditionMessage(fb)),
                       if (inherits(gl, "error")) paste0("glmnet: ", conditionMessage(gl))),
                     collapse = " | ")
        push("coefficient", NA_real_, note = msg, support = FALSE)
        push("fitted_value", NA_real_, note = msg, support = FALSE)
        push("prediction",   NA_real_, note = msg, support = FALSE)
        next
    }

    ## coefficients ----
    co_fb <- coef_fbrglm(fb)
    co_gl <- coef_glmnet(gl, lam)
    ## shape alignment: fbrglm may drop the intercept-vs-no-intercept distinction;
    ## raw glmnet always includes intercept. Length match check inside diff_max.
    mad_coef <- diff_max(co_fb, co_gl)
    push("coefficient", mad_coef,
         note = sprintf("length_fb=%d length_gl=%d",
                        if (is.null(co_fb)) 0 else length(co_fb),
                        if (is.null(co_gl)) 0 else length(co_gl)))

    ## fitted values on training X ----
    pr_fb_fit <- tryCatch(fbrglm_predict(fb, train, sc$predict_type), error = function(e) NULL)
    pr_gl_fit <- tryCatch(glmnet_predict(gl, train, sc$x_formula, lam, sc$predict_type),
                          error = function(e) NULL)
    push("fitted_value", diff_max(pr_fb_fit, pr_gl_fit),
         note = sprintf("predict_type=%s", sc$predict_type))

    ## predictions on held-out test ----
    pr_fb_pr <- tryCatch(fbrglm_predict(fb, test, sc$predict_type), error = function(e) NULL)
    pr_gl_pr <- tryCatch(glmnet_predict(gl, test, sc$x_formula, lam, sc$predict_type),
                         error = function(e) NULL)
    push("prediction", diff_max(pr_fb_pr, pr_gl_pr),
         note = sprintf("predict_type=%s n_test=%d", sc$predict_type, nrow(test)))
}

out <- do.call(rbind, raw_rows)
rownames(out) <- NULL
save_result_csv(out, file.path(here_root, "results", "raw",     "families_full_raw.csv"))
save_result_csv(out, file.path(here_root, "results", "summary", "families_full.csv"))

cat("\n=== families_full summary ===\n")
print(out)
message("[15] families_full: done")
