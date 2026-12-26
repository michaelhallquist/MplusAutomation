test_that("Mplus User Guide 7.3 - LCA results can be read in", {
  m <- readModels(target = testthat::test_path("ex7.3.out"))
  expect_equal(m$summaries$LL, -965.244)
  expect_s3_class(m$random_starts, "mplus.random_starts")
  expect_equal(m$random_starts$initial_stage_random_starts, 20L)
  expect_equal(m$random_starts$final_stage_optimizations, 4L)
  expect_equal(m$random_starts$initial_stage_iterations, 10L)
  expect_equal(m$random_starts$initial_stage_convergence_criterion, 1)
  expect_equal(m$random_starts$random_starts_scale, 5)
  expect_equal(m$random_starts$random_seed, 0L)
  expect_equal(
    m$random_starts$final_stage,
    data.frame(
      log_likelihood = c(-965.244, -965.244, -965.244, -965.244),
      seed = c(253358L, 93468L, 939021L, 76974L),
      initial_stage_start_number = c(2L, 3L, 8L, 16L),
      stringsAsFactors = FALSE
    )
  )
  
  expect_equal(nrow(m$tech10$bivar_model_fit_info), 24)
  expect_equal(m$tech10$bivar_model_fit_info[1,], data.frame(
    var1 = "U1",
    var2 = "U2",
    cat1 = "Category 1",
    cat2 = "Category 1",
    h1 = "0.582",
    h0 = "0.578",
    z = "0.161"
  ))
  
  expect_equal(nrow(m$tech10$bivar_chi_square), 6)
  expect_equal(m$tech10$bivar_chi_square[1,], data.frame(
    var1 = "U1",
    var2 = "U2",
    Pearson = "0.162",
    `Log-Likelihood` = "0.163",
    Significant = "0",
    check.names = F
  ))

  expect_equal(nrow(m$tech10$univar_class), 16)
  expect_equal(m$tech10$univar_class[1,], data.frame(
    variable = "U1",
    category = 1,
    observed = 0.113,
    estimated = 0.113,
    resid = 0,
    stand_resid = 0,
    LatentClass = 1
  ))

  expect_equal(nrow(m$tech10$bivar_class), 48)
  expect_equal(m$tech10$bivar_class[1,], data.frame(
    var1 = "U1",
    var2 = "U2",
    cat1 = "Category 1",
    cat2 = "Category 1",
    observed = 0.028,
    estimated = 0.017,
    resid = 0.011,
    stand_resid = 0.974,
    LatentClass = 1
  ))
})

test_that("Random starts output is parsed when the best loglikelihood is not replicated", {
  m <- readModels(target = testthat::test_path("iris_3_class.out"))

  expect_s3_class(m$random_starts, "mplus.random_starts")
  expect_equal(m$random_starts$initial_stage_random_starts, 20L)
  expect_equal(m$random_starts$final_stage_optimizations, 4L)
  expect_equal(m$random_starts$initial_stage_convergence_criterion, 1)
  expect_equal(m$random_starts$random_starts_scale, 5)
  expect_equal(
    m$random_starts$final_stage,
    data.frame(
      log_likelihood = -565.244,
      seed = 573096L,
      initial_stage_start_number = 20L,
      stringsAsFactors = FALSE
    )
  )
})

test_that("Unperturbed random start seeds are mapped to NA without warnings", {
  expect_no_warning({
    m <- readModels(target = testthat::test_path("iris_2_class.out"))
  })

  expect_s3_class(m$random_starts, "mplus.random_starts")
  expect_equal(
    m$random_starts$final_stage,
    data.frame(
      log_likelihood = c(-567.606, -567.606, -567.606, -567.606),
      seed = c(NA_integer_, 253358L, 68985L, 650371L),
      initial_stage_start_number = c(0L, 2L, 17L, 14L),
      stringsAsFactors = FALSE
    )
  )
})

test_that("Mplus User Guide 7.3 - LCA results can be read in (tech10 error)", {
  m <- readModels(target = testthat::test_path("ex7.3_error.out"))
  expect_equal(m$summaries$LL, -965.244)
  expect_setequal(names(m$tech10), c("bivar_class", "univar_class"))
  expect_gt(nrow(m$tech10$univar_class), 0)
  expect_gt(nrow(m$tech10$bivar_class), 0)
})

test_that("Mplus User Guide 7.3 - LCA results can be read in (older Mplus version)", {
  m <- readModels(target = testthat::test_path("ex7.3_old.out"))
  expect_equal(m$summaries$LL, -965.244)
  
  expect_equal(nrow(m$tech10$bivar_model_fit_info), 24)
  expect_equal(m$tech10$bivar_model_fit_info[1,], data.frame(
    var1 = "U1",
    var2 = "U2",
    cat1 = "Category 1",
    cat2 = "Category 1",
    h1 = "0.582",
    h0 = "0.578",
    z = "0.161"
  ))
  
  expect_equal(nrow(m$tech10$bivar_chi_square), 6)
  expect_equal(m$tech10$bivar_chi_square[1,], data.frame(
    var1 = "U1",
    var2 = "U2",
    Pearson = "0.162",
    `Log-Likelihood` = "0.163",
    check.names = F
  ))
})

# Output file obtained from running code from:
#  https://github.com/garberadamc/SEM-Lab9
test_that("Test LCA manual 3rd step", {
  m <- readModels(target = testthat::test_path("lca_man_3step.out"))
  expect_equal(nrow(m$parameters$unstandardized.alt$ref.cat.1), 6)
  expect_equal(m$parameters$unstandardized.alt$ref.cat.1$est[[1]], 0.294)
})

# Mplus 9 uses different header: "LOGISTIC REGRESSION ODDS RATIO RESULTS FOR LATENT CLASS VARIABLES"
test_that("Mplus 9 - LCA with covariates odds ratios are parsed", {
  m <- readModels(target = testthat::test_path("three_cov.out"))
  
  # odds ratios should be present
  expect_false(is.null(m$parameters$odds))
  expect_equal(nrow(m$parameters$odds), 3L)
  expect_equal(m$parameters$odds$est[1L], 1.309)
  expect_equal(m$parameters$odds$lower_2.5ci[1L], 1.078)
  expect_equal(m$parameters$odds$upper_2.5ci[1L], 1.589)
  
  # alternative parameterizations should be present
  expect_false(is.null(m$parameters$unstandardized.alt))
  expect_equal(length(m$parameters$unstandardized.alt), 3L)
})

test_that("TECH11 VLMR values are parsed when warning text interrupts the section", {
  m <- readModels(target = testthat::test_path("threeclass1.out"))
  
  expect_equal(m$summaries$T11_VLMR_PValue, 0.6519, tolerance = 1e-4)
  expect_equal(m$summaries$T11_LMR_PValue, 0.6515, tolerance = 1e-4)
  
  section_alerts <- attr(m$summaries, "section_alerts")
  expect_true("T11_VLMR" %in% names(section_alerts))
  expect_length(section_alerts$T11_VLMR, 1L)
  expect_true(grepl("DID NOT\\s+TERMINATE NORMALLY", section_alerts$T11_VLMR[[1L]], perl = TRUE))
})

test_that("AVERAGE CLASSIFICATION QUALITY extracts Entropy and does not leak into LTA mostLikely counts", {
  outfile <- tempfile(fileext = ".out")
  on.exit(unlink(outfile), add = TRUE)
  writeLines(c(
    "Mplus VERSION 8.3",
    "MUTHEN & MUTHEN",
    "",
    "INPUT INSTRUCTIONS",
    "  TITLE: imputed LTA example;",
    "  DATA: FILE = ltalist.dat;",
    "  TYPE = IMPUTATION;",
    "  VARIABLE: NAMES = u1-u4;",
    "    CATEGORICAL = u1-u4;",
    "    CLASSES = c1(2) c2(3);",
    "  ANALYSIS: TYPE = MIXTURE;",
    "",
    "INPUT READING TERMINATED NORMALLY",
    "",
    "SUMMARY OF ANALYSIS",
    "Number of groups                                                 1",
    "Average number of observations                                 615",
    "Number of dependent variables                                    4",
    "Number of independent variables                                  0",
    "Number of continuous latent variables                            0",
    "Number of categorical latent variables                           2",
    "Estimator                                                      MLR",
    "",
    "THE MODEL ESTIMATION TERMINATED NORMALLY",
    "",
    "MODEL FIT INFORMATION",
    "Number of Free Parameters                       32",
    "Loglikelihood",
    "    H0 Value",
    "        Mean                             -2752.522",
    "        Std Dev                             26.524",
    "        Number of successful computations       50",
    "",
    "FINAL CLASS COUNTS AND PROPORTIONS FOR EACH LATENT CLASS VARIABLE",
    "BASED ON THE ESTIMATED MODEL",
    "",
    "  Latent Class",
    "    Variable    Class",
    "",
    "    C1             1       487.63672          0.79291",
    "                   2       127.36326          0.20709",
    "    C2             1       245.72273          0.39955",
    "                   2        41.63573          0.06770",
    "                   3       327.64154          0.53275",
    "",
    "FINAL CLASS COUNTS AND PROPORTIONS FOR EACH LATENT CLASS VARIABLE",
    "BASED ON THEIR MOST LIKELY LATENT CLASS PATTERN",
    "",
    "  Latent Class",
    "    Variable    Class",
    "",
    "    C1             1             495          0.80507",
    "                   2             119          0.19493",
    "    C2             1             228          0.37122",
    "                   2              39          0.06387",
    "                   3             347          0.56491",
    "",
    "AVERAGE CLASSIFICATION QUALITY",
    "",
    "     Entropy                         0.711",
    "",
    "Average Latent Class Probabilities for Most Likely Latent Class Pattern (Row)",
    "by Latent Class Pattern (Column)",
    "",
    "  Latent Class Variable Patterns",
    "",
    "  Latent Class         C1        C2",
    "   Pattern No.      Class     Class",
    "",
    "         1             1         1",
    "         2             1         2",
    "",
    "           1        2",
    "",
    "    1   0.900    0.100",
    "    2   0.150    0.850"
  ), outfile)

  expect_no_warning(
    m <- readModels(outfile, what = c("summaries", "class_counts"), quiet = TRUE)
  )

  expect_equal(m$summaries$Entropy, 0.711)
  expect_equal(nrow(m$class_counts$mostLikely), 5L)
  expect_false(anyNA(m$class_counts$mostLikely$class))
  expect_equal(
    m$class_counts$mostLikely,
    data.frame(
      variable = c("C1", "C1", "C2", "C2", "C2"),
      class = c(1, 2, 1, 2, 3),
      count = c(495, 119, 228, 39, 347),
      proportion = c(0.80507, 0.19493, 0.37122, 0.06387, 0.56491),
      stringsAsFactors = FALSE
    )
  )
})
