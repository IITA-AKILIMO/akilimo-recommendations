# Unit tests for post-planting tillage advice (getPPrecommendations in R/process-PP.R) with a
# made-up cost table, so no data files are needed:
#   Rscript -e 'tinytest::run_test_file("tests/test_pp_units.R")'

akpath <- Sys.getenv("AKILIMO_ROOT", unset = ".")
source(file.path(akpath, "R", "misc.R"))
source(file.path(akpath, "R", "process-PP.R"))

# tr() reads the tracked translations table through get_data()
trns <- read.csv(file.path(akpath, "data", "input", "translations.csv"), stringsAsFactors = FALSE)
assign("get_data", function(...) trns, envir = globalenv())

costLMO <- data.frame(
  operation = c("ploughing", "ploughing", "ridging", "ridging", "weeding1", "weeding2"),
  method    = c("manual", "tractor", "manual", "tractor", NA, NA),
  costHa    = c(1000, 2000, 1500, 1500, 500, 500),
  stringsAsFactors = FALSE
)

# No cassava price (rootUP = 0) and a method that matches no row: every net revenue is <= 0.
# The result must not be empty (an empty table made getPPrecText fail with a 500).
res <- suppressWarnings(getPPrecommendations(areaHa = 1, costLMO = costLMO,
  ploughing = TRUE, ridging = FALSE, method_ploughing = "N/A", method_ridging = "N/A",
  FCY = 11.25, rootUP = 0, riskAtt = 0))
expect_true(nrow(res) >= 1)
expect_false(is.na(res[1, ]$CP))
expect_true(is.character(getPPrecText(res, "NG", "en")))

# A normal price still finds the farmer's current practice
res2 <- getPPrecommendations(areaHa = 1, costLMO = costLMO,
  ploughing = TRUE, ridging = FALSE, method_ploughing = "manual", method_ridging = "N/A",
  FCY = 11.25, rootUP = 100, riskAtt = 0)
expect_true(any(res2$CP))
