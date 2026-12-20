# Unit test for the week-range text used in the scheduled planting (SP) 400 message.
# No data files needed:
#   Rscript -e 'tinytest::run_test_file("tests/test_sp_units.R")'

akpath <- Sys.getenv("AKILIMO_ROOT", unset = ".")
for (f in c("misc.R", "logging.R", "process-SP.R")) source(file.path(akpath, "R", f))

expect_equal(format_week_ranges(c(6:14, 37:44)), "6-14, 37-44")
expect_equal(format_week_ranges(c(44, 3, 3, 5)), "3, 5, 44")
expect_equal(format_week_ranges(integer(0)), "")
