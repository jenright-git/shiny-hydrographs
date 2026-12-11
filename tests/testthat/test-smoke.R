# Smoke tests: does the app still start, and does it still read a gauging
# export with the installed gRs? gRs's downstream workflow runs these against
# each new gRs, so a gRs change that breaks the app shows up before the app
# is redeployed. The example exports stay out of the public repo, so the
# tests write a small made-up gauging sheet instead.

app_dir <- testthat::test_path("..", "..")

made_up_gauging <- function() {
  path <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(
    data.frame(
      Site = "SITE",
      Location_Code = c("MW01", "MW01", "MW02"),
      Date_Time = c("2024-03-01T09:00:00", "2024-06-01T09:00:00",
                    "2024-03-01T10:00:00"),
      Water_Depth_bgl = c(2.99, 3.10, 1.45),
      Dry = c(FALSE, FALSE, TRUE)
    ),
    path
  )
  path
}

test_that("the gRs functions the app calls still accept its arguments", {
  expect_true("report_type" %in% names(formals(gRs::data_processor)))
})

test_that("the app starts and loads a gauging export", {
  path <- made_up_gauging()
  withr::defer(unlink(path))
  app <- shiny::shinyAppDir(app_dir)

  shiny::testServer(app, {
    session$setInputs(data_file = data.frame(
      name = "gauging.xlsx",
      size = file.size(path),
      type = "",
      datapath = path,
      stringsAsFactors = FALSE
    ))
    df <- imported()
    expect_s3_class(df, "data.frame")
    expect_equal(nrow(df), 3)
    expect_setequal(unique(df$location_code), c("MW01", "MW02"))
    expect_true(all(c("water_depth", "dry_indicator_yn") %in% names(df)))
  })
})

test_that("the import matches the gRs water level schema", {
  skip_if_not(
    exists("check_grs_schema", envir = asNamespace("gRs"), inherits = FALSE),
    "the installed gRs has no check_grs_schema()"
  )
  path <- made_up_gauging()
  withr::defer(unlink(path))
  df <- gRs::data_processor(path, report_type = "water_level")
  expect_identical(gRs::check_grs_schema(df, "water_level", error = FALSE),
                   character())
})
