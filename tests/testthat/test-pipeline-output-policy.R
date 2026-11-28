test_that("pipeline does not write outputs by default", {
  expect_identical(formals(run_di_pipeline)$save_outputs, FALSE)
  expect_null(formals(run_di_pipeline)$outdir)
})

test_that("explicit export requires an output directory", {
  expect_error(
    run_di_pipeline(excel_file = tempfile(fileext = ".xlsx"),
                    save_outputs = TRUE),
    "Provide a valid outdir"
  )
})
