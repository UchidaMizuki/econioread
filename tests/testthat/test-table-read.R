test_that("io_table_read_headers() takes a direction from each name and defaults unnamed ones", {
  cells <- data.frame(
    X1 = c(NA, NA, "R1", NA),
    X2 = c(NA, NA, "x", "y"),
    X3 = c("R1", "a", "1", "3"),
    X4 = c(NA, "b", "2", "4")
  ) |>
    unpivotr::as_cells()

  out <- io_table_read_headers(
    cells,
    input_names = c(`left-up` = "input_region", "input_sector_name"),
    output_names = c(`up-left` = "output_region", "output_sector_name")
  )

  expect_named(
    out,
    c(
      "input_region",
      "input_sector_name",
      "output_region",
      "output_sector_name",
      "value"
    )
  )
  expect_equal(out$input_region, rep("R1", 4))
  expect_equal(out$output_region, rep("R1", 4))
  expect_setequal(
    paste(out$input_sector_name, out$output_sector_name),
    c("x a", "x b", "y a", "y b")
  )
})

test_that("io_table_read_sector_types() keeps later sector types when an earlier pattern matches nothing", {
  cells <- data.frame(
    input_sector_name = rep("total_Z", 4),
    output_sector_name = c(
      "industry_A",
      "final_demand_X",
      "export_Y",
      "total_Z"
    ),
    stringsAsFactors = FALSE
  )

  out <- io_table_read_sector_types(
    cells,
    import_type = "competitive_import",
    industry_pattern = "^industry_",
    final_demand_pattern = "^final_demand_",
    export_pattern = "^export_",
    import_pattern = "^import_NOMATCH$",
    value_added_pattern = "^value_added_",
    total_pattern = "^total_"
  )

  expect_equal(
    out$output_sector_type,
    c("industry", "final_demand", "export", "total")
  )
  expect_equal(out$input_sector_type, rep("total", 4))
})
