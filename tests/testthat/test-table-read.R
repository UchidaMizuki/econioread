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
