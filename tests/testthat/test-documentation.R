get_rd_section <- function(rd_name, section_tag) {
  rd_db <- if (dir.exists(test_path("../../man"))) {
    tools::Rd_db(dir = test_path("../.."))
  } else {
    tools::Rd_db("psborrow2")
  }
  rd <- rd_db[[rd_name]]
  expect_false(is.null(rd))

  tags <- vapply(rd, function(x) {
    tag <- attr(x, "Rd_tag")
    if (is.null(tag)) "" else tag
  }, character(1L))
  idx <- which(tags == section_tag)
  expect_length(idx, 1L)
  paste(as.character(structure(rd[idx], class = "Rd")), collapse = "")
}

test_that("borrowing_details documentation links to replacement constructors", {
  desc_text <- get_rd_section("borrowing_details.Rd", "\\description")

  expect_match(desc_text, "\\\\link\\[=borrowing_hierarchical_commensurate\\]", perl = TRUE)
  expect_match(desc_text, "\\\\link\\[=borrowing_none\\]", perl = TRUE)
  expect_match(desc_text, "\\\\link\\[=borrowing_full\\]", perl = TRUE)
})

test_that("get_results documentation formats data.frame return value with backticks", {
  val_text <- get_rd_section("get_results.Rd", "\\value")

  expect_match(val_text, "A \\\\code\\{data\\.frame\\} with simulation results\\.", perl = TRUE)
})
