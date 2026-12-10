site_year_biomass <- function(years = NULL) {
  data <- kelpbio::data_survey_in_situ_sim_nereo
  if (!is.null(years)) {
    data <- data[as.character(data$year) %in% years, ]
  }
  withr::local_seed(1)
  kelpbio::kb_predict_biomass_in_situ(
    kelpbio::fit_weight_sim_nereo,
    kelpbio::fit_size_sim_nereo,
    data,
    pool_by = c("site", "year"),
    progress = "none"
  )
}

test_that("a single year's estimates by site run down one panel", {
  one_year <- site_year_biomass("2020")
  expect_true(one_year_by_site(one_year))
  gg <- derived_figure(one_year)
  expect_s3_class(gg$coordinates, "CoordFlip")
  expect_identical(gg$labels$x, "Site")
  expect_identical(
    derived_height(one_year),
    max(360, 100 + 30 * length(unique(one_year$site)))
  )
})

test_that("each survey runs down a panel per site, a page at a time", {
  withr::local_seed(1)
  surveys <- kelpbio::kb_predict_biomass_in_situ(
    kelpbio::fit_weight_sim_nereo,
    kelpbio::fit_size_sim_nereo,
    kelpbio::data_survey_in_situ_sim_nereo,
    progress = "none"
  )
  pages <- survey_pages(surveys)
  page <- page_rows(surveys, pages, pages[[1]])
  gg <- derived_figure(page, surveys = TRUE)
  expect_s3_class(gg$coordinates, "CoordFlip")
  expect_s3_class(gg$facet, "FacetGrid")
  expect_identical(gg$labels$x, "In situ survey")
  expect_identical(
    derived_height(page, surveys = TRUE),
    max(240, 80 + 40 * nrow(page) + 10 * length(unique(page$site)))
  )
})

test_that("survey pages hold whole sites of at most a page of surveys", {
  local_mocked_bindings(max_surveys = function() 4L)
  rows <- data.frame(
    site = rep(c("a", "b", "c", "d"), c(1, 2, 3, 9)),
    survey_id = paste0("s", 1:15)
  )
  pages <- survey_pages(rows)
  expect_identical(
    unname(lapply(pages, length)),
    list(3L, 3L, 3L, 3L, 3L)
  )
  expect_identical(names(pages)[[1]], "s1 to s3")
  expect_identical(attr(pages, "vars"), "survey_id")
})

test_that("several years' estimates by site keep a panel per site", {
  years <- site_year_biomass()
  expect_false(one_year_by_site(years))
  gg <- derived_figure(years)
  expect_false(inherits(gg$coordinates, "CoordFlip"))
  expect_identical(gg$labels$x, "Year")
})
