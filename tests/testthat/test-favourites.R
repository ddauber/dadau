test_that("catalogue is well-formed", {
  d <- favourites_data()
  expect_named(d, c("package", "group", "install", "keywords", "note"))
  expect_false(anyDuplicated(d$package) > 0)
  expect_true(all(d$install %in% c("essential", "favourite", "remember")))
  expect_true(all(nzchar(d$package)))
  n_kw <- lengths(split_keywords(d$keywords))
  expect_true(all(n_kw >= 1 & n_kw <= 3))
})

test_that("search matches across columns, ignoring case", {
  res <- favourites("SANKEY")
  expect_true(all(c("davidsjoberg/ggsankey", "ggalluvial") %in% res$package))
  # matches the group column
  expect_true("mice" %in% favourites("missing data")$package)
  # matches the keywords column
  expect_true("leaflet" %in% favourites("interactive")$package)
})

test_that("several words use match = 'all' or 'any'", {
  all_res <- favourites(c("map", "interactive"))
  expect_equal(all_res$package, "leaflet")
  any_res <- favourites(c("waffle", "mosaic"), match = "any")
  expect_true(all(c("hrbrmstr/waffle", "ggmosaic2", "liamgilbey/ggwaffle") %in%
                    any_res$package))
})

test_that("filters narrow results", {
  expect_true(all(grepl("missing", favourites(group = "MISSING")$group,
                        ignore.case = TRUE)))
  maps_int <- favourites(keyword = c("maps", "interactive"))
  expect_equal(maps_int$package, "leaflet")
  expect_true(all(favourites(install = "essential")$install == "essential"))
  expect_true(all(favourites(installed = TRUE)$installed))
  expect_false(any(favourites(installed = FALSE)$installed))
})

test_that("favourite_keywords() counts every keyword", {
  kw <- favourite_keywords()
  expect_named(kw, c("keyword", "n"))
  expect_equal(sum(kw$n), length(unlist(split_keywords(favourites_data()$keywords))))
})

test_that("install_essentials() passes only essential packages", {
  local_mocked_bindings(install_pkgs = function(pkgs, ...) pkgs)
  d <- favourites_data()
  expect_setequal(install_essentials(), d$package[d$install == "essential"])
})

test_that("install_favourites() filters and never installs 'remember'", {
  local_mocked_bindings(install_pkgs = function(pkgs, ...) pkgs)
  d <- favourites_data()
  expect_setequal(install_favourites(), d$package[d$install != "remember"])
  expect_equal(install_favourites(keyword = c("maps", "interactive")), "leaflet")
  res <- suppressMessages(install_favourites("no-such-package-xyz"))
  expect_length(res$installed, 0)
})
