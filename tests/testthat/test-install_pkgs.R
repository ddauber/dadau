test_that("pkg_name() strips GitHub owner and ref", {
  expect_equal(pkg_name(c("cli", "ddauber/aop", "owner/pkg@v1.0")),
               c("cli", "aop", "pkg"))
})

test_that("install_pkgs() validates input", {
  expect_error(install_pkgs(character()), "non-empty")
  expect_error(install_pkgs(NA_character_), "non-empty")
})

test_that("install_pkgs() skips already installed packages without network", {
  res <- suppressMessages(install_pkgs(c("stats", "utils"), ask = FALSE))
  expect_equal(res$already_installed, c("stats", "utils"))
  expect_length(res$installed, 0)
  expect_length(res$not_installed, 0)
})

test_that("declining installs nothing and labels packages", {
  local_mocked_bindings(
    check_availability = function(refs) refs == "fakepkg.available",
    confirm = function(question) FALSE
  )
  res <- suppressMessages(
    install_pkgs(c("stats", "fakepkg.available", "fakepkg.gone"), ask = TRUE)
  )
  expect_equal(res$already_installed, "stats")
  expect_length(res$installed, 0)
  expect_equal(
    res$not_installed,
    c(unavailable = "fakepkg.gone", declined = "fakepkg.available")
  )
})
