# Development identity authority is checked separately from portable registry parsing.
test_that("checked-in identity records match exact human-approved values", {
  root = normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)
  testthat::skip_if_not(file.exists(file.path(root, "docs/release/REPOSITORY.md")),
    "private identity records require the development source checkout")
  tool = new.env(parent = globalenv())
  sys.source(file.path(root, "tools/check_name_availability.R"), tool)
  governance = readLines(file.path(root, "GOVERNANCE.md"), warn = FALSE)
  repository = readLines(
    file.path(root, "docs", "release", "REPOSITORY.md"), warn = FALSE
  )
  report = readLines(
    file.path(root, "docs", "release", "NAME-CHECK.md"), warn = FALSE
  )
  expect_true(tool$name_check_verify_identity(
    file.path(root, "GOVERNANCE.md"),
    file.path(root, "docs", "release", "REPOSITORY.md"),
    expect = "approved"
  ))
  expect_true(all(c(
    "Approved-Contact: zenz@wiiw.ac.at",
    "Security-Route: mailto:zenz@wiiw.ac.at",
    "Identity-Approval: approved",
    "Reviewer: David Zenz",
    "Review-Date-UTC: 2026-08-25"
  ) %in% governance))
  expect_true(all(c(
    "Owner-Slug: DavidZenz",
    "Canonical-URL: https://github.com/DavidZenz/GEModelR",
    "Issue-Tracker: https://github.com/DavidZenz/GEModelR/issues",
    "Identity-Approval: approved",
    "Reviewer: David Zenz",
    "Review-Date-UTC: 2026-08-25",
    "Reservation-Authorization: not-authorized",
    "Visibility-Detachment-Authorization: not-authorized",
    "Branch-Settings-Authorization: not-authorized",
    "Release-Authorization: not-authorized"
  ) %in% repository))
  version = unname(read.dcf(file.path(root, "DESCRIPTION"), fields = "Version")[1L, 1L])
  # A previous release record can be verified as history only. It must fail
  # verification for the development version until new evidence is reviewed.
  if (version == "0.4.0" && "Patch-Release-Version: 0.3.0" %in% report) {
    expect_error(tool$name_check_verify_report(
      file.path(root, "docs", "release", "NAME-CHECK.md"),
      require_review = TRUE, authorized_repository = "DavidZenz/GEModelR",
      patch_version = version
    ), "NAME_PATCH_REGISTRATION_INVALID")
    version = "0.3.0"
  }
  expect_true(all(c(
    "Name-Evidence-Version: 3",
    "Check-Kind: release",
    paste("Patch-Release-Version:", version),
    "Reviewer: David Zenz",
    "Authorized-Repository: DavidZenz/GEModelR",
    "Reserved-Repository-Count: 1",
    "Overall-Result: NAME_AVAILABLE_WITH_VERIFIED_PATCH_REGISTRATION"
  ) %in% report))
  expect_true(tool$name_check_verify_report(
    file.path(root, "docs", "release", "NAME-CHECK.md"),
    require_review = FALSE, authorized_repository = "DavidZenz/GEModelR",
    patch_version = version
  ))
  expect_true(tool$name_check_verify_report(
    file.path(root, "docs", "release", "NAME-CHECK.md"),
    require_review = TRUE, authorized_repository = "DavidZenz/GEModelR",
    patch_version = version
  ))
})

