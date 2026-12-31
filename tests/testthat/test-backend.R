
test_that(".hal_model_fix_hint() names where the model was set", {
  withr::local_envvar(HAL_MODEL_CLAUDE = NA, HAL_MODEL_COPILOT = NA, COPILOT_MODEL = NA)
  withr::local_options(hal.default_model = "claude-sonnet-5")
  h <- .hal_model_fix_hint("claude", "claude-sonnet-5")
  expect_match(h, "hal.default_model option", fixed = TRUE)
  expect_match(h, "options(hal.default_model = NULL)", fixed = TRUE)

  withr::local_options(hal.default_model = NULL)
  withr::local_envvar(HAL_MODEL_CLAUDE = "claude-sonnet-5")
  h <- .hal_model_fix_hint("claude", "claude-sonnet-5")
  expect_match(h, "HAL_MODEL_CLAUDE", fixed = TRUE)
  expect_match(h, "restart R", fixed = TRUE)

  h <- .hal_model_fix_hint("claude", "something-else")
  expect_match(h, "passed as the model", fixed = TRUE)
})
