#############################################
# Overview
#
# The torch_dann and torch_sub_dann engines fit the
# same models with the optional torchdann package.
#############################################

suppressPackageStartupMessages(library(parsnip))
suppressPackageStartupMessages(library(recipes))
suppressPackageStartupMessages(library(workflows))
suppressPackageStartupMessages(library(mlbench))

set.seed(1)
train <- mlbench.circle(300, 2) |>
  tibble::as_tibble()
colnames(train) <- c("X1", "X2", "Y")

data("two_class_dat", package = "modeldata")

###############################################
# Specification checks (no torch needed)
###############################################
test_that("torch_dann engine drops sub_dann only parameters", {
  output <- nearest_neighbor_adaptive() |>
    set_engine("torch_dann") |>
    tunable()
  expect_equal(
    output$name, c("neighbors", "neighborhood", "matrix_diagonal")
  )
})

test_that("torch_sub_dann engine keeps every parameter", {
  output <- nearest_neighbor_adaptive() |>
    set_engine("torch_sub_dann") |>
    tunable()
  expect_equal(nrow(output), 6)
})

test_that("torch_dann engine errors on sub_dann only arguments", {
  spec <- nearest_neighbor_adaptive(
    neighbors = 3, weighted = TRUE, num_comp = 1
  ) |>
    set_engine("torch_dann")
  expect_error(
    check_args(spec),
    "not used by the 'torch_dann' engine: weighted, num_comp"
  )
  expect_error(check_args(spec), "'torch_sub_dann' engine")
})

test_that("engine arguments are passed to torchdann", {
  spec <- nearest_neighbor_adaptive(neighbors = 3) |>
    set_engine("torch_dann", device = "cpu", batch_size = 7)
  call <- translate(spec)$method$fit$args
  expect_equal(rlang::eval_tidy(call$device), "cpu")
  expect_equal(rlang::eval_tidy(call$batch_size), 7)
  expect_equal(rlang::eval_tidy(call$k), 3)
})

test_that("dann engines error on torch only engine arguments", {
  expect_error(
    check_args(
      nearest_neighbor_adaptive() |> set_engine("dann", device = "cpu")
    ),
    "not used by the 'dann' engine: device\\. .*'torch_dann' engine"
  )
  expect_error(
    check_args(
      nearest_neighbor_adaptive() |> set_engine("dann", batch_size = 7)
    ),
    "not used by the 'dann' engine: batch_size\\. .*'torch_dann' engine"
  )
  expect_error(
    check_args(
      nearest_neighbor_adaptive() |> set_engine("sub_dann", device = "cpu")
    ),
    "not used by the 'sub_dann' engine: device\\. .*'torch_sub_dann' engine"
  )
  expect_error(
    check_args(
      nearest_neighbor_adaptive() |>
        set_engine("sub_dann", device = "cpu", batch_size = 7)
    ),
    "'sub_dann' engine: device, batch_size\\. .*'torch_sub_dann' engine"
  )
})

test_that("fitting the dann engine with a torch argument errors", {
  expect_error(
    nearest_neighbor_adaptive(neighbors = 3) |>
      set_engine("dann", device = "cpu") |>
      fit(Class ~ A + B, data = two_class_dat),
    "torch_dann"
  )
})

test_that("torch engines accept their engine arguments", {
  expect_no_error(
    check_args(
      nearest_neighbor_adaptive() |>
        set_engine("torch_dann", device = "cpu", batch_size = 7)
    )
  )
  expect_no_error(
    check_args(
      nearest_neighbor_adaptive() |>
        set_engine("torch_sub_dann", device = "cpu", batch_size = 7)
    )
  )
})

###############################################
# torch_dann
###############################################
test_that("torch_dann matches torchdann::dann", {
  skip_if_no_torchdann()

  model_01 <- nearest_neighbor_adaptive(
    neighbors = 3, neighborhood = 40, matrix_diagonal = .5
  ) |>
    set_engine("torch_dann", device = "cpu") |>
    fit(formula = Y ~ ., data = train)
  expect_s3_class(model_01$fit, "torch_dann")

  model_02 <- torchdann::dann(
    formula = Y ~ ., data = train, k = 3, neighborhood_size = 40,
    epsilon = .5, device = "cpu"
  )

  expect_equal(
    predict(model_01, new_data = train),
    predict(model_02, new_data = train)
  )
  expect_equal(
    predict(model_01, new_data = train, type = "prob"),
    predict(model_02, new_data = train, type = "prob")
  )

  # A small batch size goes through several kernel batches.
  model_03 <- nearest_neighbor_adaptive(
    neighbors = 3, neighborhood = 40, matrix_diagonal = .5
  ) |>
    set_engine("torch_dann", device = "cpu", batch_size = 7) |>
    fit(formula = Y ~ ., data = train)
  expect_equal(model_03$fit$batch_size, 7)
  expect_equal(
    predict(model_03, new_data = train, type = "prob"),
    predict(model_02, new_data = train, type = "prob")
  )
})

test_that("torch_dann works in a workflow with a recipe", {
  skip_if_no_torchdann()

  rec_obj <- recipe(Y ~ X1 + X2, data = train)
  wf <- workflow() |>
    add_model(
      nearest_neighbor_adaptive() |>
        set_engine("torch_dann", device = "cpu")
    ) |>
    add_recipe(rec_obj)

  pred_01 <- wf |>
    fit(data = train) |>
    predict(new_data = train)
  pred_02 <- torchdann::dann(rec_obj, data = train, device = "cpu") |>
    predict(new_data = train)
  expect_equal(pred_01, pred_02)
})

test_that("torch_dann fails on sub_dann only arguments at fit", {
  skip_if_no_torchdann()

  expect_error(
    nearest_neighbor_adaptive(neighbors = 3, sphere = "mcd") |>
      set_engine("torch_dann", device = "cpu") |>
      fit(Class ~ A + B, data = two_class_dat),
    "sphere"
  )
})

###############################################
# torch_sub_dann
###############################################
test_that("torch_sub_dann matches torchdann::sub_dann", {
  skip_if_no_torchdann()

  # sphere = "classical" is deterministic; "mcd" and "mve" are random.
  model_01 <- nearest_neighbor_adaptive(
    neighbors = 3, neighborhood = 40, matrix_diagonal = .5,
    weighted = TRUE, sphere = "classical", num_comp = 1
  ) |>
    set_engine("torch_sub_dann", device = "cpu") |>
    fit(formula = Y ~ ., data = train)
  expect_s3_class(model_01$fit, "torch_sub_dann")
  expect_equal(model_01$fit$numDim, 1)

  model_02 <- torchdann::sub_dann(
    formula = Y ~ ., data = train, k = 3, neighborhood_size = 40,
    epsilon = .5, weighted = TRUE, sphere = "classical", numDim = 1,
    device = "cpu"
  )

  expect_equal(
    predict(model_01, new_data = train),
    predict(model_02, new_data = train)
  )
  expect_equal(
    predict(model_01, new_data = train, type = "prob"),
    predict(model_02, new_data = train, type = "prob")
  )
})

test_that("torch_sub_dann works in a workflow with a recipe", {
  skip_if_no_torchdann()

  rec_obj <- recipe(Y ~ X1 + X2, data = train)
  wf <- workflow() |>
    add_model(
      nearest_neighbor_adaptive(sphere = "classical") |>
        set_engine("torch_sub_dann", device = "cpu")
    ) |>
    add_recipe(rec_obj)

  pred_01 <- wf |>
    fit(data = train) |>
    predict(new_data = train, type = "prob")
  pred_02 <- torchdann::sub_dann(
    rec_obj,
    data = train, sphere = "classical", device = "cpu"
  ) |>
    predict(new_data = train, type = "prob")
  expect_equal(pred_01, pred_02)
})
