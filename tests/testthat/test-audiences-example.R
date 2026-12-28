# Исполняем тот же файл, что и пользователь после установки пакета.
demo <- new.env()
invisible(capture.output(sys.source(system.file("examples", "audiences.R", package = "yaf"),
                                    envir = demo)))

test_that("пример перечитывает оба объекта и повторно выполняет только get", {
  expect_identical(demo$demo_api$log, c(
    "dictionaries.get", "retargetinglists.get", "retargetinglists.add", "retargetinglists.get",
    "audiencetargets.get", "audiencetargets.add", "audiencetargets.get",
    "dictionaries.get", "retargetinglists.get", "audiencetargets.get"
  ))
  api <- demo$audience_fixture()
  ids <- c("102499001182", "102499001183")
  first <- demo$audience_example(api, ids)
  expect_identical(first$RetargetingListId, "7001")
  expect_identical(first$Id, "8001")
  expect_identical(first$State, "ON")
  api$lists[[2]]$Name <- "Другое название"
  api$targets[[2]]$State <- "SUSPENDED"
  api$log <- character()
  existing <- demo$audience_example(api, as.numeric(rev(ids)))
  expect_identical(existing$Id, first$Id)
  expect_identical(existing$State, "SUSPENDED")
  expect_true(all(endsWith(api$log, ".get")))
  different <- demo$audience_example(api, ids, group_id = "9002")
  expect_identical(different$RetargetingListId, "7001")
  expect_identical(different$AdGroupId, "9002")
  expect_identical(api$log[endsWith(api$log, ".add")], "audiencetargets.add")
})

test_that("тип интереса берётся из справочника до формирования ANY", {
  api <- demo$audience_fixture()
  api$interests[[1]]$InterestType <- "LONG_TERM"
  expect_error(demo$audience_example(api), "SHORT_TERM")
  expect_error(demo$audience_example(api, "404"), "SHORT_TERM")
  expect_identical(api$log, rep("dictionaries.get", 2))
})

test_that("недоступность и неподтверждённая совместимость исключают привязку", {
  api <- demo$audience_fixture()
  ids <- "102499001183"
  api$lists[[1]]$IsAvailable <- "NO"
  expect_message(expect_null(demo$audience_example(api, ids)), "IsAvailable")
  api$lists[[1]]$IsAvailable <- "YES"
  api$lists[[1]]$Scope <- "FOR_ADJUSTMENTS_ONLY"
  expect_message(expect_null(demo$audience_example(api, ids)), "Scope")
  api$lists[[1]]$Scope <- "FOR_TARGETS_AND_ADJUSTMENTS"
  api$lists[[1]]$AvailableForTargetsInAdGroupTypes <- NULL
  expect_message(expect_null(demo$audience_example(api, ids)), "UNIFIED_AD_GROUP")
  api$lists[[1]]$AvailableForTargetsInAdGroupTypes <- list(Items = list("TEXT_AD_GROUP"))
  expect_message(expect_null(demo$audience_example(api, ids)), "UNIFIED_AD_GROUP")
  expect_true(all(endsWith(api$log, ".get")))

  api$availability$IsAvailable <- "NO"
  expect_message(expect_null(demo$audience_example(api)), "IsAvailable")
  expect_identical(api$log[endsWith(api$log, ".add")], "retargetinglists.add")
})

test_that("потерянные ответы сверяются через get по правилам и паре, без дублей", {
  api <- demo$audience_fixture()
  api$lose_response <- c("retargetinglists.add", "audiencetargets.add")
  result <- demo$audience_example(api)
  expect_identical(result$State, "ON")
  expect_identical(result$RetargetingListId, "7001")
  expect_identical(result$Id, "8001")
  expect_identical(api$log[which(endsWith(api$log, ".add")) + 1L],
                   c("retargetinglists.get", "audiencetargets.get"))
  expect_identical(demo$audience_example(api), result)
  expect_identical(api$log[endsWith(api$log, ".add")], api$lose_response)
})

test_that("если get не подтверждает запись, пример сохраняет неопределённость", {
  api <- demo$audience_fixture()
  original <- api$request
  api$request <- function(req) {
    if (req$body$data$method == "add") {
      api$log <- c(api$log, "retargetinglists.add")
      stop("timeout")
    }
    original(req)
  }
  expect_error(demo$audience_example(api), class = "yaf_write_unknown")
  expect_identical(api$log, c("dictionaries.get", "retargetinglists.get",
                              "retargetinglists.add", "retargetinglists.get"))
})
