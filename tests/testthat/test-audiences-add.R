interest_list <- function(ids = "102499001182", operator = "ANY") {
  arguments <- lapply(ids, function(id) list(ExternalId = id))
  list(Name = "Air", Type = "AUDIENCE", Rules = list(list(Operator = operator, Arguments = arguments)))
}

target_pair <- function(group = "9001", id = "7001") {
  list(AdGroupId = group, RetargetingListId = id)
}

test_that("два запроса add передают готовый ID интереса и ID условия ровно один раз", {
  local_mocked_bindings(get_yaf_token = function(login) stop("чтение токена"))
  requests <- list()
  httr2::local_mocked_responses(function(req) {
    requests[[length(requests) + 1L]] <<- req
    if (length(requests) == 1L) {
      audience_response('{"result":{"AddResults":[{"Id":7001}]}}')
    } else {
      audience_response('{"result":{"AddResults":[{"Id":9223372036854775807}]}}', "5/94/100")
    }
  })
  one <- interest_list(c(ticket = "102499001182"))
  names(one$Rules) <- "first"
  added <- yaf_add_retargeting_lists("client", list(air = one), token = "fake", timeout = 9)
  linked <- yaf_add_audience_targets("client", list(target_pair(id = added$Id)), token = "fake", timeout = 9)
  expect_length(requests, 2L)
  expect_identical(requests[[1]]$url, "https://api.direct.yandex.com/json/v501/retargetinglists")
  expect_identical(requests[[2]]$url, "https://api.direct.yandex.com/json/v501/audiencetargets")
  for (req in requests) {
    headers <- httr2::req_get_headers(req, "reveal")
    expect_identical(headers$Authorization, "Bearer fake")
    expect_identical(headers[["Client-Login"]], "client")
    expect_equal(req$options$timeout_ms, 9000)
  }
  expect_identical(audience_json(requests[[1]]), paste0(
    '{"method":"add","params":{"RetargetingLists":[{"Name":"Air","Type":"AUDIENCE",',
    '"Rules":[{"Operator":"ANY","Arguments":[{"ExternalId":102499001182}]}]}]}}'
  ))
  expect_identical(audience_json(requests[[2]]),
                   '{"method":"add","params":{"AudienceTargets":[{"AdGroupId":9001,"RetargetingListId":7001}]}}')
  expect_identical(added$Id, "7001")
  expect_identical(linked$Id, "9223372036854775807")
  expect_equal(attr(added, "units"), c(spent = 2, rest = 99, limit = 100))
  expect_equal(attr(linked, "units"), c(spent = 5, rest = 94, limit = 100))
})

test_that("десять интересов остаются в одном ANY, у RETARGETING сохраняются правила и сроки", {
  bodies <- character()
  httr2::local_mocked_responses(function(req) {
    bodies <<- c(bodies, audience_json(req))
    audience_response('{"result":{"AddResults":[{"Id":123}]}}')
  })
  ids <- 102499001181:102499001190
  yaf_add_retargeting_lists("login", list(interest_list(ids)), token = "fake")
  rules <- jsonlite::parse_json(bodies[[1]])$params$RetargetingLists[[1]]$Rules
  expect_length(rules, 1)
  expect_identical(rules[[1]]$Operator, "ANY")
  expect_identical(vapply(rules[[1]]$Arguments, `[[`, numeric(1), "ExternalId"), ids)

  retarget <- list(Name = "Sale", Description = "Goal and segment", Type = "RETARGETING", Rules = list(
    list(Operator = "ALL", Arguments = list(list(ExternalId = "9007199254740993", MembershipLifeSpan = 540))),
    list(Operator = "NONE", Arguments = list(list(ExternalId = 24)))
  ))
  yaf_add_retargeting_lists("login", list(retarget), token = "fake")
  expect_identical(bodies[[2]], paste0(
    '{"method":"add","params":{"RetargetingLists":[{"Name":"Sale","Type":"RETARGETING",',
    '"Description":"Goal and segment","Rules":[{"Operator":"ALL","Arguments":',
    '[{"ExternalId":9007199254740993,"MembershipLifeSpan":540}]},',
    '{"Operator":"NONE","Arguments":[{"ExternalId":24}]}]}]}}'
  ))
  target <- c(target_pair("9007199254740993", "10000000000"),
              list(ContextBid = "5000000000", StrategyPriority = "HIGH"))
  yaf_add_audience_targets("login", list(target), token = "fake")
  expect_identical(bodies[[3]], paste0(
    '{"method":"add","params":{"AudienceTargets":[{"AdGroupId":9007199254740993,',
    '"RetargetingListId":10000000000,"ContextBid":5000000000,"StrategyPriority":"HIGH"}]}}'
  ))
})

test_that("ошибки во входных объектах обнаруживаются до первой записи", {
  mock_env()
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    stop("запрос запрещён")
  })
  add <- function(x) yaf_add_retargeting_lists("login", list(x))
  expect_error(add(interest_list(102499001181:102499001191)), "Arguments.*10")
  expect_error(add(interest_list(character())), "Arguments")
  expect_error(add(interest_list(rep("102499001182", 2))), "различными")
  expect_error(add(interest_list("2499001182")), "SHORT_TERM")
  expect_error(add(interest_list("202499001182")), "SHORT_TERM")
  expect_error(add(interest_list(c("102499001182", "302499001182"))), "SHORT_TERM")
  expect_error(add(interest_list(operator = "ALL")), "ANY")
  two <- interest_list()
  two$Rules <- rep(two$Rules, 2)
  expect_error(add(two), "Rules")
  expect_error(add(interest_list()[-2]), "Type")
  expect_error(add(interest_list()[-1]), "Name")
  expect_error(add(list(Name = "", Type = "AUDIENCE", Rules = list())), "Name")
  expect_error(add(list(Name = "test", Type = "RETARGETING", Rules = list(
    list(Operator = "ANY", Arguments = list(list(ExternalId = 1, MembershipLifeSpan = 541)))
  ))), "MembershipLifeSpan")

  link <- function(x) yaf_add_audience_targets("login", list(x))
  expect_error(link(list(AdGroupId = 1)), "RetargetingListId")
  expect_error(link(list(RetargetingListId = 1)), "AdGroupId")
  expect_error(link(c(target_pair(), list(InterestId = 1))), "InterestId")
  expect_error(link(c(target_pair(), list(StrategyPriority = "MAX"))), "StrategyPriority")
  expect_error(link(c(target_pair(), list(ContextBid = 1.5))), "ContextBid")
  expect_error(link(target_pair(id = c(1, 2))), "RetargetingListId")
  batch <- c(rep(list(target_pair()), 1000), list(target_pair(id = NA)))
  expect_error(yaf_add_audience_targets("login", batch), "RetargetingListId")
  expect_equal(nrow(yaf_add_audience_targets("login", list())), 0)
  expect_equal(nrow(yaf_add_retargeting_lists("login", list())), 0)
  expect_equal(calls, 0)
})

test_that("результаты по объектам сохраняют порядок, все коды и ID с предупреждением", {
  httr2::local_mocked_responses(function(req) {
    audience_response('{"result":{"AddResults":[
      {"Id":10000000000},
      {"Errors":[{"Code":5005,"Message":"Bad","Details":"secret.value"},{"Code":42,"Message":"Bad name"}]},
      {"Id":9007199254740993,"Warnings":[{"Code":10164,"Message":"Exists secret.value"}]}]}}')
  })
  out <- yaf_add_retargeting_lists("login", rep(list(interest_list()), 3), token = "secret.value")
  expect_named(out, c("Id", "Errors", "Warnings"))
  expect_identical(out$Id, c("10000000000", NA_character_, "9007199254740993"))
  expect_identical(out$Errors, c(NA, "5005: Bad ([REDACTED]); 42: Bad name", NA))
  expect_identical(out$Warnings, c(NA, NA, "10164: Exists [REDACTED]"))
})

test_that("условия разбиваются по 1000, ответ последней части задаёт units", {
  sizes <- integer()
  httr2::local_mocked_responses(function(req) {
    lists <- req$body$data$params$RetargetingLists
    sizes <<- c(sizes, length(lists))
    httr2::response_json(headers = list(Units = paste0(length(lists), "/20/30")),
                         body = list(result = list(AddResults = lapply(lists, function(x) {
                           list(Id = as.numeric(x$Name))
                         }))))
  })
  items <- lapply(1:1001, function(i) {
    x <- interest_list()
    x$Name <- as.character(i)
    x
  })
  out <- yaf_add_retargeting_lists("login", items, token = "fake")
  expect_equal(sizes, c(1000, 1))
  expect_identical(out$Id, as.character(1:1001))
  expect_equal(attr(out, "units"), c(spent = 1, rest = 20, limit = 30))
})

test_that("при отказе и обрыве связи во второй части можно восстановить результат первой", {
  mock_env()
  for (lost in c(FALSE, TRUE)) {
    sizes <- integer()
    httr2::local_mocked_responses(function(req) {
      targets <- req$body$data$params$AudienceTargets
      sizes <<- c(sizes, length(targets))
      if (length(sizes) == 1) {
        results <- lapply(targets, function(x) list(Id = as.integer(x$AdGroupId)))
        return(httr2::response_json(headers = list(Units = "10/20/30"),
                                    body = list(result = list(AddResults = results))))
      }
      if (lost) stop("timeout with Bearer secret.value")
      audience_response('{"error":{"error_code":8000,"error_string":"denied secret.value","request_id":"r2"}}')
    })
    err <- tryCatch(yaf_add_audience_targets("login", lapply(1:2001, target_pair), token = "secret.value"),
                    yaf_api_error = identity)
    expect_s3_class(err, "yaf_api_error")
    expect_identical(inherits(err, "yaf_write_unknown"), lost)
    expect_equal(sizes, c(1000, 1000))
    expect_identical(err$partial_results$Id, as.character(1:1000))
    expect_equal(attr(err$partial_results, "units"), c(spent = 10, rest = 20, limit = 30))
    expect_identical(err$batch_indices, 1001:2000)
    expect_false(grepl("secret.value", conditionMessage(err), fixed = TRUE))
    if (!lost) {
      expect_identical(err$code, 8000L)
      expect_identical(err$request_id, "r2")
    }
  }
})

test_that("таймаут, HTTP 5xx и неполный ответ не приводят к слепому повтору add", {
  mock_env()
  responses <- list(
    httr2::response_json(status_code = 408),
    httr2::response_json(status_code = 503, body = list(error = list(error_code = 52))),
    audience_response("broken secret.value"),
    audience_response("{}"),
    audience_response('{"result":{}}'),
    audience_response('{"result":{"AddResults":[]}}'),
    audience_response('{"result":{"AddResults":[{},{}]}}'),
    audience_response('{"result":{"AddResults":[{}]}}')
  )
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    responses[[i]]
  })
  for (i in seq_along(responses)) {
    err <- tryCatch(yaf_add_retargeting_lists("login", list(interest_list()), token = "secret.value"),
                    yaf_write_unknown = identity)
    expect_identical(err$batch_indices, 1L)
    expect_equal(nrow(err$partial_results), 0)
    expect_false(grepl("secret.value", conditionMessage(err), fixed = TRUE))
    expect_equal(calls, i)
  }
})

test_that("при явном временном отказе сохраняются код и номер запроса", {
  mock_env()
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    audience_response('{"error":{"error_code":52,"error_string":"busy","request_id":"r52"}}')
  })
  err <- tryCatch(suppressMessages(yaf_add_audience_targets("login", list(target_pair()))),
                  yaf_api_error = identity)
  expect_equal(calls, 6L)
  expect_false(inherits(err, "yaf_write_unknown"))
  expect_identical(err$code, 52L)
  expect_identical(err$request_id, "r52")
  expect_identical(err$batch_indices, 1L)
})
