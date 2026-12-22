test_that("отчёт запрашивает все кампании и опрашивает один reportId до готовности", {
  mock_env()
  requests <- list()
  waits <- numeric()
  local_mocked_bindings(yaf_sleep = function(seconds) waits <<- c(waits, seconds))
  httr2::local_mocked_responses(function(req) {
    requests[[length(requests) + 1L]] <<- req
    switch(length(requests),
      httr2::response_json(body = list(campaigns = list(list(id = "c1")),
                                      hasNextPage = TRUE, pageLastId = "next")),
      httr2::response_json(body = list(campaigns = list(list(id = "c2")))),
      httr2::response_json(body = list(reportId = "r-1")),
      httr2::response(status_code = 202L, headers = list("Retry-After" = "12")),
      httr2::response(status_code = 202L),
      httr2::response_json(body = list(
        type = "campaigns_publications_daily_stats",
        statistics = list(
          list(campaignId = "c1", publicationId = "a", mskDate = "2026-12-01",
               impressions = 100L, budget = 32.4, fullReads = 11L),
          list(campaignId = "c2", publicationId = "b", mskDate = "2026-12-02",
               impressions = 15L, extraMetric = 0.1)
        )
      ))
    )
  })

  stats <- yaf_pp_get_report("login", "p", as.Date("2026-12-01"), "2026-12-02",
                             report_type = "publications", traffic_source = "rsya",
                             max_tries = 3)
  expect_length(requests, 6)
  expect_equal(vapply(requests, httr2::req_get_method, ""),
               c("GET", "GET", "POST", "GET", "GET", "GET"))
  expect_equal(requests[[3]]$url,
               "https://promopages.yandex.ru/api/promo/v1/reports/campaigns-publications-daily-stats")
  expect_equal(requests[[3]]$body$data,
               list(publisherId = "p", campaignIds = list("c1", "c2"),
                    mskDateFrom = "2026-12-01", mskDateTo = "2026-12-02", trafficSource = "rsya"))
  expect_identical(vapply(requests[4:6], function(req) req$url, ""),
                   rep("https://promopages.yandex.ru/api/promo/v1/reports/r-1?format=json", 3))
  expect_equal(waits, c(12, 5))
  expect_equal(attr(stats, "report_id"), "r-1")
  expect_equal(stats$publisherId, c("p", "p"))
  expect_equal(stats$publicationId, c("a", "b"))
  expect_false("previewId" %in% names(stats))
  expect_identical(stats$mskDate, as.Date(c("2026-12-01", "2026-12-02")))
  expect_equal(stats$budget, c(32.4, NA_real_))
  expect_equal(stats$extraMetric, c(NA_real_, 0.1))
})

test_that("одна кампания передаётся массивом, обложки и общий отчёт различаются", {
  mock_env()
  posts <- list()
  httr2::local_mocked_responses(function(req) {
    if (httr2::req_get_method(req) == "POST") {
      posts[[length(posts) + 1L]] <<- req
      return(httr2::response_json(body = list(reportId = "R")))
    }
    if (length(posts) == 1L) {
      httr2::response_json(body = list(statistics = list(
        list(campaignId = "c", publicationId = "a", previewId = "cover",
             mskDate = "2026-12-03", clickouts = 0L)
      )))
    } else {
      httr2::response_json(body = list(statistics = list()))
    }
  })

  stats <- yaf_pp_get_report("login", "p", "2026-12-03", "2026-12-03",
                             report_type = "previews", campaign_ids = c(x = "c", "c"),
                             traffic_source = "ya_search")
  expect_match(posts[[1]]$url, "/reports/campaigns-previews-daily-stats$")
  json <- jsonlite::toJSON(posts[[1]]$body$data, auto_unbox = TRUE)
  expect_match(as.character(json), '"campaignIds":["c"]', fixed = TRUE)
  expect_equal(posts[[1]]$body$data$trafficSource, "ya_search")
  expect_equal(stats$previewId, "cover")
  expect_identical(stats$clickouts, 0)
  expect_identical(stats$budget, NA_real_)
  empty <- yaf_pp_get_report("login", "p", campaign_ids = "c")
  expect_length(posts, 2L)
  expect_match(posts[[2]]$url, "/reports/campaigns-daily-stats$")
  body <- posts[[2]]$body$data
  expect_equal(body$trafficSource, "total")
  expect_equal(as.numeric(as.Date(body$mskDateTo) - as.Date(body$mskDateFrom)), 6)
  expect_equal(nrow(empty), 0L)
  expect_false(any(c("publicationId", "previewId") %in% names(empty)))
  expect_s3_class(empty$mskDate, "Date")
  expect_equal(attr(empty, "report_id"), "R")
})

test_that("время ожидания ограничено, после последней проверки нет паузы", {
  mock_env()
  calls <- 0L
  waits <- numeric()
  local_mocked_bindings(yaf_sleep = function(seconds) waits <<- c(waits, seconds))
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    if (calls == 1L) return(httr2::response_json(body = list(reportId = "r42")))
    httr2::response(status_code = 202L)
  })
  expect_error(yaf_pp_get_report("login", "p", campaign_ids = "c", max_tries = 2),
               "r42.*2", class = "yaf_api_error")
  expect_equal(calls, 3L)
  expect_equal(waits, 5)
})

test_that("код 202 с reportId при создании не приводит к повторному POST", {
  mock_env()
  methods <- character()
  httr2::local_mocked_responses(function(req) {
    methods <<- c(methods, httr2::req_get_method(req))
    if (length(methods) == 1L) {
      return(httr2::response_json(status_code = 202L, body = list(reportId = "r1")))
    }
    httr2::response_json(body = list(statistics = list()))
  })
  expect_equal(nrow(yaf_pp_get_report("login", "p", campaign_ids = "c")), 0L)
  expect_identical(methods, c("POST", "GET"))
})

test_that("временные ошибки при чтении повторяются с учётом Retry-After", {
  mock_env()
  calls <- 0L
  waits <- numeric()
  local_mocked_bindings(yaf_sleep = function(seconds) waits <<- c(waits, seconds))
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    switch(calls,
      stop("timeout"),
      httr2::response(status_code = 502L),
      httr2::response(status_code = 429L, headers = list("Retry-After" = "50")),
      httr2::response_json(body = list(userPermissions = list()))
    )
  })
  res <- suppressMessages(yaf_pp_get_clients("login"))
  expect_equal(nrow(res), 0L)
  expect_equal(waits, c(1, 2, 50))
})

test_that("POST не дублируется после сетевого сбоя и ошибки сервера", {
  mock_env()
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    if (calls == 1L) stop("timeout")
    httr2::response(status_code = 503L)
  })
  expect_error(yaf_pp_get_report("login", "p", campaign_ids = "c"),
               "Сетевая", class = "yaf_api_error")
  expect_equal(calls, 1)
  expect_error(yaf_pp_get_report("login", "p", campaign_ids = "c"),
               "503", class = "yaf_api_error")
  expect_equal(calls, 2)
})

test_that("ошибки авторизации содержат код, детали и подсказку", {
  mock_env()
  status <- 403L
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(status_code = status, headers = list("X-Request-Id" = "req1"),
                         body = list(title = "Forbidden", detail = "Доступ запрещён"))
  })
  err <- tryCatch(yaf_pp_get_clients("login"), yaf_api_error = identity)
  expect_identical(err$service, "promopages")
  expect_equal(err$code, 403L)
  expect_equal(err$request_id, "req1")
  expect_match(conditionMessage(err), "Доступ запрещён.*promopages:api")
  expect_false(grepl("test-token", conditionMessage(err)))
  status <- 401L
  expect_error(yaf_pp_get_clients("login"), "401.*yaf_get_token", class = "yaf_api_error")
})

test_that("неполный ответ API не выдаётся за пустой отчёт или список", {
  mock_env()
  res <- httr2::response_json(body = list(unexpected = TRUE))
  httr2::local_mocked_responses(function(req) res)
  expect_error(yaf_pp_get_clients("login"), "userPermissions", class = "yaf_api_error")
  expect_error(yaf_pp_get_report("login", "p", campaign_ids = "x"),
               "reportId", class = "yaf_api_error")
  res <- httr2::response_json(body = list(reportId = "r"))
  expect_error(yaf_pp_get_report("login", "p", campaign_ids = "x"),
               "statistics", class = "yaf_api_error")
  res <- httr2::response_json(body = list(reportId = "r", statistics = list(
    list(campaignId = "x", mskDate = "2026-02-31"))))
  expect_error(yaf_pp_get_report("login", "p", campaign_ids = "x"),
               "дата", class = "yaf_api_error")
  res <- httr2::response_json(body = list(balances = list(list(balance = 1))))
  expect_error(yaf_pp_get_balance("login", "p"), "идентификатор", class = "yaf_api_error")
  res <- httr2::response(body = charToRaw("<html></html>"))
  expect_error(yaf_pp_get_balance("login", "p"), "JSON", class = "yaf_api_error")
})

test_that("аргументы проверяются до обращения к API", {
  local_mocked_bindings(get_yaf_token = function(login) stop("лишняя авторизация"))
  expect_error(yaf_pp_get_clients(""), "login")
  expect_error(yaf_pp_get_campaigns("login", c("p", "q")), "publisher_id")
  expect_error(yaf_pp_get_campaigns("login", "p", raw = NA), "raw")
  expect_error(yaf_pp_get_previews("login", "p", NA_character_), "campaign_ids")
  expect_error(yaf_pp_get_balance("login", "p,q"), "publisher_ids")
  expect_error(yaf_pp_get_report("login", "p", "2026-02-29"), "date_from")
  expect_error(yaf_pp_get_report("login", "p", "2026-12-10", "2026-12-09"), "date_to")
  expect_error(yaf_pp_get_report("login", "p", max_tries = 1.5), "max_tries")
  expect_error(yaf_pp_get_report("login", "p", campaign_ids = 1), "campaign_ids")
  expect_error(yaf_pp_get_report("login", "p", report_type = "unknown"), "campaigns")
  expect_error(yaf_pp_get_report("login", "p", traffic_source = "unknown"), "total")
})
