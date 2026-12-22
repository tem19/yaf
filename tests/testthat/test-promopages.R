test_that("все запросы ПромоСтраниц учитывают явный токен и таймаут", {
  local_mocked_bindings(get_yaf_token = function(login) stop("Лишнее чтение RDS"))
  auth <- character()
  timeouts <- numeric()
  httr2::local_mocked_responses(function(req) {
    auth <<- c(auth, httr2::req_get_headers(req, "reveal")$Authorization)
    timeouts <<- c(timeouts, req$options$timeout_ms)
    httr2::response_json(body = list(
      userPermissions = list(), balances = list(), campaigns = list(list(id = "c")),
      reportId = "r", statistics = list()
    ))
  })
  old <- options(yaf.timeout = 9)
  on.exit(options(old), add = TRUE)
  yaf_pp_get_clients("login", token = "example")
  yaf_pp_get_balance("login", "p", token = "example", timeout = 8)
  yaf_pp_get_campaigns("login", "p", token = "example", timeout = 7)
  yaf_pp_get_publications("login", "p", token = "example", timeout = 6)
  yaf_pp_get_previews("login", "p", token = "example", timeout = 5)
  yaf_pp_get_report("login", "p", token = "example", timeout = 4)
  expect_equal(auth, rep("Bearer example", 8))
  expect_equal(timeouts, 1000 * c(9, 8, 7, 6, 5, 4, 4, 4))
})

test_that("кабинеты и баланс используют один OAuth-токен и строковые ID", {
  mock_env()
  requests <- list()
  httr2::local_mocked_responses(function(req) {
    requests[[length(requests) + 1L]] <<- req
    if (length(requests) == 1L) {
      httr2::response_json(body = list(userPermissions = list(
        list(publisher = list(id = "001", name = "Клиент", isDeleted = FALSE),
             canRead = TRUE, canWrite = FALSE),
        list(publisher = list(id = "p2", name = "Второй", logoUrl = "logo"),
             canRead = TRUE, canWrite = TRUE)
      )))
    } else {
      httr2::response_json(body = list(balances = list(
        list(publisherId = "001", balance = 12.75),
        list(publisherId = "p2", balance = 0)
      )))
    }
  })

  clients <- yaf_pp_get_clients("login")
  balances <- yaf_pp_get_balance("login", c(clients$publisherId, "001"))
  expect_equal(requests[[1]]$url, "https://promopages.yandex.ru/api/promo/v1/permissions/user")
  headers <- httr2::req_get_headers(requests[[1]], "reveal")
  expect_identical(headers$Authorization, "Bearer test-token")
  expect_null(headers[["Client-Login"]])
  expect_identical(clients$publisherId, c("001", "p2"))
  expect_identical(clients$canWrite, c(FALSE, TRUE))
  expect_identical(clients$logoUrl, c(NA_character_, "logo"))
  url <- httr2::url_parse(requests[[2]]$url)
  expect_equal(url$path, "/api/promo/v1/publishers/balances")
  expect_equal(url$query$publisherIds, "001,p2")
  expect_equal(balances, data.frame(publisherId = c("001", "p2"), balance = c(12.75, 0)))
})

test_that("страницы кампаний выгружаются по курсору, стратегия и таргетинг разворачиваются", {
  mock_env()
  urls <- list()
  httr2::local_mocked_responses(function(req) {
    url <- httr2::url_parse(req$url)
    urls[[length(urls) + 1L]] <<- url
    httr2::response_json(body = if (is.null(url$query$pageLastId)) {
      list(campaigns = list(list(id = "c1", title = "Тест", isArchived = TRUE,
                                 strategy = list(name = "full_read", fullReadCost = 2.3),
                                 targeting = list(os = list("ios", "android")),
                                 publications = list(list(id = "a")))),
           hasNextPage = TRUE, pageLastId = "abc.+/=")
    } else {
      list(campaigns = list(list(id = "c2")), hasNextPage = FALSE)
    })
  })
  campaigns <- yaf_pp_get_campaigns("login", "p")
  expect_length(urls, 2)
  expect_equal(urls[[1]]$path, "/api/promo/v1/campaigns")
  expect_equal(urls[[1]]$query, list(publisherId = "p", pageLimit = "200"))
  expect_equal(urls[[2]]$query$pageLastId, "abc.+/=")
  expect_identical(campaigns$campaignId, c("c1", "c2"))
  expect_identical(campaigns$publisherId, c("p", "p"))
  expect_equal(campaigns$strategy.fullReadCost, c(2.3, NA))
  expect_equal(campaigns$targeting.os, c("ios; android", NA))
  expect_false("publications" %in% names(campaigns))
})

test_that("при выборе по ID кампании запрашиваются по 200 без параметров страниц", {
  mock_env()
  queries <- list()
  httr2::local_mocked_responses(function(req) {
    query <- httr2::url_parse(req$url)$query
    queries[[length(queries) + 1L]] <<- query
    ids <- strsplit(query$campaignIds, ",", fixed = TRUE)[[1]]
    httr2::response_json(body = list(campaigns = lapply(ids, function(id) list(id = id))))
  })
  ids <- paste0("c", 1:201)
  res <- yaf_pp_get_campaigns("login", "p", c(ids, "c1"), raw = TRUE)
  expect_identical(vapply(res, function(x) x$id, ""), ids)
  expect_length(queries, 2)
  expect_equal(queries[[1]], list(publisherId = "p", campaignIds = paste(ids[1:200], collapse = ",")))
  expect_equal(queries[[2]], list(publisherId = "p", campaignIds = "c201"))
})

test_that("публикации и обложки сохраняют связи с кампаниями и признак удаления", {
  mock_env()
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(campaigns = list(
      list(id = "c1", publications = list(
        list(id = "a", title = "Статья", previews = list(
          list(id = "v1", title = "Первая", imageUrl = "url"),
          list(id = "v2", title = "Вторая", isDisabled = TRUE))),
        list(id = "b", isDeleted = TRUE, previews = list())
      )),
      list(id = "c2", publications = list(
        list(id = "a", title = "Статья", previews = list(list(id = "v3")))
      )),
      list(id = "c3")
    )))
  })
  articles <- yaf_pp_get_publications("login", "p")
  expect_identical(articles$campaignId, c("c1", "c1", "c2"))
  expect_identical(articles$publicationId, c("a", "b", "a"))
  expect_identical(articles$isDeleted, c(NA, TRUE, NA))
  expect_false("previews" %in% names(articles))
  covers <- yaf_pp_get_previews("login", "p")
  expect_identical(covers$previewId, c("v1", "v2", "v3"))
  expect_identical(covers$publicationId, rep("a", 3))
  expect_identical(covers$campaignId, c("c1", "c1", "c2"))
  expect_identical(covers$imageUrl, c("url", NA_character_, NA_character_))
  expect_identical(covers$isDisabled, c(NA, TRUE, NA))
  raw <- yaf_pp_get_campaigns("login", "p", raw = TRUE)
  expect_equal(raw[[1]]$publications[[1]]$previews[[1]]$id, "v1")
})

test_that("пустые результаты сохраняют ключи, пустой список ID не вызывает API", {
  mock_env()
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    httr2::response_json(body = list(userPermissions = list(), campaigns = list()))
  })
  expect_identical(yaf_pp_get_clients("login")$publisherId, character())
  expect_identical(yaf_pp_get_campaigns("login", "p")$campaignId, character())
  expect_identical(yaf_pp_get_publications("login", "p")$publicationId, character())
  expect_identical(yaf_pp_get_previews("login", "p")$previewId, character())
  expect_identical(yaf_pp_get_report("login", "p")$mskDate, as.Date(character()))
  expect_equal(calls, 5L)
  expect_equal(nrow(yaf_pp_get_balance("login", character())), 0L)
  expect_equal(nrow(yaf_pp_get_campaigns("login", "p", character())), 0L)
  expect_equal(nrow(yaf_pp_get_report("login", "p", campaign_ids = character())), 0L)
  expect_equal(calls, 5L)
})

test_that("повторяющийся или отсутствующий курсор прерывает загрузку", {
  mock_env()
  cursor <- "same"
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    if (calls > 3L) stop("слишком много запросов")
    httr2::response_json(body = list(campaigns = list(list(id = "c")),
                                    hasNextPage = TRUE, pageLastId = cursor))
  })
  expect_error(yaf_pp_get_campaigns("login", "p"), "pageLastId", class = "yaf_api_error")
  expect_equal(calls, 2L)
  cursor <- ""
  expect_error(yaf_pp_get_campaigns("login", "p"), "pageLastId", class = "yaf_api_error")
  expect_equal(calls, 3L)
})
