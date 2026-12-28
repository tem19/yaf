test_that("справочник и текущие привязки читаются через v501 без записи и входа", {
  local_mocked_bindings(get_yaf_token = function(login) stop("чтение токена"))
  requests <- list()
  httr2::local_mocked_responses(function(req) {
    requests[[length(requests) + 1L]] <<- req
    switch(basename(req$url),
      dictionaries = audience_response('{"result":{"AudienceInterests":[
        {"Id":300000000000,"InterestKey":100,"ParentId":null,"Name":"Travel","InterestType":"ANY"},
        {"Id":102499001182,"InterestKey":2499001182,"ParentId":300000000000,"Name":"Air","Description":"Tickets","InterestType":"SHORT_TERM"},
        {"Id":202499001182,"InterestKey":2499001182,"ParentId":300000000000,"Name":"Air","InterestType":"LONG_TERM"}]}}'),
      retargetinglists = audience_response('{"result":{"RetargetingLists":[
        {"Id":7001,"Type":"AUDIENCE","Name":"Air","IsAvailable":"YES","Scope":"FOR_TARGETS_ONLY",
         "Rules":[{"Operator":"ANY","Arguments":[{"ExternalId":102499001182}]}],
         "AvailableForTargetsInAdGroupTypes":{"Items":["UNIFIED_AD_GROUP"]}},
        {"Id":7002,"Type":"RETARGETING","Name":"Visits","IsAvailable":"NO","Scope":"FOR_ADJUSTMENTS_ONLY",
         "Rules":[{"Operator":"ALL","Arguments":[{"MembershipLifeSpan":30,"ExternalId":9223372036854775807},{"ExternalId":42}]},
                  {"Operator":"NONE","Arguments":[{"ExternalId":7}]}],"AvailableForTargetsInAdGroupTypes":null}]}}'),
      audiencetargets = audience_response('{"result":{"AudienceTargets":[
        {"Id":9007199254740993,"CampaignId":10000000000,"AdGroupId":9001,"RetargetingListId":7001,
         "State":"SUSPENDED","ContextBid":3000000000,"StrategyPriority":"HIGH"}]}}')
    )
  })
  tree <- yaf_get_audience_interests("client", token = "fake", timeout = 8)
  short <- yaf_get_audience_interests("client", "SHORT_TERM", token = "fake", timeout = 8)
  any_term <- yaf_get_audience_interests("client", "ANY", token = "fake", timeout = 8)
  lists <- yaf_get_retargeting_lists("client", token = "fake", timeout = 8)
  targets <- yaf_get_audience_targets("client", adgroup_ids = "9001", token = "fake", timeout = 8)

  expect_identical(tree$Id, c("300000000000", "102499001182", "202499001182"))
  expect_identical(tree$ParentId, c(NA_character_, "300000000000", "300000000000"))
  expect_identical(short$InterestKey, "2499001182")
  expect_identical(short$Id, "102499001182")
  expect_identical(any_term$Id, "300000000000")
  expect_identical(lists$Name[match(targets$RetargetingListId, lists$Id)], "Air")
  expect_identical(lists$Rules[[1]][[1]]$Arguments[[1]]$ExternalId, short$Id)
  expect_identical(lists$Rules[[2]][[1]]$Arguments, list(
    list(MembershipLifeSpan = 30L, ExternalId = "9223372036854775807"), list(ExternalId = "42")
  ))
  expect_identical(lists$Rules[[2]][[2]]$Operator, "NONE")
  expect_identical(lists$AvailableForTargetsInAdGroupTypes, list(list(Items = list("UNIFIED_AD_GROUP")), NULL))
  expect_identical(targets$Id, "9007199254740993")
  expect_identical(targets$CampaignId, "10000000000")
  expect_identical(targets$AdGroupId, "9001")
  expect_identical(targets$State, "SUSPENDED")
  expect_equal(targets$ContextBid, 3000000000)
  expect_identical(targets$StrategyPriority, "HIGH")
  for (x in list(tree, short, lists, targets)) {
    expect_equal(attr(x, "units"), c(spent = 2, rest = 99, limit = 100))
  }
  expect_length(requests, 5)
  for (req in requests) {
    expect_identical(req$body$data$method, "get")
    expect_true(startsWith(req$url, "https://api.direct.yandex.com/json/v501/"))
    headers <- httr2::req_get_headers(req, "reveal")
    expect_identical(headers$Authorization, "Bearer fake")
    expect_identical(headers[["Client-Login"]], "client")
    expect_equal(req$options$timeout_ms, 8000)
  }
  expect_identical(audience_json(requests[[1]]),
                   '{"method":"get","params":{"DictionaryNames":["AudienceInterests"]}}')
  expect_null(requests[[4]]$body$data$params$SelectionCriteria)
  expect_identical(unlist(requests[[4]]$body$data$params$FieldNames), names(lists))
  expect_identical(unlist(requests[[5]]$body$data$params$FieldNames), names(targets))
})

test_that("фильтры совместимы и сохраняют тип long на каждой странице", {
  bodies <- character()
  httr2::local_mocked_responses(function(req) {
    p <- req$body$data$params
    bodies <<- c(bodies, audience_json(req))
    field <- if (basename(req$url) == "retargetinglists") "RetargetingLists" else "AudienceTargets"
    if (p$Page$Offset == 0) {
      audience_response(sprintf('{"result":{"%s":[{"Id":1}],"LimitedBy":7}}', field))
    } else {
      audience_response(sprintf('{"result":{"%s":[{"Id":2}]}}', field), "3/96/100")
    }
  })
  a <- yaf_get_retargeting_lists("login", ids = "9223372036854775807", types = "AUDIENCE", token = "fake")
  b <- yaf_get_audience_targets("login", ids = "9007199254740993", adgroup_ids = c(1, 2),
                                campaign_ids = 3, retargeting_list_ids = "7001",
                                states = "SUSPENDED", token = "fake")
  for (x in list(a, b)) {
    expect_identical(x$Id, c("1", "2"))
    expect_equal(attr(x, "units"), c(spent = 3, rest = 96, limit = 100))
  }
  expect_length(bodies, 4)
  expect_true(all(grepl('"SelectionCriteria":{"Ids":[9223372036854775807],"Types":["AUDIENCE"]}',
                        bodies[1:2], fixed = TRUE)))
  expect_true(all(grepl(paste0('"SelectionCriteria":{"Ids":[9007199254740993],"AdGroupIds":[1,2],',
                               '"CampaignIds":[3],"RetargetingListIds":[7001],"States":["SUSPENDED"]}'),
                        bodies[3:4], fixed = TRUE)))
  expect_true(all(grepl('"Page":{"Limit":10000,"Offset":7}', bodies[c(2, 4)], fixed = TRUE)))
})

test_that("пустые ответы сохраняют схему и units", {
  mock_env()
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(headers = list(Units = "1/2/3"), body = list(result = list()))
  })
  tree <- yaf_get_audience_interests("login")
  lists <- yaf_get_retargeting_lists("login")
  targets <- yaf_get_audience_targets("login", retargeting_list_ids = 7)
  expect_named(tree, c("Id", "InterestKey", "ParentId", "Name", "Description", "InterestType"))
  expect_named(lists, c("Id", "Name", "Description", "Type", "Rules", "IsAvailable", "Scope",
                        "AvailableForTargetsInAdGroupTypes"))
  expect_named(targets, c("Id", "CampaignId", "AdGroupId", "RetargetingListId", "State",
                          "ContextBid", "StrategyPriority"))
  for (x in list(tree, lists, targets)) {
    expect_equal(nrow(x), 0)
    expect_type(x$Id, "character")
    expect_equal(attr(x, "units"), c(spent = 1, rest = 2, limit = 3))
  }
  expect_type(lists$Rules, "list")
  expect_type(targets$ContextBid, "double")
})

test_that("пустые и неверные фильтры не запускают чтение", {
  calls <- 0L
  mock_env()
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    httr2::response_json(body = list(result = list()))
  })
  expect_error(yaf_get_audience_interests("login", "SHORT"), "interest_type")
  expect_error(yaf_get_retargeting_lists("login", types = character()), "Types")
  expect_error(yaf_get_retargeting_lists("login", ids = character()), "Ids")
  expect_error(yaf_get_retargeting_lists("login", ids = list()$Id), "Ids")
  expect_error(yaf_get_audience_targets("login", states = "ON"), "Ids")
  expect_error(yaf_get_audience_targets("login", ids = 1, states = "UNKNOWN"), "States")
  expect_error(yaf_get_audience_targets("login", ids = 1, adgroup_ids = numeric()), "AdGroupIds")
  expect_error(yaf_get_audience_targets("login", adgroup_ids = 1, retargeting_list_ids = NULL),
               "RetargetingListIds")
  expect_error(yaf_get_audience_targets("login", campaign_ids = 1:101), "CampaignIds")
  for (id in list("9223372036854775808", 2^53, NA, -1, 0, 0.1, "", "1e10", "1.5", "x")) {
    expect_error(yaf_get_audience_targets("login", ids = id), "Ids")
  }
  expect_equal(calls, 0L)
})

test_that("LimitedBy без прогресса останавливает чтение", {
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    audience_response('{"result":{"AudienceTargets":[],"LimitedBy":10}}')
  })
  expect_error(yaf_get_audience_targets("login", campaign_ids = 42, token = "fake"),
               "LimitedBy", class = "yaf_api_error")
  expect_equal(calls, 2L)
})

test_that("ошибки чтения и сообщения о повторе скрывают OAuth-токен", {
  mock_env()
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    if (calls == 1L) stop("Bearer private.example {token}")
    audience_response('{"error":{"error_code":53,"error_string":"private.example","request_id":"private.example"}}')
  })
  logged <- capture.output({
    err <- tryCatch(yaf_get_audience_interests("login", token = "private.example"),
                    yaf_api_error = identity)
  }, type = "message")
  expect_identical(err$code, 53L)
  expect_false(any(grepl("private.example", c(logged, conditionMessage(err), err$request_id), fixed = TRUE)))
})

test_that("невалидный ответ и значение LimitedBy не раскрывают секрет", {
  for (body in c("private.value", '{"result":{"RetargetingLists":[],"LimitedBy":"private.value"}}')) {
    httr2::local_mocked_responses(function(req) audience_response(body))
    err <- tryCatch(yaf_get_retargeting_lists("login", token = "private.value"),
                    yaf_api_error = identity)
    expect_s3_class(err, "yaf_api_error")
    expect_false(grepl("private.value", conditionMessage(err), fixed = TRUE))
  }
})
