# Для полей long JSON требует целого числа. Преобразуем строку в integer64
# только на границе запроса. При переполнении bit64 может вернуть предел long.
yaf_long <- function(x, field, limit = 1L) {
  if (length(x) < 1L || length(x) > limit || !is.null(dim(x))) {
    if (limit == 1L) stop("\u0414\u043b\u044f ", field, " \u043d\u0443\u0436\u043d\u043e \u043e\u0434\u043d\u043e \u0437\u043d\u0430\u0447\u0435\u043d\u0438\u0435.", call. = FALSE)
    stop(sprintf("\u0414\u043b\u044f %s \u0443\u043a\u0430\u0436\u0438\u0442\u0435 \u043e\u0442 1 \u0434\u043e %d \u0437\u043d\u0430\u0447\u0435\u043d\u0438\u0439.", field, limit), call. = FALSE)
  }
  if (inherits(x, "integer64")) x <- as.character(x)
  if (is.numeric(x) && !is.object(x)) {
    if (any(!is.finite(x) | x != trunc(x) | abs(x) >= 2^53)) {
      stop(sprintf("\u0414\u043b\u044f %s \u043d\u0443\u0436\u043d\u044b \u0446\u0435\u043b\u044b\u0435 \u0447\u0438\u0441\u043b\u0430. \u0411\u043e\u043b\u044c\u0448\u0438\u0435 ID \u043f\u0435\u0440\u0435\u0434\u0430\u0439\u0442\u0435 \u0441\u0442\u0440\u043e\u043a\u0430\u043c\u0438.", field),
           call. = FALSE)
    }
    x <- sprintf("%.0f", x)
  }
  if (!is.character(x) || anyNA(x) || any(!grepl("^[1-9][0-9]{0,18}$", x))) {
    stop(sprintf("\u0414\u043b\u044f %s \u043d\u0443\u0436\u043d\u044b \u043f\u043e\u043b\u043e\u0436\u0438\u0442\u0435\u043b\u044c\u043d\u044b\u0435 \u0446\u0435\u043b\u044b\u0435 \u0447\u0438\u0441\u043b\u0430 \u0431\u0435\u0437 NA.", field), call. = FALSE)
  }
  value <- bit64::as.integer64(unname(x))
  if (anyNA(value) || any(as.character(value) != x)) {
    stop(sprintf("\u0417\u043d\u0430\u0447\u0435\u043d\u0438\u0435 %s \u0432\u043d\u0435 \u0434\u0438\u0430\u043f\u0430\u0437\u043e\u043d\u0430 long.", field), call. = FALSE)
  }
  value
}

yaf_choices <- function(x, field, allowed) {
  if (!is.character(x) || !is.null(dim(x)) || !length(x) || any(!x %in% allowed)) {
    stop(sprintf("\u0414\u043b\u044f %s \u0434\u043e\u043f\u0443\u0441\u0442\u0438\u043c\u044b %s.", field, paste(allowed, collapse = ", ")), call. = FALSE)
  }
  unname(unique(x))
}

yaf_read_rules <- function(rules) {
  lapply(rules, function(rule) {
    rule$Arguments <- lapply(rule$Arguments, function(arg) {
      arg$ExternalId <- yaf_id_text(arg$ExternalId)
      arg
    })
    rule
  })
}

# Фиксированная схема, включая пустую выборку и поля со значением null.
yaf_audience_table <- function(items, fields, units = attr(items, "units")) {
  columns <- lapply(fields, function(field) {
    values <- lapply(items, `[[`, field)
    switch(field,
      Rules = lapply(values, yaf_read_rules),
      AvailableForTargetsInAdGroupTypes = values,
      ContextBid = vapply(values, function(x) as.numeric(x %||% NA_real_), numeric(1)),
      vapply(values, yaf_id_text, character(1))
    )
  })
  out <- list2DF(stats::setNames(columns, fields))
  attr(out, "units") <- units
  out
}

#' Справочник интересов аудитории Яндекс Директа
#'
#' Загружает дерево [AudienceInterests](https://yandex.ru/dev/direct/doc/ru/dictionaries/get)
#' без постраничной выборки. Фильтр применяется после загрузки.
#'
#' @inheritParams yaf_get_regions
#' @param interest_type Вектор типов `SHORT_TERM`, `LONG_TERM`, `ANY`.
#'   `ANY` означает интерес за любой период. `NULL` возвращает все типы.
#' @return Таблица со строковыми полями `Id`, `InterestKey`, `ParentId`, `Name`,
#'   `Description`, `InterestType` и атрибутом `units`. В `ExternalId` правила
#'   передавайте готовый `Id`. Он уже включает префикс типа интереса.
#' @export
#' @examples
#' \dontrun{
#' interests <- yaf_get_audience_interests("my_login", interest_type = "SHORT_TERM")
#' }
yaf_get_audience_interests <- function(login, interest_type = NULL, token = NULL,
                                       timeout = yaf_default_timeout()) {
  if (!is.null(interest_type)) {
    interest_type <- yaf_choices(interest_type, "interest_type",
                                 c("SHORT_TERM", "LONG_TERM", "ANY"))
  }
  result <- yaf_api_call(login, "dictionaries", "get",
                         list(DictionaryNames = list("AudienceInterests")),
                         version = "v501", token = token, timeout = timeout)
  items <- result$AudienceInterests %||% list()
  if (!is.null(interest_type)) {
    items <- Filter(function(x) isTRUE(x$InterestType %in% interest_type), items)
  }
  fields <- c("Id", "InterestKey", "ParentId", "Name", "Description", "InterestType")
  yaf_audience_table(items, fields, attr(result, "units"))
}

#' Условия ретаргетинга и подбора аудитории
#'
#' Без фильтров [RetargetingLists.get](https://yandex.ru/dev/direct/doc/ru/retargetinglists/get)
#' возвращает все условия. При передаче нескольких фильтров они действуют одновременно.
#'
#' @inheritParams yaf_get_regions
#' @param ids Вектор из 1–10000 ID условий. Большие ID передавайте строками.
#'   Для чтения всех условий опустите аргумент. Явно переданные `NULL` и
#'   пустой вектор вызывают ошибку, чтобы не расширить выборку случайно.
#' @param types Вектор типов `AUDIENCE` и/или `RETARGETING`.
#' @return Таблица с полями `Id`, `Name`, `Description`, `Type`, `Rules`,
#'   `IsAvailable`, `Scope`, `AvailableForTargetsInAdGroupTypes` и атрибутом
#'   `units` последней страницы. `Id` и `ExternalId` хранятся строками.
#'   В списковом столбце `Rules` сохранены правила с массивами `Arguments`.
#'   Элемент `AvailableForTargetsInAdGroupTypes` содержит список `Items` либо `NULL`.
#' @export
#' @examples
#' \dontrun{
#' conditions <- yaf_get_retargeting_lists("my_login", types = "AUDIENCE")
#' }
yaf_get_retargeting_lists <- function(login, ids = NULL, types = NULL, token = NULL,
                                      timeout = yaf_default_timeout()) {
  criteria <- list()
  if (!missing(ids)) criteria$Ids <- as.list(yaf_long(ids, "Ids", 10000L))
  if (!is.null(types)) {
    criteria$Types <- as.list(yaf_choices(types, "Types", c("RETARGETING", "AUDIENCE")))
  }
  fields <- c("Id", "Name", "Description", "Type", "Rules", "IsAvailable", "Scope",
              "AvailableForTargetsInAdGroupTypes")
  params <- list(FieldNames = fields)
  if (length(criteria)) params$SelectionCriteria <- criteria
  items <- yaf_api_get(login, "retargetinglists", params, version = "v501",
                       token = token, timeout = timeout)
  yaf_audience_table(items, fields)
}

#' Условия нацеливания на аудиторию в группах объявлений
#'
#' Для [AudienceTargets.get](https://yandex.ru/dev/direct/doc/ru/audiencetargets/get)
#' нужен хотя бы один фильтр по ID. Несколько фильтров действуют одновременно.
#' Большие ID передавайте строками. Пропускайте ненужные фильтры по ID.
#' Явно переданные `NULL` и пустой вектор вызывают ошибку.
#'
#' @inheritParams yaf_get_regions
#' @param ids ID привязок (до 10000).
#' @param adgroup_ids ID групп (до 1000).
#' @param campaign_ids ID кампаний (до 100).
#' @param retargeting_list_ids ID условий (до 1000).
#' @param states Вектор состояний `ON` и/или `SUSPENDED`.
#'   По умолчанию возвращаются в том числе приостановленные привязки.
#' @return Таблица с полями `Id`, `CampaignId`, `AdGroupId`, `RetargetingListId`,
#'   `State`, `ContextBid`, `StrategyPriority` и атрибутом `units` последней
#'   страницы. ID хранятся строками, ставка выражена в миллионных долях валюты.
#' @export
#' @examples
#' \dontrun{
#' targets <- yaf_get_audience_targets("my_login", adgroup_ids = "9001")
#' }
yaf_get_audience_targets <- function(login, ids = NULL, adgroup_ids = NULL,
                                     campaign_ids = NULL, retargeting_list_ids = NULL,
                                     states = NULL, token = NULL, timeout = yaf_default_timeout()) {
  criteria <- list()
  if (!missing(ids)) criteria$Ids <- as.list(yaf_long(ids, "Ids", 10000L))
  if (!missing(adgroup_ids)) {
    criteria$AdGroupIds <- as.list(yaf_long(adgroup_ids, "AdGroupIds", 1000L))
  }
  if (!missing(campaign_ids)) {
    criteria$CampaignIds <- as.list(yaf_long(campaign_ids, "CampaignIds", 100L))
  }
  if (!missing(retargeting_list_ids)) {
    criteria$RetargetingListIds <- as.list(yaf_long(retargeting_list_ids, "RetargetingListIds", 1000L))
  }
  if (!length(criteria)) {
    stop("\u0423\u043a\u0430\u0436\u0438\u0442\u0435 \u0445\u043e\u0442\u044f \u0431\u044b \u043e\u0434\u0438\u043d \u0444\u0438\u043b\u044c\u0442\u0440 Ids, AdGroupIds, CampaignIds \u0438\u043b\u0438 RetargetingListIds.",
         call. = FALSE)
  }
  if (!is.null(states)) {
    criteria$States <- as.list(yaf_choices(states, "States", c("ON", "SUSPENDED")))
  }
  fields <- c("Id", "CampaignId", "AdGroupId", "RetargetingListId", "State",
              "ContextBid", "StrategyPriority")
  items <- yaf_api_get(login, "audiencetargets",
                       list(SelectionCriteria = criteria, FieldNames = fields),
                       version = "v501", token = token, timeout = timeout)
  yaf_audience_table(items, fields)
}
