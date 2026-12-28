# Проверяем все объекты до первой записи. Снимаем имена у массивов, иначе
# список, полученный, например, из именованного вектора, уйдёт объектом JSON.
yaf_audience_array <- function(x, field, min_size = 1L, max_size = Inf) {
  if (!is.list(x) || !is.null(dim(x))) {
    stop("\u041f\u0435\u0440\u0435\u0434\u0430\u0439\u0442\u0435 ", field, " \u0441\u043f\u0438\u0441\u043a\u043e\u043c \u043e\u0431\u044a\u0435\u043a\u0442\u043e\u0432.", call. = FALSE)
  }
  if (length(x) < min_size || length(x) > max_size) {
    if (max_size == 1L) stop("\u0412 Rules \u043d\u0443\u0436\u043d\u043e \u0440\u043e\u0432\u043d\u043e \u043e\u0434\u043d\u043e \u043f\u0440\u0430\u0432\u0438\u043b\u043e ANY.", call. = FALSE)
    stop(sprintf("\u0412 %s \u0434\u043e\u043b\u0436\u043d\u043e \u0431\u044b\u0442\u044c \u043e\u0442 %d \u0434\u043e %d \u043e\u0431\u044a\u0435\u043a\u0442\u043e\u0432. \u041f\u043e\u043b\u0443\u0447\u0435\u043d\u043e %d.",
                 field, min_size, max_size, length(x)), call. = FALSE)
  }
  unname(x)
}

yaf_audience_fields <- function(x, required, optional = character()) {
  if (!is.list(x) || is.data.frame(x) || anyDuplicated(names(x)) ||
      !all(required %in% names(x))) {
    stop("\u041d\u0443\u0436\u0435\u043d \u043e\u0431\u044a\u0435\u043a\u0442 \u0441 \u043f\u043e\u043b\u044f\u043c\u0438 ", paste(required, collapse = ", "), ".", call. = FALSE)
  }
  extra <- setdiff(names(x), c(required, optional))
  if (length(extra)) {
    stop("\u041e\u0431\u044a\u0435\u043a\u0442 \u043d\u0435 \u043f\u043e\u0434\u0434\u0435\u0440\u0436\u0438\u0432\u0430\u0435\u0442 \u043f\u043e\u043b\u044f ", paste(extra, collapse = ", "), ".", call. = FALSE)
  }
}

yaf_choice <- function(x, field, allowed) {
  if (length(x) != 1L) stop("\u0414\u043b\u044f ", field, " \u043d\u0443\u0436\u043d\u043e \u043e\u0434\u043d\u043e \u0437\u043d\u0430\u0447\u0435\u043d\u0438\u0435.", call. = FALSE)
  yaf_choices(x, field, allowed)
}

yaf_retargeting_rule <- function(rule, audience, interest_type) {
  yaf_audience_fields(rule, c("Operator", "Arguments"))
  operators <- if (audience) "ANY" else c("ALL", "ANY", "NONE")
  op <- yaf_choice(rule$Operator, "Operator", operators)
  args <- yaf_audience_array(rule$Arguments, "Arguments", 1L, if (audience) 10L else 250L)
  args <- lapply(args, function(arg) {
    yaf_audience_fields(arg, "ExternalId", if (!audience) "MembershipLifeSpan")
    result <- list(ExternalId = yaf_long(arg$ExternalId, "ExternalId"))
    if (!is.null(arg$MembershipLifeSpan)) {
      days <- yaf_long(arg$MembershipLifeSpan, "MembershipLifeSpan")
      if (days > 540) stop("\u0423\u043a\u0430\u0436\u0438\u0442\u0435 MembershipLifeSpan \u043e\u0442 1 \u0434\u043e 540 \u0434\u043d\u0435\u0439.", call. = FALSE)
      result$MembershipLifeSpan <- as.integer(days)
    }
    result
  })
  if (audience) {
    ids <- vapply(args, function(arg) as.character(arg$ExternalId), character(1))
    prefix <- switch(interest_type, SHORT_TERM = "10", LONG_TERM = "20", ANY = "30")
    if (any(nchar(ids) <= 2L | !startsWith(ids, prefix))) {
      stop("\u0414\u043b\u044f ExternalId \u043d\u0443\u0436\u0435\u043d \u0433\u043e\u0442\u043e\u0432\u044b\u0439 Id \u0438\u043d\u0442\u0435\u0440\u0435\u0441\u0430 ", interest_type,
           " \u0438\u0437 AudienceInterests.", call. = FALSE)
    }
    if (anyDuplicated(ids)) stop("ExternalId \u0438\u043d\u0442\u0435\u0440\u0435\u0441\u043e\u0432 \u0434\u043e\u043b\u0436\u043d\u044b \u0431\u044b\u0442\u044c \u0440\u0430\u0437\u043b\u0438\u0447\u043d\u044b\u043c\u0438.", call. = FALSE)
  }
  list(Operator = op, Arguments = args)
}

yaf_retargeting_list <- function(item, interest_type) {
  yaf_audience_fields(item, c("Name", "Type", "Rules"), "Description")
  type <- yaf_choice(item$Type, "Type", c("AUDIENCE", "RETARGETING"))
  if (!is.character(item$Name) || !is.null(dim(item$Name)) || length(item$Name) != 1L ||
      is.na(item$Name) || !nzchar(trimws(item$Name)) || nchar(item$Name) > 250L) {
    stop("\u0412 \u043f\u043e\u043b\u0435 Name \u0443\u043a\u0430\u0436\u0438\u0442\u0435 \u043d\u0430\u0437\u0432\u0430\u043d\u0438\u0435 \u0434\u043b\u0438\u043d\u043e\u0439 \u0434\u043e 250 \u0441\u0438\u043c\u0432\u043e\u043b\u043e\u0432.", call. = FALSE)
  }
  out <- list(Name = unname(item$Name), Type = type)
  if (!is.null(item$Description)) {
    desc <- item$Description
    if (!is.character(desc) || !is.null(dim(desc)) || length(desc) != 1L ||
        is.na(desc) || nchar(desc) > 4096L) {
      stop("\u0412 \u043f\u043e\u043b\u0435 Description \u0443\u043a\u0430\u0436\u0438\u0442\u0435 \u0441\u0442\u0440\u043e\u043a\u0443 \u0434\u043b\u0438\u043d\u043e\u0439 \u0434\u043e 4096 \u0441\u0438\u043c\u0432\u043e\u043b\u043e\u0432.", call. = FALSE)
    }
    out$Description <- unname(desc)
  }
  audience <- type == "AUDIENCE"
  rules <- yaf_audience_array(item$Rules, "Rules", 1L, if (audience) 1L else 50L)
  out$Rules <- lapply(rules, yaf_retargeting_rule, audience = audience, interest_type = interest_type)
  out
}

#' Создание условий по интересам или целям и сегментам
#'
#' Вызывает [RetargetingLists.add](https://yandex.ru/dev/direct/doc/ru/retargetinglists/add)
#' через v501. Все объекты проверяются до первого запроса.
#'
#' Для `AUDIENCE` передайте одно правило с `Operator = "ANY"` и 1–10 различными
#' интересами одного типа. Каждый `Arguments[[i]]$ExternalId` берётся из
#' `Id` [yaf_get_audience_interests()] без изменения. Сверьте `InterestType`
#' в справочнике. Функция проверяет префикс ID без запроса к справочнику.
#' Несколько правил означали бы одновременное выполнение всех условий.
#'
#' Для `RETARGETING` передайте 1–50 правил с оператором `ALL`, `ANY` или `NONE`.
#' В каждом правиле допустимо 1–250 аргументов с `ExternalId` цели или сегмента.
#' Для цели Метрики укажите `MembershipLifeSpan` от 1 до 540 дней.
#'
#' @inheritParams yaf_get_regions
#' @param retargeting_lists Список объектов с обязательными полями `Name`,
#'   `Type`, `Rules` и необязательным `Description`. Массивы `Rules` и
#'   `Arguments` задавайте списками объектов, даже при одном элементе.
#' @param interest_type Тип интереса для объектов `AUDIENCE`. По умолчанию
#'   `SHORT_TERM` для ЕПК в РСЯ. Для других сценариев доступны `LONG_TERM` и `ANY`.
#' @return Таблица `Id` (строка), `Errors`, `Warnings` в порядке входных объектов.
#'   Уведомления содержат коды и текст. Предупреждение может сопровождать ID
#'   существующего объекта. Атрибут `units` относится к последнему запросу.
#'   По 1000 объектов в запросе. При ошибке запроса см. `partial_results` и
#'   `batch_indices` в [yaf_api_add()]. После `yaf_write_unknown` сначала
#'   проверьте состояние методом get.
#' @seealso [yaf_get_retargeting_lists()], [yaf_add_audience_targets()]
#' @export
#' @examples
#' \dontrun{
#' rule <- list(Operator = "ANY", Arguments = list(list(ExternalId = "102499001182")))
#' condition <- list(Name = "Авиабилеты", Type = "AUDIENCE", Rules = list(rule))
#' added <- yaf_add_retargeting_lists("my_login", list(condition))
#' }
yaf_add_retargeting_lists <- function(login, retargeting_lists, token = NULL,
                                      timeout = yaf_default_timeout(), interest_type = "SHORT_TERM") {
  interest_type <- yaf_choice(interest_type, "interest_type", c("SHORT_TERM", "LONG_TERM", "ANY"))
  items <- yaf_audience_array(retargeting_lists, "RetargetingLists", min_size = 0L)
  items <- lapply(items, yaf_retargeting_list, interest_type = interest_type)
  yaf_api_add(login, "retargetinglists", items, "RetargetingLists", batch_size = 1000L,
              version = "v501", token = token, timeout = timeout)
}

yaf_audience_target <- function(item) {
  yaf_audience_fields(item, c("AdGroupId", "RetargetingListId"), c("ContextBid", "StrategyPriority"))
  out <- list(AdGroupId = yaf_long(item$AdGroupId, "AdGroupId"),
              RetargetingListId = yaf_long(item$RetargetingListId, "RetargetingListId"))
  if (!is.null(item$ContextBid)) {
    out$ContextBid <- yaf_long(item$ContextBid, "ContextBid")
  }
  if (!is.null(item$StrategyPriority)) {
    out$StrategyPriority <- yaf_choice(item$StrategyPriority, "StrategyPriority", c("LOW", "NORMAL", "HIGH"))
  }
  out
}

#' Привязка условий нацеливания на аудиторию к группам
#'
#' [AudienceTargets.add](https://yandex.ru/dev/direct/doc/ru/audiencetargets/add)
#' через v501. Перед добавлением проверьте доступность условия для типа группы
#' и наличие пары группа–условие. Приостановленная привязка уже существует.
#'
#' @inheritParams yaf_get_regions
#' @param audience_targets Список объектов с `AdGroupId` группы и `RetargetingListId`
#'   созданного или найденного условия. Необязательные `ContextBid` (целое число
#'   в миллионных долях валюты) и `StrategyPriority` (`LOW`, `NORMAL`, `HIGH`)
#'   отправляются только при явном задании. Поле `InterestId` запрещено.
#' @inherit yaf_add_retargeting_lists return
#' @seealso [yaf_get_retargeting_lists()], [yaf_get_audience_targets()]
#' @export
#' @examples
#' \dontrun{
#' pair <- list(AdGroupId = "9001", RetargetingListId = "7001")
#' added <- yaf_add_audience_targets("my_login", list(pair))
#' }
yaf_add_audience_targets <- function(login, audience_targets, token = NULL,
                                     timeout = yaf_default_timeout()) {
  items <- yaf_audience_array(audience_targets, "AudienceTargets", min_size = 0L)
  items <- lapply(items, yaf_audience_target)
  yaf_api_add(login, "audiencetargets", items, "AudienceTargets", batch_size = 1000L,
              version = "v501", token = token, timeout = timeout)
}
