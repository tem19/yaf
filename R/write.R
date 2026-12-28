#' Произвольный метод API Яндекс Директа
#'
#' Один запрос к любому методу любого сервиса. Для изменяющих методов
#' (add, update, delete, moderate...) сетевые ошибки и HTTP 5xx не
#' повторяются: запрос мог выполниться, и повтор создал бы дубли.
#' При явном временном отказе API (коды 52, 506, 1000-1002) запрос
#' повторяется. При потере ответа на запись возникает ошибка
#' `yaf_write_unknown`, подкласс `yaf_api_error`.
#'
#' @param login Логин в Яндексе.
#' @param service Сервис API, например "campaigns".
#' @param method Метод, например "add".
#' @param params Список params запроса. Массивы передавайте как list():
#'   тело сериализуется с auto_unbox = TRUE, вектор из одного элемента
#'   уйдёт скаляром.
#' @param version Версия API: "v5" или "v501". Единые перфоманс-кампании
#'   и их группы создаются только через "v501".
#' @param max_retries Максимум повторов при временных ошибках.
#' @param retry_network Повторять ли запрос при сетевой ошибке и HTTP 5xx.
#'   По умолчанию — только для get.
#' @param token OAuth-токен. Если NULL, читается через get_yaf_token().
#' @param timeout Таймаут одного HTTP-запроса в секундах.
#'
#' @return Поле result ответа API. Атрибут "units" — баллы после запроса.
#' @export
#'
#' @examples
#' \dontrun{
#' yaf_api_call("my_login", "campaigns", "suspend",
#'              list(SelectionCriteria = list(Ids = list(123))))
#' }
yaf_api_call <- function(login, service, method, params = list(), version = "v5",
                         max_retries = 5, retry_network = identical(method, "get"),
                         token = NULL, timeout = yaf_default_timeout()) {
  token <- token %||% get_yaf_token(login)
  params <- yaf_prepare_params(params)
  res <- yaf_api_request(login, service, list(method = method, params = params), token,
                         max_retries, version = version, retry_network = retry_network,
                         timeout = timeout)
  out <- res$result
  attr(out, "units") <- res$units
  out
}

#' Таблица из ActionResult
#'
#' @param results Список ActionResult из ответа API (AddResults и т. п.).
#'
#' @return data.frame с колонками Id (NA, если объект не создан), Errors и
#'   Warnings ("код: текст (подробности); ...", NA — если их нет).
#' @keywords internal
yaf_action_results <- function(results) {
  data.frame(
    Id = vapply(results, function(r) yaf_id_text(r$Id), character(1)),
    Errors = vapply(results, function(r) yaf_format_notifications(r$Errors), character(1)),
    Warnings = vapply(results, function(r) yaf_format_notifications(r$Warnings), character(1)),
    stringsAsFactors = FALSE
  )
}

yaf_format_notifications <- function(x) {
  if (length(x) == 0) return(NA_character_)
  paste(vapply(x, function(e) {
    details <- e$Details %||% ""
    paste0(e$Code, ": ", e$Message, if (nzchar(details)) paste0(" (", details, ")") else "")
  }, ""), collapse = "; ")
}

# Неполный массив нельзя надёжно сопоставить с объектами исходной части.
yaf_add_batch_results <- function(results, size, service, token) {
  if (!is.list(results) || !is.null(names(results)) || length(results) != size) {
    stop(yaf_write_unknown(service, "\u041d\u0435\u0442 \u043f\u043e\u043b\u043d\u043e\u0433\u043e \u043c\u0430\u0441\u0441\u0438\u0432\u0430 AddResults"))
  }
  rows <- tryCatch(yaf_action_results(results), error = function(e) NULL)
  # В отличие от стандартного ActionResult у AdImages вместо Id есть AdImageHash.
  if (is.null(rows) || (service != "adimages" &&
      any(is.na(rows$Errors) & (is.na(rows$Id) | !nzchar(rows$Id))))) {
    stop(yaf_write_unknown(service, "\u041d\u0435\u043a\u043e\u0440\u0440\u0435\u043a\u0442\u043d\u044b\u0439 \u044d\u043b\u0435\u043c\u0435\u043d\u0442 AddResults"))
  }
  rows$Errors <- yaf_redact_token(rows$Errors, token)
  rows$Warnings <- yaf_redact_token(rows$Warnings, token)
  rows
}

#' Метод add любого сервиса с батчами
#'
#' Отправляет объекты частями по лимиту сервиса. Ошибки отдельных объектов
#' попадают в колонку `Errors`. При ошибке всего запроса выполнение прерывается.
#' В условии `yaf_api_error` поле `partial_results` содержит результаты
#' завершённых частей, а `batch_indices` — позиции объектов сбойной части
#' во входном списке (с единицы). Последующие части не отправлены.
#' При потере ответа или неполном `AddResults` ошибка также имеет класс
#' `yaf_write_unknown`. Перед повторной записью сверьте состояние через get.
#'
#' @inheritParams yaf_api_call
#' @param items Список объектов для создания (Add-структуры API).
#' @param field Имя массива в params: "Campaigns", "AdGroups", "Ads" и т. д.
#' @param batch_size Объектов в одном запросе.
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на
#'   объект, в порядке items. Атрибут "units" — баллы после последнего
#'   запроса.
#' @export
yaf_api_add <- function(login, service, items, field, batch_size = 1000,
                        version = "v5", max_retries = 5, token = NULL,
                        timeout = yaf_default_timeout()) {
  out <- yaf_action_results(list())
  units <- yaf_parse_units(NULL)
  if (length(items) == 0) return(structure(out, units = units))
  token <- token %||% get_yaf_token(login)
  batches <- unname(split(items, ceiling(seq_along(items) / batch_size)))
  for (batch in batches) {
    rows <- tryCatch({
      res <- yaf_api_call(login, service, "add", stats::setNames(list(unname(batch)), field),
                          version = version, max_retries = max_retries,
                          token = token, timeout = timeout)
      yaf_add_batch_results(res[["AddResults"]], length(batch), service, token)
    }, yaf_api_error = function(e) {
      e$partial_results <- structure(out, units = units)
      e$batch_indices <- nrow(out) + seq_along(batch)
      stop(e)
    })
    out <- rbind(out, rows)
    units <- attr(res, "units")
  }
  structure(out, units = units)
}

#' Метод по списку Id: moderate, suspend, resume, archive, delete
#'
#' @inheritParams yaf_api_call
#' @param ids Вектор Id объектов.
#' @param batch_size Id в одном запросе.
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на Id. Атрибут
#'   "units" — баллы после последнего запроса.
#' @keywords internal
yaf_api_ids_action <- function(login, service, method, ids, batch_size = 1000,
                               version = "v5", max_retries = 5, token = NULL,
                               timeout = yaf_default_timeout()) {
  out <- yaf_action_results(list())
  units <- yaf_parse_units(NULL)
  ids <- yaf_ids_chr(ids)
  if (length(ids) == 0) return(structure(out, units = units))
  field <- paste0(toupper(substring(method, 1, 1)), substring(method, 2), "Results")
  for (batch in unname(split(ids, ceiling(seq_along(ids) / batch_size)))) {
    res <- yaf_api_call(login, service, method, list(SelectionCriteria = list(Ids = as.list(batch))),
                        version = version, max_retries = max_retries,
                        token = token, timeout = timeout)
    out <- rbind(out, yaf_action_results(res[[field]]))
    units <- attr(res, "units")
  }
  structure(out, units = units)
}

#' Создание кампаний
#'
#' Не больше 10 кампаний в запросе — батчи режутся автоматически.
#' Единые перфоманс-кампании (UnifiedCampaign) создаются только через v501.
#'
#' @param login Логин в Яндексе.
#' @param campaigns Список CampaignAddItem: Name, StartDate, NegativeKeywords,
#'   UnifiedCampaign / TextCampaign и т. д.
#' @param version Версия API, по умолчанию "v501".
#' @param token OAuth-токен. Если NULL, читается через get_yaf_token().
#' @param timeout Таймаут одного HTTP-запроса в секундах.
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на кампанию.
#' @export
#'
#' @examples
#' \dontrun{
#' res <- yaf_add_campaigns("my_login", list(list(
#'   Name = "Поиск | Москва", StartDate = format(Sys.Date()),
#'   UnifiedCampaign = list(BiddingStrategy = list(
#'     Search = list(BiddingStrategyType = "WB_MAXIMUM_CLICKS",
#'                   WbMaximumClicks = list(WeeklySpendLimit = 3e9)),
#'     Network = list(BiddingStrategyType = "SERVING_OFF")
#'   ))
#' )))
#' }
yaf_add_campaigns <- function(login, campaigns, version = "v501", token = NULL,
                              timeout = yaf_default_timeout()) {
  yaf_api_add(login, "campaigns", campaigns, "Campaigns", batch_size = 10,
              version = version, token = token, timeout = timeout)
}

#' Создание групп объявлений
#'
#' Группы единой перфоманс-кампании (UnifiedAdGroup) создаются только через v501.
#'
#' @param login Логин в Яндексе.
#' @param adgroups Список AdGroupAddItem: Name, CampaignId, RegionIds
#'   (массив: list(213)), NegativeKeywords, UnifiedAdGroup и т. д.
#' @param version Версия API, по умолчанию "v501".
#' @param token OAuth-токен. Если NULL, читается через get_yaf_token().
#' @param timeout Таймаут одного HTTP-запроса в секундах.
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на группу.
#' @export
yaf_add_adgroups <- function(login, adgroups, version = "v501", token = NULL,
                             timeout = yaf_default_timeout()) {
  yaf_api_add(login, "adgroups", adgroups, "AdGroups", batch_size = 1000,
              version = version, token = token, timeout = timeout)
}

#' Создание ключевых фраз
#'
#' @param login Логин в Яндексе.
#' @param keywords Список KeywordAddItem: AdGroupId, Keyword, Bid и т. д.
#' @param version Версия API.
#' @param token OAuth-токен. Если NULL, читается через get_yaf_token().
#' @param timeout Таймаут одного HTTP-запроса в секундах.
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на фразу.
#' @export
yaf_add_keywords <- function(login, keywords, version = "v5", token = NULL,
                             timeout = yaf_default_timeout()) {
  yaf_api_add(login, "keywords", keywords, "Keywords", batch_size = 1000,
              version = version, token = token, timeout = timeout)
}

#' Создание объявлений
#'
#' Объявления создаются черновиками; на модерацию — yaf_moderate_ads().
#' Комбинаторные объявления (ResponsiveAd) API принимает только через v501,
#' поэтому v501 — по умолчанию.
#'
#' @param login Логин в Яндексе.
#' @param ads Список AdAddItem: AdGroupId и ResponsiveAd / TextAd и т. д.
#' @param version Версия API, по умолчанию "v501".
#' @param token OAuth-токен. Если NULL, читается через get_yaf_token().
#' @param timeout Таймаут одного HTTP-запроса в секундах.
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на объявление.
#' @export
yaf_add_ads <- function(login, ads, version = "v501", token = NULL,
                        timeout = yaf_default_timeout()) {
  yaf_api_add(login, "ads", ads, "Ads", batch_size = 1000,
              version = version, token = token, timeout = timeout)
}

#' Создание наборов быстрых ссылок
#'
#' @param login Логин в Яндексе.
#' @param sets Список SitelinksSetAddItem: list(Sitelinks = list(list(Title,
#'   Href, Description), ...)), от 1 до 8 ссылок в наборе.
#' @param version Версия API.
#' @param token OAuth-токен. Если NULL, читается через get_yaf_token().
#' @param timeout Таймаут одного HTTP-запроса в секундах.
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на набор.
#' @export
yaf_add_sitelinks <- function(login, sets, version = "v5", token = NULL,
                               timeout = yaf_default_timeout()) {
  yaf_api_add(login, "sitelinks", sets, "SitelinksSets", batch_size = 1000,
              version = version, token = token, timeout = timeout)
}

#' Создание расширений объявлений (уточнений)
#'
#' @param login Логин в Яндексе.
#' @param extensions Список AdExtensionAddItem: list(Callout = list(CalloutText = "...")).
#' @param version Версия API.
#' @param token OAuth-токен. Если NULL, читается через get_yaf_token().
#' @param timeout Таймаут одного HTTP-запроса в секундах.
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на расширение.
#' @export
yaf_add_adextensions <- function(login, extensions, version = "v5", token = NULL,
                                  timeout = yaf_default_timeout()) {
  yaf_api_add(login, "adextensions", extensions, "AdExtensions", batch_size = 1000,
              version = version, token = token, timeout = timeout)
}

#' Отправка объявлений на модерацию
#'
#' @param login Логин в Яндексе.
#' @param ids Вектор Id объявлений.
#' @param version Версия API.
#' @param token OAuth-токен. Если NULL, читается через get_yaf_token().
#' @param timeout Таймаут одного HTTP-запроса в секундах.
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на объявление.
#' @export
yaf_moderate_ads <- function(login, ids, version = "v5", token = NULL,
                              timeout = yaf_default_timeout()) {
  yaf_api_ids_action(login, "ads", "moderate", ids, batch_size = 10000,
                     version = version, token = token, timeout = timeout)
}

#' Остановка кампаний
#'
#' @param login Логин в Яндексе.
#' @param ids Вектор Id кампаний.
#' @param version Версия API.
#' @param token OAuth-токен. Если NULL, читается через get_yaf_token().
#' @param timeout Таймаут одного HTTP-запроса в секундах.
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на кампанию.
#' @export
yaf_suspend_campaigns <- function(login, ids, version = "v5", token = NULL,
                                   timeout = yaf_default_timeout()) {
  yaf_api_ids_action(login, "campaigns", "suspend", ids, batch_size = 1000,
                     version = version, token = token, timeout = timeout)
}

#' Возобновление показов кампаний
#'
#' @inheritParams yaf_suspend_campaigns
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на кампанию.
#' @export
yaf_resume_campaigns <- function(login, ids, version = "v5", token = NULL,
                                  timeout = yaf_default_timeout()) {
  yaf_api_ids_action(login, "campaigns", "resume", ids, batch_size = 1000,
                     version = version, token = token, timeout = timeout)
}

#' Удаление кампаний
#'
#' Удалить можно только кампанию, по которой не было показов (например,
#' черновик). Остальные — архивировать.
#'
#' @inheritParams yaf_suspend_campaigns
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на кампанию.
#' @export
yaf_delete_campaigns <- function(login, ids, version = "v5", token = NULL,
                                  timeout = yaf_default_timeout()) {
  yaf_api_ids_action(login, "campaigns", "delete", ids, batch_size = 1000,
                     version = version, token = token, timeout = timeout)
}

#' Удаление объявлений
#'
#' @param login Логин в Яндексе.
#' @param ids Вектор Id объявлений.
#' @param version Версия API.
#' @param token OAuth-токен. Если NULL, читается через get_yaf_token().
#' @param timeout Таймаут одного HTTP-запроса в секундах.
#'
#' @return data.frame Id (character), Errors, Warnings — по строке на объявление.
#' @export
yaf_delete_ads <- function(login, ids, version = "v5", token = NULL,
                           timeout = yaf_default_timeout()) {
  yaf_api_ids_action(login, "ads", "delete", ids, batch_size = 10000,
                     version = version, token = token, timeout = timeout)
}
