#' Кабинеты Яндекс ПромоСтраниц
#'
#' Возвращает доступные пользователю кабинеты и его права в каждом из них.
#' Для работы с ПромоСтраницами нужен OAuth-токен с правом `promopages:api`.
#' Если токен получен до добавления этого права, повторите [yaf_get_token()].
#'
#' @param login Логин Яндекса, для которого сохранён OAuth-токен.
#' @return data.frame с колонками `publisherId`, `name`, `logoUrl`, `isDeleted`,
#'   `canRead` и `canWrite`. Идентификаторы кабинетов хранятся как строки.
#' @seealso [yaf_pp_get_campaigns()], [yaf_pp_get_balance()], [yaf_pp_get_report()].
#' @export
#' @examples
#' \dontrun{
#' clients <- yaf_pp_get_clients("my_login")
#' clients[, c("publisherId", "name", "canRead")]
#' }
yaf_pp_get_clients <- function(login) {
  res <- pp_request(pp_token(login), "permissions/user")
  rows <- lapply(pp_items(res, "userPermissions"), function(item) {
    publisher <- item$publisher
    if (!is.list(publisher) || !pp_string(publisher$id)) {
      pp_abort("Кабинет без идентификатора в ответе API.")
    }
    publisher$publisherId <- publisher$id
    publisher$id <- NULL
    c(publisher, item[setdiff(names(item), "publisher")])
  })
  empty <- data.frame(publisherId = character(), name = character(),
                      logoUrl = character(), isDeleted = logical(),
                      canRead = logical(), canWrite = logical())
  dplyr::bind_rows(empty, yaf_items_to_df(rows))
}

#' Баланс кабинетов Яндекс ПромоСтраниц
#'
#' @inheritParams yaf_pp_get_clients
#' @param publisher_ids Вектор строковых ID кабинетов из [yaf_pp_get_clients()].
#' @return data.frame с колонками `publisherId` и `balance`.
#' @export
#' @examples
#' \dontrun{
#' yaf_pp_get_balance("my_login", publisher_ids = c("id1", "id2"))
#' }
yaf_pp_get_balance <- function(login, publisher_ids) {
  ids <- pp_ids(publisher_ids, "publisher_ids")
  empty <- data.frame(publisherId = character(), balance = numeric())
  if (!length(ids)) return(empty)
  res <- pp_request(pp_token(login), "publishers/balances",
                    list(publisherIds = paste(ids, collapse = ",")))
  balances <- pp_items(res, "balances")
  if (!all(vapply(balances, function(x) pp_string(x$publisherId), logical(1)))) {
    pp_abort("В ответе о балансе отсутствует идентификатор кабинета.")
  }
  dplyr::bind_rows(empty, yaf_items_to_df(balances))
}

#' Кампании, публикации и обложки Яндекс ПромоСтраниц
#'
#' Все три функции используют [метод получения кампаний](https://yandex.ru/dev/promopages-api/doc/ru/reference/get-campaigns).
#' Страницы и списки из более чем 200 ID обрабатываются автоматически.
#' Публикации и обложки возвращаются в привязке к кампании. Одна
#' публикация может встречаться в нескольких кампаниях.
#'
#' @inheritParams yaf_pp_get_clients
#' @param publisher_id Строковый ID одного кабинета из [yaf_pp_get_clients()].
#' @param campaign_ids Вектор строковых ID кампаний. При `NULL` выбираются
#'   все кампании кабинета, при `character(0)` возвращается пустая таблица.
#' @param raw Если `TRUE`, вернуть список кампаний с исходными вложенными
#'   публикациями и обложками.
#' @return По умолчанию data.frame с одной строкой на объект.
#'   У кампаний есть ключи `publisherId` и `campaignId`, у публикаций
#'   дополнительно `publicationId`, у обложек также `previewId`.
#'   Эти ключи совпадают с колонками [yaf_pp_get_report()].
#'   Объекты стратегии и таргетинга развёрнуты в колонки через точку,
#'   например `strategy.name` и `targeting.os`. При `raw = TRUE` возвращается список.
#' @export
#' @examples
#' \dontrun{
#' campaigns <- yaf_pp_get_campaigns("my_login", "publisher_id")
#' articles <- yaf_pp_get_publications("my_login", "publisher_id")
#' covers <- yaf_pp_get_previews("my_login", "publisher_id", campaigns$campaignId)
#' }
yaf_pp_get_campaigns <- function(login, publisher_id, campaign_ids = NULL, raw = FALSE) {
  if (!is.logical(raw) || length(raw) != 1L || is.na(raw)) {
    stop("Аргумент 'raw' должен быть TRUE или FALSE.", call. = FALSE)
  }
  publisher_id <- pp_ids(publisher_id, "publisher_id", single = TRUE)
  if (!is.null(campaign_ids)) campaign_ids <- pp_ids(campaign_ids, "campaign_ids")
  items <- pp_campaigns(pp_token(login), publisher_id, campaign_ids)
  if (raw) return(items)

  rows <- lapply(items, function(x) {
    x$publications <- NULL
    x$campaignId <- x$id
    x$id <- NULL
    x$publisherId <- publisher_id
    x
  })
  empty <- data.frame(publisherId = character(), campaignId = character(),
                      title = character(), type = character(), isArchived = logical())
  dplyr::bind_rows(empty, yaf_items_to_df(rows))
}

# Сохраняем ID родителей при переходе к следующему уровню вложенности.
pp_publications <- function(login, publisher_id, campaign_ids) {
  campaigns <- yaf_pp_get_campaigns(login, publisher_id, campaign_ids, raw = TRUE)
  rows <- lapply(campaigns, function(campaign) {
    lapply(campaign$publications, function(x) {
      if (!is.list(x) || !pp_string(x$id)) pp_abort("Публикация без идентификатора в ответе API.")
      x$publisherId <- publisher_id
      x$campaignId <- campaign$id
      x$publicationId <- x$id
      x$id <- NULL
      x
    })
  })
  unlist(rows, recursive = FALSE, use.names = FALSE)
}

#' @rdname yaf_pp_get_campaigns
#' @export
yaf_pp_get_publications <- function(login, publisher_id, campaign_ids = NULL) {
  items <- pp_publications(login, publisher_id, campaign_ids)
  rows <- lapply(items, function(x) {
    x$previews <- NULL
    x
  })
  empty <- data.frame(publisherId = character(), campaignId = character(),
                      publicationId = character(), title = character(),
                      type = character(), isDisabled = logical(), isDeleted = logical())
  dplyr::bind_rows(empty, yaf_items_to_df(rows))
}

#' @rdname yaf_pp_get_campaigns
#' @export
yaf_pp_get_previews <- function(login, publisher_id, campaign_ids = NULL) {
  items <- pp_publications(login, publisher_id, campaign_ids)
  rows <- lapply(items, function(publication) {
    lapply(publication$previews, function(x) {
      if (!is.list(x) || !pp_string(x$id)) pp_abort("Обложка без идентификатора в ответе API.")
      x$previewId <- x$id
      x$id <- NULL
      c(publication[c("publisherId", "campaignId", "publicationId")], x)
    })
  })
  empty <- data.frame(publisherId = character(), campaignId = character(),
                      publicationId = character(), previewId = character(),
                      title = character(), imageId = character(), imageUrl = character(),
                      isDisabled = logical(), isDeleted = logical())
  dplyr::bind_rows(empty, yaf_items_to_df(unlist(rows, recursive = FALSE, use.names = FALSE)))
}
