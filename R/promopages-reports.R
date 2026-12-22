pp_date <- function(x, arg) {
  if (inherits(x, "Date")) x <- as.character(x)
  if (pp_string(x)) {
    date <- as.Date(x, format = "%Y-%m-%d")
    if (!is.na(date) && identical(as.character(date), unname(x))) return(unname(x))
  }
  stop("\u0410\u0440\u0433\u0443\u043c\u0435\u043d\u0442 '", arg, "' \u0434\u043e\u043b\u0436\u0435\u043d \u0431\u044b\u0442\u044c \u0434\u0430\u0442\u043e\u0439 \u0432 \u0444\u043e\u0440\u043c\u0430\u0442\u0435 YYYY-MM-DD.", call. = FALSE)
}

#' Дневная статистика Яндекс ПромоСтраниц
#'
#' [Создаёт отчёт](https://yandex.ru/dev/promopages-api/doc/ru/reference/post-reports),
#' ожидает готовности и [скачивает статистику](https://yandex.ru/dev/promopages-api/doc/ru/reference/get-reports).
#' По умолчанию выбираются семь полных дней по московскому времени.
#' Если список кампаний пуст, отчёт не создаётся.
#'
#' @inheritParams yaf_pp_get_campaigns
#' @param date_from,date_to Границы периода включительно. Объекты `Date`
#'   или строки в формате `YYYY-MM-DD`.
#' @param report_type Детализация по кампаниям (`"campaigns"`), публикациям
#'   (`"publications"`) или обложкам (`"previews"`).
#' @param traffic_source Источник трафика. Все источники (`"total"`),
#'   Поиск (`"ya_search"`) или РСЯ (`"rsya"`).
#' @param max_tries Максимальное число проверок готовности отчёта.
#'   Между проверками проходит не менее пяти секунд.
#' @return data.frame с датой `mskDate` (класс `Date`), ключами `publisherId`,
#'   `campaignId`, при соответствующей детализации `publicationId` и `previewId`.
#'   Среди показателей есть показы (`impressions`), охват (`reach`), расход
#'   без НДС (`budget`), дочитывания (`fullReads`) и переходы (`clickouts`).
#'   В атрибуте `report_id` хранится ID созданного отчёта.
#' @export
#' @examples
#' \dontrun{
#' stats <- yaf_pp_get_report("my_login", "publisher_id",
#'                            date_from = "2026-12-01", date_to = "2026-12-07",
#'                            report_type = "publications")
#' }
yaf_pp_get_report <- function(login, publisher_id,
                              date_from = as.Date(Sys.time(), tz = "Europe/Moscow") - 7L,
                              date_to = as.Date(Sys.time(), tz = "Europe/Moscow") - 1L,
                              report_type = c("campaigns", "publications", "previews"),
                              campaign_ids = NULL,
                              traffic_source = c("total", "ya_search", "rsya"),
                              max_tries = 120L, token = NULL,
                              timeout = yaf_default_timeout()) {
  publisher_id <- pp_ids(publisher_id, "publisher_id", single = TRUE)
  report_type <- match.arg(report_type)
  traffic_source <- match.arg(traffic_source)
  date_from <- pp_date(date_from, "date_from")
  date_to <- pp_date(date_to, "date_to")
  if (date_from > date_to) {
    stop("'date_from' \u043d\u0435 \u043c\u043e\u0436\u0435\u0442 \u0431\u044b\u0442\u044c \u043f\u043e\u0437\u0436\u0435 'date_to'.", call. = FALSE)
  }
  if (!is.numeric(max_tries) || length(max_tries) != 1L || !is.finite(max_tries) ||
      max_tries < 1 || max_tries != floor(max_tries)) {
    stop("'max_tries' \u0434\u043e\u043b\u0436\u0435\u043d \u0431\u044b\u0442\u044c \u043f\u043e\u043b\u043e\u0436\u0438\u0442\u0435\u043b\u044c\u043d\u044b\u043c \u0446\u0435\u043b\u044b\u043c \u0447\u0438\u0441\u043b\u043e\u043c.", call. = FALSE)
  }

  keys <- data.frame(publisherId = character(), campaignId = character())
  if (report_type != "campaigns") keys$publicationId <- character()
  if (report_type == "previews") keys$previewId <- character()
  empty <- cbind(keys, data.frame(
    mskDate = as.Date(character()), impressions = numeric(), reach = numeric(),
    budget = numeric(), cpm = numeric(), clickouts = numeric(),
    clickoutCost = numeric(), clickoutPercent = numeric(), fullReads = numeric(),
    fullReadPercent = numeric(), ctr = numeric(), videoExpands = numeric(),
    videoFullViews = numeric(), videoExpandPercent = numeric(),
    videoFullViewPercent = numeric(), metricaVisits = numeric(),
    metricaVisitPercent = numeric(), metricaVisitCost = numeric()
  ))
  if (!is.null(campaign_ids)) {
    campaign_ids <- pp_ids(campaign_ids, "campaign_ids")
    if (!length(campaign_ids)) return(empty)
  }
  token <- pp_token(login, token)
  if (is.null(campaign_ids)) {
    campaigns <- pp_campaigns(token, publisher_id, timeout = timeout)
    if (!length(campaigns)) return(empty)
    campaign_ids <- unique(vapply(campaigns, function(x) x$id, character(1)))
  }

  endpoint <- switch(report_type,
    campaigns = "campaigns-daily-stats",
    publications = "campaigns-publications-daily-stats",
    previews = "campaigns-previews-daily-stats"
  )
  body <- list(publisherId = publisher_id, campaignIds = as.list(campaign_ids),
               mskDateFrom = date_from, mskDateTo = date_to,
               trafficSource = traffic_source)
  created <- pp_request(token, paste0("reports/", endpoint), body = body, timeout = timeout)
  report_id <- created$reportId
  if (!pp_string(report_id) || !grepl("^[[:alnum:]_-]+$", report_id)) {
    pp_abort("\u0412 \u043e\u0442\u0432\u0435\u0442\u0435 \u043d\u0430 \u0441\u043e\u0437\u0434\u0430\u043d\u0438\u0435 \u043e\u0442\u0447\u0451\u0442\u0430 \u043d\u0435\u0442 \u043a\u043e\u0440\u0440\u0435\u043a\u0442\u043d\u043e\u0433\u043e reportId.")
  }
  res <- pp_request(token, paste0("reports/", report_id), list(format = "json"),
                    max_tries = max_tries, timeout = timeout)
  stats <- yaf_items_to_df(pp_items(res, "statistics"))
  if (nrow(stats)) {
    stats$publisherId <- publisher_id
    if (!is.character(stats$campaignId) || anyNA(stats$campaignId) ||
        any(!nzchar(stats$campaignId)) || !is.character(stats$mskDate)) {
      pp_abort("\u0412 \u0441\u0442\u0430\u0442\u0438\u0441\u0442\u0438\u043a\u0435 \u043e\u0442\u0441\u0443\u0442\u0441\u0442\u0432\u0443\u0435\u0442 campaignId \u0438\u043b\u0438 mskDate.")
    }
    dates <- as.Date(stats$mskDate, format = "%Y-%m-%d")
    if (anyNA(dates) || any(as.character(dates) != stats$mskDate)) {
      pp_abort("\u041d\u0435\u043a\u043e\u0440\u0440\u0435\u043a\u0442\u043d\u0430\u044f \u0434\u0430\u0442\u0430 \u0432 \u0441\u0442\u0430\u0442\u0438\u0441\u0442\u0438\u043a\u0435 \u041f\u0440\u043e\u043c\u043e\u0421\u0442\u0440\u0430\u043d\u0438\u0446.")
    }
    stats$mskDate <- dates
  }
  result <- dplyr::bind_rows(empty, stats)
  attr(result, "report_id") <- report_id
  result
}
