# В ПромоСтраницах кабинет выбирается по publisherId. Логин нужен только
# для поиска OAuth-токена, заголовок Client-Login относится к Директу.
pp_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
}

pp_token <- function(login) {
  if (!pp_string(login) || grepl("[/\\\\]", login)) {
    stop("Укажите логин Яндекса в 'login'.", call. = FALSE)
  }
  get_yaf_token(login)
}

pp_ids <- function(x, arg, single = FALSE) {
  if (!is.character(x) || !is.null(dim(x)) || anyNA(x) ||
      (single && length(x) != 1L) || any(!nzchar(x) | grepl("[,[:space:]]", x))) {
    stop("Аргумент '", arg, "' должен содержать ",
         if (single) "один строковый ID." else "вектор строковых ID.",
         call. = FALSE)
  }
  unique(unname(x))
}

pp_abort <- function(message, code = NA_integer_, request_id = NA_character_) {
  stop(yaf_api_error(paste0("[promopages] ", message), code = code,
                     service = "promopages", request_id = request_id))
}

pp_items <- function(response, field) {
  items <- response[[field]]
  if (!is.list(items) || !is.null(names(items)) ||
      !all(vapply(items, function(x) is.list(x) && length(names(x)) > 0L, logical(1)))) {
    pp_abort(paste0("В ответе API нет массива '", field, "'."))
  }
  items
}

# POST создаёт отчёт. После обрыва связи или 5xx нельзя узнать, был ли он
# создан, поэтому повторяем только GET. Код 202 при чтении отчёта означает,
# что нужно ещё раз запросить тот же reportId.
pp_request <- function(token, path, query = list(), body = NULL, max_tries = NULL) {
  req <- httr2::request(paste0("https://promopages.yandex.ru/api/promo/v1/", path)) |>
    httr2::req_auth_bearer_token(token) |>
    httr2::req_url_query(!!!query) |>
    httr2::req_timeout(60) |>
    httr2::req_error(is_error = function(resp) FALSE)
  if (!is.null(body)) req <- httr2::req_body_json(req, body, auto_unbox = TRUE)

  retries <- 0L
  polls <- 0L
  repeat {
    resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
    network_error <- inherits(resp, "error")
    status <- if (network_error) NA_integer_ else httr2::resp_status(resp)
    retry_after <- if (network_error) NA_real_ else suppressWarnings(httr2::resp_retry_after(resp))
    if (!is.finite(retry_after)) retry_after <- NA_real_

    if (is.null(body) && retries < 3L &&
        (network_error || status == 429L || status >= 500L)) {
      delay <- if (isTRUE(status == 429L)) 120 else 2^retries
      if (is.finite(retry_after)) delay <- max(1, retry_after)
      retries <- retries + 1L
      message("ПромоСтраницы. Повтор запроса через ", delay, " с.")
      yaf_sleep(delay)
      next
    }
    if (network_error) pp_abort(paste("Сетевая ошибка.", conditionMessage(resp)))

    if (status == 202L && !is.null(max_tries)) {
      polls <- polls + 1L
      if (polls >= max_tries) {
        pp_abort(sprintf("Отчёт %s не готов после %d попыток.", basename(path), polls),
                 code = status)
      }
      yaf_sleep(max(5, retry_after, na.rm = TRUE))
      next
    }

    result <- tryCatch(
      jsonlite::parse_json(httr2::resp_body_string(resp, encoding = "UTF-8")),
      error = function(e) NULL
    )
    created <- !is.null(body) && status %in% c(201L, 202L) &&
      is.list(result) && pp_string(result$reportId)
    if (status != 200L && !created) {
      detail <- if (is.list(result)) result$detail %||% result$title %||% result$message
      hint <- switch(as.character(status),
        "401" = "Получите новый токен через yaf_get_token().",
        "403" = paste("Проверьте доступ к кабинету и право promopages:api.",
                      "Для обновления токена вызовите yaf_get_token().")
      )
      msg <- paste(c(paste("HTTP", status), if (pp_string(detail)) detail, hint),
                   collapse = " ")
      pp_abort(msg, status, httr2::resp_header(resp, "X-Request-Id") %||% NA_character_)
    }
    if (!is.list(result) || is.null(names(result))) {
      pp_abort("Ожидался JSON-объект в ответе API.", code = status)
    }
    return(result)
  }
}

# pageLimit и campaignIds взаимоисключающие. В обоих случаях Яндекс
# допускает до 200 кампаний за один запрос.
pp_campaigns <- function(token, publisher_id, campaign_ids = NULL) {
  query <- list(publisherId = publisher_id)
  if (!is.null(campaign_ids)) {
    batches <- split(campaign_ids, ceiling(seq_along(campaign_ids) / 200L))
    pages <- lapply(batches, function(ids) {
      query$campaignIds <- paste(ids, collapse = ",")
      pp_items(pp_request(token, "campaigns", query), "campaigns")
    })
  } else {
    query$pageLimit <- 200L
    cursors <- character()
    pages <- list()
    repeat {
      page <- pp_request(token, "campaigns", query)
      pages[[length(pages) + 1L]] <- pp_items(page, "campaigns")
      if (!isTRUE(page$hasNextPage)) break
      cursor <- page$pageLastId
      if (!pp_string(cursor) || cursor %in% cursors) {
        pp_abort("Отсутствует или повторяется pageLastId при получении кампаний.")
      }
      cursors <- c(cursors, cursor)
      query$pageLastId <- cursor
    }
  }
  items <- unlist(pages, recursive = FALSE, use.names = FALSE) %||% list()
  if (!all(vapply(items, function(x) pp_string(x$id), logical(1)))) {
    pp_abort("В ответе API отсутствует идентификатор кампании.")
  }
  items
}
