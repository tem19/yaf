# В ПромоСтраницах кабинет выбирается по publisherId. Логин нужен только
# для поиска OAuth-токена, заголовок Client-Login относится к Директу.
pp_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
}

pp_token <- function(login, token) {
  yaf_check_login(login)
  token %||% get_yaf_token(login)
}

pp_ids <- function(x, arg, single = FALSE) {
  if (!is.character(x) || !is.null(dim(x)) || anyNA(x) ||
      (single && length(x) != 1L) || any(!nzchar(x) | grepl("[,[:space:]]", x))) {
    stop("\u0410\u0440\u0433\u0443\u043c\u0435\u043d\u0442 '", arg, "' \u0434\u043e\u043b\u0436\u0435\u043d \u0441\u043e\u0434\u0435\u0440\u0436\u0430\u0442\u044c ",
         if (single) "\u043e\u0434\u0438\u043d \u0441\u0442\u0440\u043e\u043a\u043e\u0432\u044b\u0439 ID." else "\u0432\u0435\u043a\u0442\u043e\u0440 \u0441\u0442\u0440\u043e\u043a\u043e\u0432\u044b\u0445 ID.",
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
    pp_abort(paste0("\u0412 \u043e\u0442\u0432\u0435\u0442\u0435 API \u043d\u0435\u0442 \u043c\u0430\u0441\u0441\u0438\u0432\u0430 '", field, "'."))
  }
  items
}

# POST создаёт отчёт. После обрыва связи или 5xx нельзя узнать, был ли он
# создан, поэтому повторяем только GET. Код 202 при чтении отчёта означает,
# что нужно ещё раз запросить тот же reportId.
pp_request <- function(token, path, query = list(), body = NULL, max_tries = NULL,
                       timeout = yaf_default_timeout()) {
  req <- httr2::request(paste0("https://promopages.yandex.ru/api/promo/v1/", path)) |>
    httr2::req_auth_bearer_token(token) |>
    httr2::req_url_query(!!!query) |>
    httr2::req_timeout(timeout) |>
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
      message("\u041f\u0440\u043e\u043c\u043e\u0421\u0442\u0440\u0430\u043d\u0438\u0446\u044b. \u041f\u043e\u0432\u0442\u043e\u0440 \u0437\u0430\u043f\u0440\u043e\u0441\u0430 \u0447\u0435\u0440\u0435\u0437 ", delay, " \u0441.")
      yaf_sleep(delay)
      next
    }
    if (network_error) pp_abort(paste("\u0421\u0435\u0442\u0435\u0432\u0430\u044f \u043e\u0448\u0438\u0431\u043a\u0430.", conditionMessage(resp)))

    if (status == 202L && !is.null(max_tries)) {
      polls <- polls + 1L
      if (polls >= max_tries) {
        pp_abort(sprintf("\u041e\u0442\u0447\u0451\u0442 %s \u043d\u0435 \u0433\u043e\u0442\u043e\u0432 \u043f\u043e\u0441\u043b\u0435 %d \u043f\u043e\u043f\u044b\u0442\u043e\u043a.", basename(path), polls),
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
        "401" = "\u041f\u043e\u043b\u0443\u0447\u0438\u0442\u0435 \u043d\u043e\u0432\u044b\u0439 \u0442\u043e\u043a\u0435\u043d \u0447\u0435\u0440\u0435\u0437 yaf_get_token().",
        "403" = paste("\u041f\u0440\u043e\u0432\u0435\u0440\u044c\u0442\u0435 \u0434\u043e\u0441\u0442\u0443\u043f \u043a \u043a\u0430\u0431\u0438\u043d\u0435\u0442\u0443 \u0438 \u043f\u0440\u0430\u0432\u043e promopages:api.",
                      "\u0414\u043b\u044f \u043e\u0431\u043d\u043e\u0432\u043b\u0435\u043d\u0438\u044f \u0442\u043e\u043a\u0435\u043d\u0430 \u0432\u044b\u0437\u043e\u0432\u0438\u0442\u0435 yaf_get_token().")
      )
      msg <- paste(c(paste("HTTP", status), if (pp_string(detail)) detail, hint),
                   collapse = " ")
      pp_abort(msg, status, httr2::resp_header(resp, "X-Request-Id") %||% NA_character_)
    }
    if (!is.list(result) || is.null(names(result))) {
      pp_abort("\u041e\u0436\u0438\u0434\u0430\u043b\u0441\u044f JSON-\u043e\u0431\u044a\u0435\u043a\u0442 \u0432 \u043e\u0442\u0432\u0435\u0442\u0435 API.", code = status)
    }
    return(result)
  }
}

# pageLimit и campaignIds взаимоисключающие. В обоих случаях Яндекс
# допускает до 200 кампаний за один запрос.
pp_campaigns <- function(token, publisher_id, campaign_ids = NULL,
                         timeout = yaf_default_timeout()) {
  query <- list(publisherId = publisher_id)
  if (!is.null(campaign_ids)) {
    batches <- split(campaign_ids, ceiling(seq_along(campaign_ids) / 200L))
    pages <- lapply(batches, function(ids) {
      query$campaignIds <- paste(ids, collapse = ",")
      pp_items(pp_request(token, "campaigns", query, timeout = timeout), "campaigns")
    })
  } else {
    query$pageLimit <- 200L
    cursors <- character()
    pages <- list()
    repeat {
      page <- pp_request(token, "campaigns", query, timeout = timeout)
      pages[[length(pages) + 1L]] <- pp_items(page, "campaigns")
      if (!isTRUE(page$hasNextPage)) break
      cursor <- page$pageLastId
      if (!pp_string(cursor) || cursor %in% cursors) {
        pp_abort("\u041e\u0442\u0441\u0443\u0442\u0441\u0442\u0432\u0443\u0435\u0442 \u0438\u043b\u0438 \u043f\u043e\u0432\u0442\u043e\u0440\u044f\u0435\u0442\u0441\u044f pageLastId \u043f\u0440\u0438 \u043f\u043e\u043b\u0443\u0447\u0435\u043d\u0438\u0438 \u043a\u0430\u043c\u043f\u0430\u043d\u0438\u0439.")
      }
      cursors <- c(cursors, cursor)
      query$pageLastId <- cursor
    }
  }
  items <- unlist(pages, recursive = FALSE, use.names = FALSE) %||% list()
  if (!all(vapply(items, function(x) pp_string(x$id), logical(1)))) {
    pp_abort("\u0412 \u043e\u0442\u0432\u0435\u0442\u0435 API \u043e\u0442\u0441\u0443\u0442\u0441\u0442\u0432\u0443\u0435\u0442 \u0438\u0434\u0435\u043d\u0442\u0438\u0444\u0438\u043a\u0430\u0442\u043e\u0440 \u043a\u0430\u043c\u043f\u0430\u043d\u0438\u0438.")
  }
  items
}
