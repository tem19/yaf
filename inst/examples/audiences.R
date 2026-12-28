# Запуск после установки пакета
# source(system.file("examples", "audiences.R", package = "yaf"), local = TRUE)
# Все запросы перехватывает httr2. Кабинет и настоящий токен не нужны.

# Создаём состояние тестового кабинета с другой привязкой для той же группы.
audience_fixture <- function() {
  api <- new.env(parent = emptyenv())
  api$log <- character()
  api$lose_response <- character()
  api$interests <- list(
    list(Id = 102499001182, InterestKey = 2499001182, Name = "Авиабилеты", InterestType = "SHORT_TERM"),
    list(Id = 102499001183, InterestKey = 2499001183, Name = "Поезда", InterestType = "SHORT_TERM"),
    list(Id = 202499001182, InterestKey = 2499001182, Name = "Авиабилеты", InterestType = "LONG_TERM")
  )
  # Такая совместимость задана только в имитации. Проверяем ответ для каждой группы.
  api$availability <- list(IsAvailable = "YES", Scope = "FOR_TARGETS_ONLY",
                           AvailableForTargetsInAdGroupTypes = list(Items = list("UNIFIED_AD_GROUP")))
  api$lists <- list(c(list(
    Id = 6999, Type = "AUDIENCE", Name = "Поездки",
    Rules = list(list(Operator = "ANY", Arguments = list(list(ExternalId = 102499001183))))
  ), api$availability))
  api$targets <- list(list(Id = 8000, CampaignId = 101, AdGroupId = 9001,
                           RetargetingListId = 6999, State = "SUSPENDED"))

  api$request <- function(req) {
    body <- req$body$data
    method <- paste(basename(req$url), body$method, sep = ".")
    api$log <- c(api$log, method)
    params <- body$params
    filter <- params$SelectionCriteria
    matches <- function(value, values) {
      is.null(values) || as.character(value) %in% vapply(values, as.character, character(1))
    }
    result <- switch(method,
      dictionaries.get = list(AudienceInterests = api$interests),
      retargetinglists.get = list(RetargetingLists = Filter(function(x) {
        matches(x$Id, filter$Ids) && matches(x$Type, filter$Types)
      }, api$lists)),
      audiencetargets.get = list(AudienceTargets = Filter(function(x) {
        matches(x$Id, filter$Ids) && matches(x$AdGroupId, filter$AdGroupIds) &&
          matches(x$RetargetingListId, filter$RetargetingListIds)
      }, api$targets)),
      retargetinglists.add = {
        x <- c(list(Id = 7000 + length(api$lists)), params$RetargetingLists[[1]], api$availability)
        api$lists <- c(api$lists, list(x))
        list(AddResults = list(list(Id = x$Id)))
      },
      audiencetargets.add = {
        x <- c(list(Id = 8000 + length(api$targets), CampaignId = 101, State = "ON"),
               params$AudienceTargets[[1]])
        api$targets <- c(api$targets, list(x))
        list(AddResults = list(list(Id = x$Id)))
      },
      stop("Неожиданный метод ", method)
    )
    if (method %in% api$lose_response) stop("Ответ потерян после записи")
    httr2::response_json(body = list(result = result), headers = list(Units = "1/99/100"))
  }
  api
}

# Идентификаторы берём из справочника без добавления префикса.
short_term_rule <- function(interests) {
  if (!nrow(interests) || nrow(interests) > 10L || anyNA(interests$Id) ||
      anyDuplicated(interests$Id) || !all(interests$InterestType %in% "SHORT_TERM")) {
    stop("Выберите от 1 до 10 различных интересов SHORT_TERM.")
  }
  list(Operator = "ANY", Arguments = lapply(interests$Id, function(id) list(ExternalId = id)))
}

# Проверяем содержимое правила независимо от названия условия и порядка аргументов.
same_interests <- function(rules, ids) {
  if (length(rules) != 1L || !identical(rules[[1]]$Operator, "ANY")) return(FALSE)
  actual <- vapply(rules[[1]]$Arguments, function(x) x$ExternalId, character(1))
  identical(sort(actual, na.last = TRUE), sort(ids))
}

# get перед записью и после неё. При потере ответа ищем по содержимому,
# поскольку ID из add неизвестен. Если подтверждения нет, передаём ошибку выше.
get_or_add <- function(read, create) {
  current <- read()
  if (nrow(current)) return(current)
  added <- tryCatch(create(), yaf_write_unknown = identity)
  if (inherits(added, "yaf_write_unknown")) {
    found <- read()
    if (nrow(found) != 1L) stop(added)
    return(found)
  }
  if (!is.na(added$Errors)) stop(added$Errors)
  if (!is.na(added$Warnings)) message(added$Warnings)
  found <- read(added$Id)
  if (nrow(found) != 1L || !identical(found$Id, added$Id)) {
    stop("Не удалось подтвердить результат add через get. Проверьте состояние перед повтором.")
  }
  found
}

audience_example <- function(api, ids = "102499001182", group_id = "9001") {
  httr2::local_mocked_responses(api$request)
  login <- "demo"
  token <- "test-token"
  group_type <- "UNIFIED_AD_GROUP"  # Известный тип существующей тестовой группы.
  tree <- yaf::yaf_get_audience_interests(login, token = token)
  selected <- tree[match(ids, tree$Id), , drop = FALSE]
  rule <- short_term_rule(selected)
  ids <- selected$Id

  condition <- get_or_add(
    read = function(id = NULL) {
      x <- if (is.null(id)) {
        yaf::yaf_get_retargeting_lists(login, types = "AUDIENCE", token = token)
      } else {
        yaf::yaf_get_retargeting_lists(login, ids = id, token = token)
      }
      keep <- x$Type == "AUDIENCE" & vapply(x$Rules, same_interests, logical(1), ids = ids)
      x[which(keep), , drop = FALSE]
    },
    create = function() {
      item <- list(Name = "Поездки", Type = "AUDIENCE", Rules = list(rule))
      yaf::yaf_add_retargeting_lists(login, list(item), token = token)
    }
  )
  if (nrow(condition) != 1L) {
    message("Найдено несколько подходящих условий. Привязка пропущена.")
    return(NULL)
  }
  if (!identical(condition$IsAvailable, "YES")) {
    message("Доступность условия не подтверждена (IsAvailable). Привязка пропущена.")
    return(NULL)
  }
  if (!condition$Scope %in% c("FOR_TARGETS_ONLY", "FOR_TARGETS_AND_ADJUSTMENTS")) {
    message("Scope не подтверждает возможность нацеливания. Привязка пропущена.")
    return(NULL)
  }
  allowed <- condition$AvailableForTargetsInAdGroupTypes[[1]]$Items
  if (!group_type %in% unlist(allowed)) {
    message("В AvailableForTargetsInAdGroupTypes нет ", group_type, ". Привязка пропущена.")
    return(NULL)
  }

  # Без фильтра States. Пара в состоянии SUSPENDED уже существует.
  get_or_add(
    read = function(id = NULL) {
      x <- if (is.null(id)) {
        yaf::yaf_get_audience_targets(login, adgroup_ids = group_id,
                                      retargeting_list_ids = condition$Id, token = token)
      } else {
        yaf::yaf_get_audience_targets(login, ids = id, token = token)
      }
      pair <- x$AdGroupId == group_id & x$RetargetingListId == condition$Id
      x[which(pair), c("Id", "AdGroupId", "RetargetingListId", "State"), drop = FALSE]
    },
    create = function() {
      pair <- list(AdGroupId = group_id, RetargetingListId = condition$Id)
      yaf::yaf_add_audience_targets(login, list(pair), token = token)
    }
  )
}

demo_api <- audience_fixture()
print(audience_example(demo_api))
print(audience_example(demo_api))
stopifnot(sum(endsWith(demo_api$log, ".add")) == 2L)
