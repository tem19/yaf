# Запуск из корня проекта только вручную. Создаёт один отчёт за вчера.
# Rscript --vanilla tests/manual/promopages.R LOGIN [PUBLISHER_ID]
# Если доступно больше одного кабинета, укажите ID нужного.
args <- commandArgs(trailingOnly = TRUE)
if (!length(args) || length(args) > 2L) {
  stop("Укажите логин и при необходимости ID кабинета.", call. = FALSE)
}
pkgload::load_all(".", export_all = FALSE, quiet = TRUE)
login <- args[[1L]]
clients <- yaf_pp_get_clients(login)
available <- clients$publisherId[!clients$isDeleted %in% TRUE &
                                  (clients$canRead %in% TRUE | clients$canWrite %in% TRUE)]
if (!length(available)) stop("Нет доступных кабинетов.", call. = FALSE)
if (length(args) == 1L && length(available) > 1L) {
  stop("Доступно кабинетов ", length(available), ". Передайте ID кабинета вторым аргументом.",
       call. = FALSE)
}
id <- if (length(args) == 2L) args[[2L]] else available[[1L]]
stopifnot(id %in% available)

balance <- yaf_pp_get_balance(login, id)
campaigns <- yaf_pp_get_campaigns(login, id)
if (!nrow(campaigns)) stop("В кабинете нет кампаний для отчёта.", call. = FALSE)
articles <- yaf_pp_get_publications(login, id, campaigns$campaignId)
covers <- yaf_pp_get_previews(login, id, campaigns$campaignId)
stopifnot(id %in% balance$publisherId, all(articles$campaignId %in% campaigns$campaignId),
          all(covers$publicationId %in% articles$publicationId))

day <- as.Date(Sys.time(), tz = "Europe/Moscow") - 1L
stats <- yaf_pp_get_report(login, id, day, day, report_type = "publications",
                           campaign_ids = campaigns$campaignId)
stopifnot(length(attr(stats, "report_id")) == 1L, all(stats$mskDate == day),
          all(stats$campaignId %in% campaigns$campaignId))
cat(sprintf("Кампаний %d, публикаций %d, обложек %d. Строк отчёта за %s — %d.\n",
            nrow(campaigns), nrow(articles), nrow(covers), day, nrow(stats)))
