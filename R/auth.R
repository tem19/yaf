#' Получение и сохранение токена Директа и ПромоСтраниц
#'
#' Открывает в браузере страницу авторизации Яндекса, просит вставить
#' полученный OAuth-токен в консоль и сохраняет его в файл `<login>.rds`
#' в папке `tools::R_user_dir("yaf", "config")`. Функции Директа и
#' ПромоСтраниц читают токен из этого файла. Если токен получен до добавления
#' права `promopages:api`, вызовите функцию ещё раз для того же логина.
#' Работает только в интерактивной сессии.
#'
#' @param login Логин в Яндексе.
#'
#' @return Токен (строка), невидимо.
#' @export
#'
#' @examples
#' \dontrun{
#' yaf_get_token("my_login")
#' }
yaf_get_token <- function(login) {
  if (missing(login) || is.null(login)) {
    stop("Аргумент 'login' обязателен для получения и сохранения токена.")
  }

  # Формируем URL с login_hint для удобства пользователя
  auth_url <- paste0(
    "https://oauth.yandex.ru/authorize?response_type=token&",
    "client_id=", "d0e4dc1f57df4f35854da60979e58283",
    "&login_hint=", utils::URLencode(login)
  )

  message("Открываю браузер для авторизации логина: ", login)
  utils::browseURL(auth_url)

  message("Если браузер не открылся, перейдите по ссылке вручную:")
  message(auth_url)

  # Запрашиваем токен из консоли
  token <- readline("Вставьте полученный токен здесь: ")

  if (token == "" || is.na(token)) {
    stop("Ошибка: Токен не может быть пустым.")
  }

  # Определяем кроссплатформенный путь к папке настроек (Windows/Mac/Linux)
  conf_dir <- tools::R_user_dir("yaf", which = "config")

  # Создаем папку, если она еще не существует
  if (!dir.exists(conf_dir)) {
    dir.create(conf_dir, recursive = TRUE)
  }

  # Формируем путь к файлу (например, .../yaf/config/my_login.rds)
  token_path <- file.path(conf_dir, paste0(login, ".rds"))

  # Сохраняем токен
  saveRDS(token, token_path)

  message("✔ Токен успешно сохранен!")
  message("Путь к файлу: ", token_path)

  return(invisible(token))
}

#' Чтение сохранённого токена
#'
#' Читает токен, сохранённый yaf_get_token(). Если файла нет, в
#' интерактивной сессии запускает yaf_get_token(), в неинтерактивной
#' (Rscript, cron) останавливается с ошибкой.
#'
#' @param login Логин в Яндексе.
#'
#' @return Токен (строка).
#' @keywords internal
get_yaf_token <- function(login) {
  conf_dir <- tools::R_user_dir("yaf", which = "config")
  token_path <- file.path(conf_dir, paste0(login, ".rds"))

  # Если файла нет — запускаем процесс получения
  if (!file.exists(token_path)) {
    if (!interactive()) {
      stop(
        "Токен для логина '", login, "' не найден: ", token_path, ". ",
        "Получите его в интерактивной сессии R: yaf_get_token('", login, "').",
        call. = FALSE
      )
    }
    message("Файл токена не найден для '", login, "'. Запускаю yaf_get_token()...")
    yaf_get_token(login = login)
  }

  # Читаем токен из файла
  token <- tryCatch({
    readRDS(token_path)
  }, error = function(e) {
    stop("Ошибка при чтении файла токена. Попробуйте получить его заново.")
  })

  return(token)
}

