# Сериализуем именно с параметрами, которые req_body_json передал httr2.
audience_json <- function(req) {
  as.character(do.call(jsonlite::toJSON, c(list(req$body$data), req$body$params)))
}

audience_response <- function(json, units = "2/99/100") {
  httr2::response(status_code = 200,
                  headers = list("Content-Type" = "application/json", Units = units),
                  body = charToRaw(json))
}
