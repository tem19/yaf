
# yaf <img src="man/figures/logo.png" align="right" height="139"/>

Пакет `yaf` (Yandex Direct API Functions) помогает работать с Яндекс Директом, ПромоСтраницами и Вордстатом из R. Он загружает статистику, преобразует ответы API в таблицы и позволяет управлять рекламой в Директе.

## Требования

Для стабильной работы пакета вам понадобятся: \* **R** версии 4.1.0 или
выше (пакет использует нативный пайп `|>`). \* **RStudio** или
**Positron IDE**. \* **Rtools** (только для пользователей **Windows**) —
необходим для сборки пакета при установке из исходного кода.

## Установка

Установите актуальную версию пакета напрямую из GitHub репозитория:

``` r
if (!require("remotes")) install.packages("remotes")
remotes::install_github("tem19/yaf")
```

## Авторизация и безопасность

Для Директа и ПромоСтраниц пакет использует общий OAuth-токен Яндекса. Если токен был получен только для Директа, один раз обновите его через `yaf_get_token("ваш_логин")`, чтобы добавить право `promopages:api`.

### Как это работает:

1.  При первом вызове функции `yaf_get_report("ваш_логин")` и других
    откроется браузер.

2.  Яндекс попросит вас разрешить доступ приложению и покажет токен в
    окне браузера.

3.  Скопируйте токен в браузере, вставьте в консоли Rstudio и нажмите
    Enter.

4.  После ввода кода в консоль R, пакет создаст файл токена с
    расширением `.rds`.

### Где хранится токен?

Токен сохраняется локально на вашем компьютере в специальную системную
папку. Пакет автоматически определяет путь в зависимости от операционной
системы:

- macOS: `~/Library/Preferences/org.R-project.R/R/yaf/`

- Windows: `%APPDATA%\R\yaf\`

- Linux: `~/.config/R/yaf/` (или `$XDG_CONFIG_HOME/R/yaf/`)

При каждом следующем запуске пакет будет сам искать токен в этой папке.
Вам не придется проходить авторизацию повторно, пока срок действия
токена не истечет (обычно 1 год).

Вы можете узнать точный путь к папке с токенами на вашем ПК командой в
консоли R:

`tools::R_user_dir("yaf", "config")`

Токен можно передать явно аргументом `token` — тогда RDS не читается.
Это удобно на сервере и при параллельных запусках; сам файл токена
создаётся с правами `0600`, а каталог — `0700`. У сетевых функций есть
аргумент `timeout` (по умолчанию 60 секунд, можно задать опцией
`yaf.timeout` или переменной `YAF_TIMEOUT`).

## yaf_get_report() - выгрузка статистики

Данная функция предназначена для выгрузки отчетов по рекламным
кампаниям. У нее только 1 обязательный параметр - логин в Директе. В
таком случае будут выгружены поля `Date`, `Impressions` и `Clicks` за 7
последних дней.

Пример:

    library(yaf)
    yaf_get_report(login = "your_yandex_login")

### Необязательные параметры

`date_from` - начальная дата в выгрузке в формате YYYY-MM-DD  

`date_to` - конечная дата в выгрузке в формате YYYY-MM-DD  

`date_range_type` - период отчета; если выбрано, то `date_from` и
`date_to` игнорируются:

- `TODAY` — текущий день;

- `YESTERDAY` — вчера;

- `LAST_3_DAYS`, `LAST_5_DAYS`, `LAST_7_DAYS`, `LAST_14_DAYS`,
  `LAST_30_DAYS`, `LAST_90_DAYS`, `LAST_365_DAYS` — указанное количество
  предыдущих дней, не включая текущий день;

- `THIS_WEEK_MON_TODAY` — текущая неделя начиная с понедельника, включая
  текущий день;

- `THIS_WEEK_SUN_TODAY` — текущая неделя начиная с воскресенья, включая
  текущий день;

- `LAST_WEEK` — прошлая неделя с понедельника по воскресенье;

- `LAST_BUSINESS_WEEK` — прошлая рабочая неделя с понедельника по
  пятницу;

- `LAST_WEEK_SUN_SAT` — прошлая неделя с воскресенья по субботу;

- `THIS_MONTH` — текущий календарный месяц;

- `LAST_MONTH` — полный предыдущий календарный месяц;

- `ALL_TIME` — вся доступная статистика, включая текущий день;

`fields` - вектор с перечислением полей отчета  

`goals` - вектор с номерами целей Метрики, которые нужно выгрузить в
качестве конверсий

`attribution` - модель атрибуции, одна либо несколько. Доступные
модели:  
- `FC` — первый переход.  

- `LC` — последний переход.  

- `LSC` — последний значимый переход.  

- `LYDC` — последний переход из Яндекс Директа.  

- `FCCD` – первый переход кросс-девайс.  

- `LSCCD` – последний значимый переход кросс-девайс.  

- `LYDCCD` – последний переход из Яндекс Директа кросс-девайс.  

- `AUTO` – автоматическая атрибуция.

`filter` - фильтрация данных в отчете. Функция в качестве фильтра
ожидает строку в формате “ПОЛЕ ОПЕРАТОР ЗНАЧЕНИЕ”. Подробнее о
операторах и полях, к которым они применимы, можно прочитать в справке:
<https://yandex.ru/dev/direct/doc/ru/filters>. Примеры:  
- `CampaignId IN 123456789, 987654321`,  
- `Clicks GREATER_THAN 100`

`search_query_report` - логическое значение, по умолчанию - `FALSE`;
если `TRUE`, то тип отчета меняется на `SEARCH_QUERY_PERFORMANCE_REPORT`
(предназначен для выгрузки статистики по поисковым запросам)  

`numeric_fields_as_numeric` - логическое значение, по умолчанию -
`TRUE`, если `FALSE`, то для числовых полей не будет производится
корректировка типа.

`include_vat` - логическое значение, по умолчанию - `TRUE`, то есть
расход выгружается с включенным в него НДС

`save_report` - логическое значение, по умолчанию - `FALSE`; если
`TRUE`, то выгрузка будет сохранена в папку, заданную аргументом
`save_dir`

`save_dir` - путь к папке для сохранения отчета (по умолчанию
`"reports"`). Учитывается только при `save_report = TRUE`

`max_tries` - максимальное количество попыток опроса отчета до остановки
(по умолчанию 120, опрос не чаще раза в 10 секунд — около 20 минут). Если отчет
не готов за это время, функция завершится с ошибкой

### Пример использования

Пример скрипта для выгрузки отчета:

    library(yaf)
    library(dplyr)

    # 1. Авторизация 
    # Токен подтянется автоматически, если он уже был сохранен на диске ранее
    my_login <- "your_yandex_login"
    yaf_get_token(my_login)

    # 2. Получение отчета за последние 30 дней
    # По умолчанию выгружаются поля: Date, Impressions, Clicks (см. аргумент fields)
    stats <- yaf_get_report(
      login = my_login,
      date_from = Sys.Date() - 30,
      date_to = Sys.Date() - 1
    )

### Получение доступных полей отчета

Код `data(yaf_fields_info)` позволяет выгрузить таблицу со всеми полями,
которые можно использовать при обращении к API.

## yaf_get_campaigns() - выгрузка списка рекламных кампаний

    campaigns <- yaf_get_campaigns("your_yandex_login")

Аргументы `fields` и `type_fields` позволяют запросить любые поля
сервиса `campaigns`, а `raw = TRUE` возвращает сырой список объектов API
без разбора. Те же аргументы есть у `yaf_get_adgroups()`,
`yaf_get_ads()` и `yaf_get_bid_modifiers()`.

При ошибке API функции останавливаются с ошибкой класса `yaf_api_error`,
неполные данные не возвращаются.

## yaf_get_adgroups() и yaf_get_ads() - группы и объявления

`yaf_get_adgroups()` выгружает группы объявлений по кампаниям
(`campaign_ids`), `yaf_get_ads()` — объявления по кампаниям, группам
(`adgroup_ids`) или конкретным id (`ad_ids`). Если id не заданы, берутся
все кампании аккаунта.

    groups <- yaf_get_adgroups("your_yandex_login", campaign_ids = c(123, 456))
    ads <- yaf_get_ads("your_yandex_login", campaign_ids = c(123, 456))

## yaf_get_bid_modifiers() - корректировки ставок

Выгружает корректировки ставок на уровне кампаний и групп: по
устройствам, полу и возрасту, ретаргетингу, регионам, типу выдачи,
уровню дохода и др. Значение корректировки — в колонке `value` (в
процентах), условие — в `condition`.

    mods <- yaf_get_bid_modifiers("your_yandex_login", campaign_ids = c(123, 456))

## yaf_get_keywords() - выгрузка ключевых фраз

Выгружает ключевые фразы по кампаниям (`campaign_ids`) или группам
(`adgroup_ids`). Если ничего не указано, берутся все кампании аккаунта.
Фраза дополнительно разбивается на колонки `KeywordPhrase` (фраза без
минус-слов) и `KeywordMinusWords` (минус-слова через точку с запятой).

    kw <- yaf_get_keywords("your_yandex_login", campaign_ids = c(123, 456))

## yaf_get_negative_keyword_sets() - наборы минус-фраз

Выгружает наборы минус-фраз аккаунта (все или по `ids`): название,
минус-фразы через точку с запятой и признак привязки к кампаниям или
группам. Id наборов, привязанных к кампании, есть в колонке
`NegativeKeywordSharedSetIds` результата `yaf_get_campaigns()`.

    sets <- yaf_get_negative_keyword_sets("your_yandex_login")

## yaf_get_regions() - справочник регионов

Возвращает дерево регионов Директа: `region_id`, `parent_id`,
`region_name`, `region_type`.

    regions <- yaf_get_regions("your_yandex_login")

## Интересы и нацеливание на аудиторию в РСЯ

[Пример для ЕПК](inst/examples/audiences.R) работает с имитацией API v501.
После установки пакета его можно запустить без рекламного кабинета и токена.

``` r
library(yaf)
source(system.file("examples", "audiences.R", package = "yaf"), local = TRUE)

# Посмотрим дерево и привязки, которые уже есть в тестовой группе.
api <- audience_fixture()
httr2::with_mocked_responses(api$request, {
  tree <- yaf_get_audience_interests("demo", token = "test-token")
  print(subset(tree, InterestType == "SHORT_TERM", select = c(Id, InterestKey, Name)))
  targets <- yaf_get_audience_targets("demo", adgroup_ids = "9001", token = "test-token")
  lists <- yaf_get_retargeting_lists("demo", token = "test-token")
  print(merge(targets, lists[c("Id", "Name")], by.x = "RetargetingListId", by.y = "Id"))
})

# Выберем интерес из справочника и дважды выполним один и тот же сценарий.
air <- tree$Id[tree$InterestType == "SHORT_TERM" & tree$InterestKey == "2499001182"]
audience_example(api, ids = air)
audience_example(api, ids = air)
api$log[endsWith(api$log, ".add")]
# [1] "retargetinglists.add" "audiencetargets.add"
```

У группы `9001` остаётся приостановленная привязка к условию `6999`.
При первом запуске `yaf_add_retargeting_lists()` создаёт условие `7001`,
а `yaf_add_audience_targets()` добавляет привязку `8001`. После каждого
`add` пример перечитывает объект. При повторном запуске достаточно чтения.

- Для краткосрочных интересов используйте `interest_type = "SHORT_TERM"`
  в `yaf_get_audience_interests()`. В единственное правило `ANY` включите
  от 1 до 10 разных интересов. Для `ExternalId` берите готовый `Id`
  (`102499001182`). В нём уже есть префикс. Несколько правил объединяются
  через «И».
- Пример сравнивает `Type`, оператор и набор ID в `Rules`. Перед привязкой
  он проверяет `IsAvailable == "YES"`, разрешение на нацеливание в `Scope`
  и явное наличие `UNIFIED_AD_GROUP` в `AvailableForTargetsInAdGroupTypes$Items`.
  В тестовом ответе этот тип задан специально. При отсутствии подтверждения
  пример выводит причину и пропускает привязку.
- Пара `AdGroupId` и `RetargetingListId` проверяется во всех состояниях,
  включая `SUSPENDED`. Ставка `ContextBid` в миллионных долях валюты и
  приоритет `StrategyPriority` отправляются только по явному указанию.
- Обе функции записи возвращают `Id`, `Errors` и `Warnings` по каждому объекту.
  При ошибке запроса `e$partial_results` содержит завершённые части,
  `e$batch_indices` — позиции сбойной части. При `yaf_write_unknown` сначала
  сверьте состояние через `get`. Если сверка не подтверждает результат,
  пример останавливается без повторной записи.

## Отслеживание изменений в аккаунте

Сервис `changes` API Директа сообщает, какие объекты изменились после
заданного момента. Сами изменения он не возвращает, поэтому обычная
схема такая: узнать, что изменилось, и перевыгрузить только эти объекты.

- `yaf_changes_timestamp()` — текущее время сервера. Сохраните его при
  первом запуске.
- `yaf_check_campaign_changes()` — какие кампании изменились и где: в
  параметрах кампании (`ChangedSelf`), в группах, объявлениях или фразах
  (`ChangedChildren`), в статистике (`ChangedStat`).
- `yaf_check_changes()` — id изменившихся кампаний, групп и объявлений
  внутри заданных кампаний, групп или объявлений.

Каждая функция возвращает новое время сервера: его нужно передать при
следующей проверке.

    ts <- yaf_changes_timestamp("your_yandex_login")

    # ... при следующем запуске
    ch <- yaf_check_campaign_changes("your_yandex_login", ts)
    changed <- ch$CampaignId[ch$ChangedSelf | ch$ChangedChildren]
    ads <- yaf_get_ads("your_yandex_login", campaign_ids = changed)
    ts <- attr(ch, "timestamp")

## yaf_strategy_learning_check() - проверка обучения стратегий

API Директа не отдаёт статус обучения стратегии, поэтому функция
оценивает его по тем же правилам, что и Директ: считает конверсии по
целям стратегии за последние 7 дней и сравнивает с порогом 10. Цели
берутся из стратегии кампании (`GoalId`, для «ключевых целей» —
`PriorityGoals`), поиск и сети проверяются отдельно. Для пакетных
стратегий конверсии суммируются по всем кампаниям стратегии.

Статусы: `ok` — конверсий достаточно, `low_data` — меньше порога
(обучение под угрозой или остановлено), `not_applicable` — стратегия не
обучается на конверсиях. «Обучается» и «обучилась» функция не различает.

    learning <- yaf_strategy_learning_check("your_yandex_login")
    learning[learning$Status == "low_data", ]

## yaf_api_get() - произвольный get-запрос к API Директа

Универсальная функция для метода `get` любого сервиса API v5. Сама
разбивает id на батчи, проходит все страницы результата и повторяет
запрос при временных ошибках. Возвращает список объектов в том виде, в
каком их вернул API; в атрибуте `units` — баллы после последнего
запроса.

    kw <- yaf_api_get(
      "your_yandex_login", "keywords",
      params = list(FieldNames = c("Id", "AdGroupId", "Keyword")),
      batch_ids = c(123, 456), batch_field = "CampaignIds"
    )
    attr(kw, "units")

## Создание объектов и действия с ними

`yaf_add_campaigns()`, `yaf_add_adgroups()`, `yaf_add_keywords()`,
`yaf_add_ads()`, `yaf_add_sitelinks()`, `yaf_add_adextensions()` —
метод `add` соответствующего сервиса. Объекты режутся на батчи по лимиту
сервиса, результат — таблица `Id`, `Errors`, `Warnings` в порядке
переданных объектов. Ошибка отдельного объекта не останавливает
выполнение, она в колонке `Errors`.

Кампании, группы и объявления по умолчанию создаются через версию API
`v501`: только так можно создать единую перфоманс-кампанию
(`UnifiedCampaign`, `UnifiedAdGroup`) и комбинаторные объявления
(`ResponsiveAd`). Массивы в объектах передавайте как `list()`:
`RegionIds = list(213)`.

`yaf_moderate_ads()`, `yaf_suspend_campaigns()`, `yaf_resume_campaigns()`,
`yaf_delete_campaigns()` — действия по вектору Id.

Id созданных объектов возвращаются строками: Id объявлений больше 2^53 и
не помещаются в `numeric` без потери точности. Эти строки можно передавать
в функции пакета как есть.

Изменяющие запросы не повторяются при сетевой ошибке и HTTP 5xx: запрос
мог выполниться, и повтор создал бы дубли. Для остальных методов —
`yaf_api_call(login, service, method, params, version)`.

    camp <- yaf_add_campaigns("your_yandex_login", list(list(
      Name = "Поиск | Москва", StartDate = format(Sys.Date()),
      UnifiedCampaign = list(BiddingStrategy = list(
        Search = list(BiddingStrategyType = "WB_MAXIMUM_CLICKS",
                      WbMaximumClicks = list(WeeklySpendLimit = 3e9)),
        Network = list(BiddingStrategyType = "SERVING_OFF")
      ))
    )))
    camp$Id

# Работа с API ПромоСтраниц

Для [доступа к ПромоСтраницам](https://yandex.ru/dev/promopages-api/doc/ru/concepts/promo-access) используйте логин, которому доступен рекламный кабинет. Сначала получите список кабинетов и выберите нужный по столбцам `name` и `publisherId`.

```r
library(yaf)
login <- "your_yandex_login"
clients <- yaf_pp_get_clients(login)
clients[, c("publisherId", "name", "canRead", "canWrite", "isDeleted")]
```

В примере ниже замените `"id_кабинета"` на строковый ID из таблицы `clients`. Для баланса можно указать несколько ID вектором.

```r
publisher_id <- "id_кабинета"
balance <- yaf_pp_get_balance(login, publisher_ids = publisher_id)
campaigns <- yaf_pp_get_campaigns(login, publisher_id)
articles <- yaf_pp_get_publications(login, publisher_id)
covers <- yaf_pp_get_previews(login, publisher_id)
```

Кампании, публикации и обложки можно отфильтровать аргументом `campaign_ids`. При `raw = TRUE` функция `yaf_pp_get_campaigns()` возвращает исходные кампании вместе с публикациями и обложками.

## Статистика по дням

`yaf_pp_get_report()` заказывает отчёт и ждёт его готовности. По умолчанию в отчёт попадают все кампании за последние семь полных дней по Москве. Для одного дня укажите одинаковые `date_from` и `date_to`.

```r
day <- as.Date(Sys.time(), tz = "Europe/Moscow") - 1L
stats <- yaf_pp_get_report(
  login, publisher_id,
  date_from = day, date_to = day,
  report_type = "publications", traffic_source = "total"
)

# Добавим названия публикаций с учётом кампании
result <- dplyr::left_join(
  stats, articles[, c("publisherId", "campaignId", "publicationId", "title")],
  by = c("publisherId", "campaignId", "publicationId")
)
```

- `report_type` задаёт детализацию по кампаниям (`"campaigns"`, по умолчанию), публикациям (`"publications"`) или обложкам (`"previews"`).
- `traffic_source` выбирает все источники (`"total"`, по умолчанию), Поиск (`"ya_search"`) или РСЯ (`"rsya"`).
- `mskDate` имеет тип `Date`, а `budget` содержит расход без НДС. [Описание показателей в справке Яндекса](https://yandex.ru/dev/promopages-api/doc/ru/reference/get-reports).
- `attr(stats, "report_id")` возвращает ID отчёта. Если для выбранного кабинета нет кампаний, функция возвращает пустую таблицу без создания отчёта.

# Работа с API Wordstat

## Изображения и видео

Загрузка изображения и привязка к графическому объявлению:

```r
img <- yaf_upload_images("your_yandex_login", "banner-300x250.png",
                         names = "Баннер", type = "FIXED_IMAGE")
yaf_add_ads("your_yandex_login", list(list(
  AdGroupId = adgroup_id,
  TextImageAd = list(AdImageHash = img$AdImageHash, Href = "https://example.com")
)))
```

Загрузка видео, ожидание конвертации и создание видеодополнения:

```r
vid <- yaf_upload_videos("your_yandex_login", paths = "clip.mp4", names = "Клип")
yaf_wait_video_ready("your_yandex_login", vid$Id, wait_seconds = 600)
creative <- yaf_add_video_creatives("your_yandex_login", vid$Id)
yaf_add_ads("your_yandex_login", list(list(
  AdGroupId = adgroup_id,
  TextAd = list(
    Title = "Заголовок", Text = "Текст объявления",
    Href = "https://example.com", Mobile = "NO",
    VideoExtension = list(CreativeId = creative$Id)
  )
)))
```

`yaf_get_ads()` возвращает колонки `image_hash` и `video_creative_id`.
Видео через API удалить нельзя — оно остаётся в библиотеке кабинета.
Изображение можно удалить через `yaf_delete_images()`, если оно не привязано
к объявлению.

## yaf_ws_top() - сбор топовых запросов из Вордстата

Функция позволяет выгружать топ поисковых запросов по заданным ключевым
словам - это основной функционал сервиса Wordstat.

### Авторизация

API Wordstat теперь работает через Yandex Search API в [AI Studio](https://aistudio.yandex.ru/en/docs/search-api/concepts/wordstat). Токен Директа и старый OAuth-токен Wordstat не подходят. Что нужно:

1. Создать сервисный аккаунт с ролью `search-api.webSearch.user`.
2. Выпустить для него API-ключ с областью действия `yc.search-api.execute`.
3. Скопировать ID каталога (folder_id), в котором создан аккаунт.

Ключ и каталог можно передать аргументами или задать в `.Renviron`:

```
YANDEX_SEARCH_API_KEY=AQVN...
YANDEX_FOLDER_ID=b1g...
```

```r
top <- yaf_ws_top("купить слона", region_id = 213, depth_limit = 1000)
```

Квоты: 10 запросов в секунду и 100 запросов в час.

### Поддержка

По любым вопросам можно написать в группу в Телеграме:  
[![](https://img.shields.io/badge/Telegram-Group-blue?logo=telegram)](https://t.me/yaf_group)
