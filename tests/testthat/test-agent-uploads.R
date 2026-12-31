session.id <- "0b5a4c0e-6c0e-4a38-9d0a-3f5c5b1c2d11"
upload.id <- "751c8966-c5d8-4eb1-b219-89d93eaabbb3"

# One local server serves every test, as starting its process is slow. It records the requests for each stage.
# The blob stage is a separate path, as it may be another host.
upload.app <- webfakes::new_app()
upload.app$use(webfakes::mw_raw(type = c("application/json", "application/octet-stream", "application/xml")))
upload.app$locals$ids <- list(session = session.id, upload = upload.id)
upload.app$post("/reset", function(req, res) {
    settings <- unserialize(req$raw)
    req$app$locals$log <- list()
    req$app$locals$failures <- settings$failures
    req$app$locals$direct <- settings$direct
    res$send("")
})
upload.app$get("/log", function(req, res) {
    res$set_type("application/octet-stream")$send(serialize(req$app$locals$log, NULL))
})
upload.app$use(function(req, res) {
    stage <- if (startsWith(req$path, "/blob")) req$query$comp else basename(req$path)
    body <- if (stage == "block") length(req$raw) else rawToChar(req$raw)
    entry <- list(stage = stage, query = req$query, body = body, type = req$get_header("Content-Type"),
                  authorization = req$get_header("Authorization"), lease = req$get_header("x-ms-lease-id"),
                  blob.type = req$get_header("x-ms-blob-content-type"))
    req$app$locals$log <- c(req$app$locals$log, list(entry))
    statuses <- req$app$locals$failures[[stage]]
    if (length(statuses) == 0L)
        return("next")
    if (statuses[1L] == 200L)
        return(res$send("{\"UploadUrl\": test-signature"))
    req$app$locals$failures[[stage]] <- statuses[-1L]
    type <- if (statuses[1L] == 429L) "text/html" else "text/plain"
    res$set_status(statuses[1L])$set_header("Content-Type", type)$send("Reason for test-agent-token")
})
upload.app$post("/api/UploadSession/Create/", function(req, res) {
    direct <- req$app$locals$direct
    url <- paste0("http://", req$get_header("Host"), "/blob", if (direct) "?sig=test-signature")
    res$send_json(list(UploadUrl = url, LeaseId = if (direct) "test-lease",
                       SessionId = req$app$locals$ids$session, UploadId = "unused"),
                  auto_unbox = TRUE, null = "null")
})
upload.app$put("/blob", function(req, res) res$set_status(201L)$send(""))
upload.app$post("/api/UploadSession/KeepUpload/", function(req, res) {
    res$send_json(list(UploadId = req$app$locals$ids$upload), auto_unbox = TRUE)
})

# webfakes::local_app_process() allows three seconds for the process to start, which a busy machine can exceed.
startUploadServer <- function(envir = parent.frame())
{
    process <- callr::r_session$new(wait_timeout = 60000)
    withr::defer(process$kill(), envir = envir)
    process$call(function(app) {
        library(webfakes)
        app$listen(opts = server_opts(remote = TRUE))
    }, list(upload.app))
    process$poll_process(60000)
    started <- process$read()
    if (is.null(started))
        stop("The mock server did not start within a minute.")
    if (!is.list(started$message))
        stop("The mock server did not start.\n", paste(c(format(started$error), started$stderr), collapse = "\n"))
    paste0("http://127.0.0.1:", started$message$port)
}
upload.server <- startUploadServer()

# Sends QUpload to the server for the rest of the test. `failures` maps a stage to the statuses that its first
# requests return, or to 200 to make every reply malformed. Returns a function that gives the recorded requests.
localUploadServer <- function(failures = list(), direct = FALSE, envir = parent.frame())
{
    httr::POST(paste0(upload.server, "/reset"), body = serialize(list(failures = failures, direct = direct), NULL),
               encode = "raw", httr::content_type("application/octet-stream"))
    local_mocked_bindings(getApiRoot = function(endpoint) paste0(upload.server, "/api/", endpoint, "/"),
                          getRetryDelay = function(...) 0, .env = envir)
    function() unserialize(httr::content(httr::GET(paste0(upload.server, "/log")), as = "raw"))
}

localUploadFile <- function(bytes = as.raw(1:10), name = "image 1.png", envir = parent.frame())
{
    path <- file.path(withr::local_tempdir(.local_envir = envir), name)
    writeBin(bytes, path)
    path
}

stagesOf <- function(log) vapply(log, function(entry) entry$stage, "")

test_that("QUpload requires an agent token before making a request", {
    localGlobal("agentToken", NULL)
    localGlobal("userSecrets", NULL)
    local_mocked_bindings(VERB = function(...) fail("Unexpected request"))
    expect_error(QUpload(localUploadFile()),
                 "No Displayr agent token was found. QUpload requires a token with write access.", fixed = TRUE)
})

test_that("QUpload checks the file before making a request", {
    localGlobal("agentToken", "test-agent-token")
    local_mocked_bindings(VERB = function(...) fail("Unexpected request"))
    for (invalid in list(NULL, NA_character_, "", 1, c("a.png", "b.png")))
        expect_error(QUpload(invalid), "Supply the path of one file")
    expect_error(QUpload(), "Supply the path of one file")
    expect_error(QUpload("missing.png"), "Could not find a file to upload at 'missing.png'")
    expect_error(QUpload(tempdir()), "Could not find a file to upload")
})

test_that("QUpload sends the file through all three stages and returns the kept upload ID", {
    localGlobal("agentToken", "test-agent-token")
    requests <- localUploadServer()
    expect_identical(QUpload(localUploadFile()), upload.id)

    log <- requests()
    expect_identical(stagesOf(log), c("Create", "block", "blocklist", "KeepUpload"))
    expect_identical(jsonlite::fromJSON(log[[1L]]$body),
                     list(OriginalFileName = "image 1.png"))
    expect_identical(log[[1L]]$type, "application/json")
    expect_identical(log[[2L]]$body, 10L)
    expect_match(log[[3L]]$body, "<BlockList><Latest>00000000</Latest></BlockList>", fixed = TRUE)
    expect_identical(log[[3L]]$blob.type, "image/png")
    expect_identical(jsonlite::fromJSON(log[[4L]]$body), list(SessionId = session.id))

    expect_identical(log[[1L]]$authorization, "Bearer test-agent-token")
    expect_identical(log[[4L]]$authorization, "Bearer test-agent-token")
    for (entry in log[2:3])
    {
        expect_null(entry$authorization)
        expect_null(entry$lease)
    }
})

test_that("QUpload sends a large file in blocks and applies the lease of a direct upload", {
    localGlobal("agentToken", "test-agent-token")
    local_mocked_bindings(UPLOAD.BLOCK.BYTES = 4L)
    requests <- localUploadServer(direct = TRUE)
    expect_identical(QUpload(localUploadFile()), upload.id)

    writes <- Filter(function(entry) entry$stage %in% c("block", "blocklist"), requests())
    expect_identical(lapply(writes[1:3], `[[`, "body"), list(4L, 4L, 2L))
    expect_match(writes[[4L]]$body, "<Latest>00000000</Latest><Latest>00000001</Latest><Latest>00000002</Latest>",
                 fixed = TRUE)
    for (entry in writes)
    {
        expect_identical(entry$query$sig, "test-signature")
        expect_identical(entry$lease, "test-lease")
        expect_null(entry$authorization)
    }
})

test_that("QUpload sends an empty file and labels an unknown type as binary", {
    localGlobal("agentToken", "test-agent-token")
    requests <- localUploadServer()
    expect_identical(QUpload(localUploadFile(raw(0L), "empty")), upload.id)
    log <- requests()
    expect_identical(stagesOf(log), c("Create", "blocklist", "KeepUpload"))
    expect_match(log[[2L]]$body, "<BlockList></BlockList>", fixed = TRUE)
    expect_identical(log[[2L]]$blob.type, "application/octet-stream")
})

test_that("QUpload retries every stage after a rate limit, but only starting and sending after other failures", {
    localGlobal("agentToken", "test-agent-token")
    requests <- localUploadServer(failures = list(Create = 503L, block = c(500L, 429L), KeepUpload = 429L))
    expect_identical(QUpload(localUploadFile()), upload.id)
    expect_identical(stagesOf(requests()), c("Create", "Create", "block", "block", "block", "blocklist",
                                             "KeepUpload", "KeepUpload"))

    requests <- localUploadServer(failures = list(KeepUpload = 503L))
    expect_error(QUpload(localUploadFile()), "finish the upload. HTTP status 503: Please try again later", fixed = TRUE)
    expect_identical(stagesOf(requests()), c("Create", "block", "blocklist", "KeepUpload"))
})

test_that("QUpload stops when the session reply is missing a required field", {
    localGlobal("agentToken", "test-agent-token")
    for (reply in c("{\"UploadUrl\": \"unused\"}", "{\"SessionId\": \"unused\"}",
                    "{\"UploadUrl\": \"unused\", \"SessionId\": null}"))
    {
        attempts <- 0L
        local_mocked_bindings(VERB = function(...) {
            attempts <<- attempts + 1L
            structure(list(status_code = 200L, content = charToRaw(reply)), class = "response")
        })
        expect_error(QUpload(localUploadFile()), "start the upload: Displayr sent an unexpected reply")
        expect_identical(attempts, 1L)
    }
})

test_that("A connection error is retried only when the request is repeatable", {
    attempts <- 0L
    local_mocked_bindings(getRetryDelay = function(...) 0, VERB = function(...) {
        attempts <<- attempts + 1L
        stop("network error")
    })
    expect_error(requestWithRetry("POST", "unused", repeatable = FALSE), "Could not connect to Displayr")
    expect_identical(attempts, 1L)
    expect_error(requestWithRetry("POST", "unused", repeatable = TRUE), "Could not connect to Displayr")
    expect_identical(attempts, 1L + MAX.UPLOAD.ATTEMPTS)
})

test_that("Retries honor numeric Retry-After delays up to a minute", {
    response <- function(retry.after) list(headers = list("retry-after" = retry.after))
    expect_identical(getRetryDelay(response("20"), 1L), 20)
    expect_identical(getRetryDelay(response("3600"), 1L), 60)
    expect_identical(getRetryDelay(response("Fri, 01 Jan 2027 00:00:00 GMT"), 3L), 4)
    expect_identical(getRetryDelay(NULL, 1L), 1)
})

test_that("QUpload names the failed stage without exposing secrets", {
    localGlobal("agentToken", "test-agent-token")
    cases <- list(
        list(stage = "Create", status = 403L, error = "start the upload. HTTP status 403: Reason for [redacted]"),
        list(stage = "block", status = 401L,
             error = "send the file. HTTP status 401: The upload request could not be authenticated."),
        list(stage = "block", status = 403L, error = "send the file. HTTP status 403: Displayr refused access"),
        list(stage = "blocklist", status = 413L, error = "send the file. HTTP status 413: The file is too large"),
        list(stage = "KeepUpload", status = 400L, error = "finish the upload. HTTP status 400: Reason for [redacted]"),
        list(stage = "Create", status = 200L, error = "start the upload: Displayr sent an unexpected reply"),
        list(stage = "KeepUpload", status = rep(429L, MAX.UPLOAD.ATTEMPTS),
             error = "finish the upload. HTTP status 429: There were too many"),
        list(stage = "KeepUpload", status = 302L, error = "finish the upload. HTTP status 302")
    )
    for (case in cases)
    {
        requests <- localUploadServer(failures = setNames(list(case$status), case$stage), direct = TRUE)
        err <- expect_error(QUpload(localUploadFile()), case$error, fixed = TRUE)
        expect_no_match(conditionMessage(err), "test-agent-token|test-signature")
        expect_identical(tail(stagesOf(requests()), 1L), case$stage)
    }

    local_mocked_bindings(VERB = function(...) stop("network error: test-agent-token"), getRetryDelay = function(...) 0)
    err <- expect_error(QUpload(localUploadFile()), "Could not connect to Displayr")
    expect_no_match(conditionMessage(err), "test-agent-token")
})
