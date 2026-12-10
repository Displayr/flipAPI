test_that("getAgentToken prefers the global token and falls back to userSecrets", {
    localGlobal("agentToken", NULL)
    localGlobal("userSecrets", NULL)
    expect_identical(getAgentToken(), "")

    assign("userSecrets", list(agentToken = "secret-token"), envir = .GlobalEnv)
    expect_identical(getAgentToken(), "secret-token")
    assign("agentToken", "", envir = .GlobalEnv)
    expect_identical(getAgentToken(), "secret-token")
    assign("agentToken", "global-token", envir = .GlobalEnv)
    expect_identical(getAgentToken(), "global-token")
})

test_that("QDownload requires an agent token before making a request", {
    localGlobal("agentToken", NULL)
    localGlobal("userSecrets", NULL)
    local_mocked_bindings(GET = function(...) fail("Unexpected GET"))
    expect_error(QDownload("missing-token"), "R code run by the Displayr AI assistant during a Chat turn")
})

test_that("QDownload sends only the upload ID and bearer headers and returns raw bytes", {
    localGlobal("agentToken", "test-agent-token")
    localGlobal("region", "test-region")
    upload.id <- "751c8966-c5d8-4eb1-b219-89d93eaabbb3"
    bytes <- as.raw(c(0, 128, 255))
    local_mocked_bindings(GET = function(url, config, transport) {
        expect_identical(url, "https://test-region.displayr.com/api/Download/")
        expect_identical(config$headers, c(
            "Authorization" = "Bearer test-agent-token",
            "X-Displayr-Upload-Id" = upload.id
        ))
        expect_false(transport$options$followlocation)
        structure(list(status_code = 200L, content = bytes, url = url,
                       headers = list("Content-Type" = "application/octet-stream")), class = "response")
    })

    expect_identical(QDownload(upload.id), bytes)
})

test_that("QDownload gives usable errors without exposing the token", {
    localGlobal("agentToken", "test-agent-token")
    status <- 400L
    local_mocked_bindings(GET = function(...) list(status_code = status, content = "test-agent-token"))
    expect_error(QDownload(), "400: Supply a valid Chat upload ID")
    expect_error(QDownload("invalid-id"), "400: Supply a valid Chat upload ID")

    upload.id <- "751c8966-c5d8-4eb1-b219-89d93eaabbb3"
    errors <- c("401" = "Displayr did not accept", "404" = "expired after one month",
                "429" = "120 requests per minute per user")
    for (code in names(errors))
    {
        status <- as.integer(code)
        err <- expect_error(QDownload(upload.id), paste0(code, ":.*", errors[[code]]))
        expect_false(grepl("test-agent-token", conditionMessage(err), fixed = TRUE))
    }

    local_mocked_bindings(GET = function(...) stop("network error: test-agent-token"))
    err <- expect_error(QDownload(upload.id), "Could not connect to Displayr")
    expect_false(grepl("test-agent-token", conditionMessage(err), fixed = TRUE))
})

test_that("Drive read paths send the agent token and report 404 reasons", {
    localGlobal("companySecret", "test-company-secret")
    localGlobal("agentToken", "test-agent-token")
    localGlobal("qDownloadTestImageValue", NULL)
    localGlobal("projectSecret", "test-project-secret")

    image.path <- withr::local_tempfile()
    qDownloadTestImageValue <- 23L
    save(qDownloadTestImageValue, file = image.path)
    image.bytes <- readBin(image.path, "raw", file.size(image.path))

    app <- webfakes::new_app()
    seen <- new.env(parent = emptyenv())
    app$get("/api/DataMart/", function(req, res) {
        filename <- req$query$filename
        token <- req$get_header("Authorization")
        company <- req$get_header("X-Q-Company-Secret")
        allowed <- if (filename == "company.csv") is.null(token) && identical(company, "other-company")
                   else if (filename == "legacy.csv") is.null(token) && identical(company, "test-company-secret")
                   else identical(token, "Bearer test-agent-token")

        if (!allowed)
            return(res$set_status(401L)$send("Unexpected test credentials"))
        if (startsWith(filename, "private-"))
        {
            if (!is.null(seen[[filename]]))
                return(res$set_status(429L)$send("Rate limited"))
            seen[[filename]] <- TRUE
            return(res$set_status(404L)$set_header("Content-Type", "text/plain")$send("AI is off for test-agent-token"))
        }
        if (filename == "missing.csv")
            return(res$set_status(404L)$send(""))
        if (filename == "redirect.csv")
            return(res$set_status(302L)$set_header("Location", "/api/DataMart/?filename=public.csv")$send(""))
        if (filename == "image.rda")
            return(res$set_header("Content-Type", "application/octet-stream")$send(image.bytes))
        res$set_header("Content-Type", "text/csv")$send("value\n23\n")
    })
    app$get("/api/DataMartFileExists/", function(req, res) {
        if (is.null(req$get_header("Authorization")))
            res$send("")
        else
            res$set_status(401L)$send("Unexpected bearer authentication")
    })
    server <- webfakes::local_app_process(app)
    local_mocked_bindings(getApiRoot = function(endpoint = "DataMart") server$url(paste0("/api/", endpoint, "/")))

    expect_identical(QLoadData("public.csv")$value, 23L)
    con <- QFileOpen("public.csv")
    path <- summary(con)$description
    expect_identical(read.csv(con)$value, 23L)
    close(con)
    expect_false(file.exists(path))
    con <- QFileOpen("image.rda", open = "rb")
    path <- summary(con)$description
    wrapped <- gzcon(con)
    rm(con)
    image <- new.env()
    expect_identical(load(wrapped, envir = image), "qDownloadTestImageValue")
    expect_identical(image$qDownloadTestImageValue, 23L)
    close(wrapped)
    invisible(gc())
    expect_false(file.exists(path))
    path <- local(summary(QFileOpen("public.csv"))$description)
    invisible(gc())
    expect_false(file.exists(path))
    con <- QFileOpen("public.csv", open = "rb")
    expect_identical(readBin(con, "raw", 9L), charToRaw("value\n23\n"))
    close(con)
    expect_identical(qLoadImage("image.rda"), "qDownloadTestImageValue")
    expect_identical(get("qDownloadTestImageValue", envir = .GlobalEnv), 23L)

    expect_message(expect_true(QFileExists("private.csv")), "File was found")
    reads <- list(open = QFileOpen, data = QLoadData, image = qLoadImage)
    for (name in names(reads))
    {
        read <- reads[[name]]
        err <- expect_error(read(paste0("private-", name, ".csv")), "AI is off for \\[redacted\\]")
        expect_false(grepl("test-agent-token", conditionMessage(err), fixed = TRUE))
        expect_error(read("missing.csv"), "may not exist in the Displayr Cloud Drive")
        expect_error(read("redirect.csv"), "HTTP status 302")
    }

    expect_identical(QLoadData("company.csv", company.token = "other-company")$value, 23L)
    con <- QFileOpen("company.csv", company.token = "other-company")
    expect_identical(read.csv(con)$value, 23L)
    close(con)
    expect_error(qLoadImage("company.csv", company.token = "other-company"), "Only 'rda' files are supported")

    assign("agentToken", "", envir = .GlobalEnv)
    localGlobal("userSecrets", NULL)
    expect_identical(QLoadData("legacy.csv")$value, 23L)
})

test_that("Drive mutations and share requests do not send an agent token", {
    localGlobal("companySecret", "test-company-secret")
    localGlobal("agentToken", "test-agent-token")
    response <- function(url, config, ...) {
        expect_false("Authorization" %in% names(config$headers))
        expect_identical(config$headers[["X-Q-Company-Secret"]], "test-company-secret")
        structure(list(status_code = 200L, url = url,
                       content = charToRaw("{\"sharingUrl\":\"https://example.com/file\"}"),
                       headers = list("Content-Type" = "application/json")), class = "response")
    }
    local_mocked_bindings(POST = response, DELETE = response)
    expect_message(QSaveData(data.frame(value = 23L), "test.rds"), "Object uploaded")
    con <- QFileOpen("test.csv", open = "w")
    writeLines("value\n23", con)
    expect_message(close(con), "File was written")
    expect_identical(QGetSharedUrl("test.rds"), "https://example.com/file")
    expect_message(QDeleteFiles("test.rds"), "Successfully deleted files")
})
