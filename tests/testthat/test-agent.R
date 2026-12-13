mk_resp <- function(content, stop = "end_turn", model = "claude-opus-5-5") {
  list(id = "msg_test", type = "message", role = "assistant", model = model, stop_reason = stop, content = content,
       usage = list(input_tokens = 100, output_tokens = 20, cache_read_input_tokens = 50))
}
tool_call <- function(name, input = structure(list(), names = character(0)), id = "toolu_1") {
  list(type = "tool_use", id = id, name = name, input = input)
}
text_block <- function(text) list(type = "text", text = text)

test_that("numbers are extracted with their displayed precision", {
  n <- extract_numbers("Cut 12,253 packets/s by 7.5% (p = 1.2e-5), about 15k req, -3.0 ms and −4 ms; HC3, M/M/1, log10.")
  expect_equal(n$value, c(12253, 7.5, 1.2e-5, 15000, -3, -4, 1))
  expect_equal(n$decimals[1:2], c(0L, 1L))
  expect_true(is.na(n$decimals[3]))
  expect_equal(nrow(extract_numbers("no digits here")), 0)
})

test_that("the verifier accepts rounded and percentage forms and flags invented numbers", {
  ev <- list(list(tool = "t", input = list(), output = list(predicted_ms = 60.83, coverage = 0.9589, note = "degree-4 polynomial")))
  v <- verify_answer("It is 60.8 ms (about 61 ms), coverage 95.9%, degree 4, and 73 ms at peak.", ev)
  expect_equal(v$total, 5)
  expect_equal(v$unverified, "73")
  expect_false(v$ok)
  expect_true(verify_answer("Nothing numeric.", ev)$ok)
  expect_true(verify_answer("In 2018 Lei et al. showed 95% coverage at p < 0.05.", list())$ok)
  expect_true(verify_answer("Packet rate 12,000 now.", list(), "packet rate 12,000 packets/s")$ok)
})

test_that("answer HTML escapes raw HTML, removes links and images, and marks unverified numbers", {
  h <- render_answer_html("**73 ms** <script>alert(1)</script> <img src=x onerror=alert(1)> ![a](http://evil/?q=1) [go](http://evil) ok", "73")
  expect_false(grepl("<script", h, fixed = TRUE))
  expect_false(grepl("<img", h, fixed = TRUE))
  expect_false(grepl("<a ", h, fixed = TRUE))
  expect_false(grepl("http://evil", h, fixed = TRUE))
  expect_match(h, '<mark class="unverified"[^>]*>73</mark>')
  expect_match(h, "<strong>")
})

test_that("the request body follows the Messages API contract", {
  skip_if_no_lab()
  tools <- analyst_tools(lab)
  cfg <- llm_config()
  b <- llm_request_body(utils::modifyList(cfg, list(model = "claude-opus-5-5", effort = "medium")), "SYS", tools,
                        list(list(role = "user", content = "hi")))
  expect_equal(b$model, "claude-opus-5-5")
  expect_equal(b$tool_choice$type, "auto")
  expect_null(b$thinking)
  expect_equal(b$output_config$effort, "medium")
  expect_equal(b$fallbacks, "default")
  expect_equal(b$system[[1]]$cache_control$type, "ephemeral")
  expect_equal(length(b$tools), length(tools))
  js <- to_json(b)
  expect_match(js, '"properties":\\{\\}')
  hb <- llm_request_body(utils::modifyList(cfg, list(model = "claude-haiku-5-5")), "SYS", tools, list())
  expect_null(hb$fallbacks)
  for (t in b$tools) {
    expect_equal(t$input_schema$type, "object")
    expect_true(nchar(t$description) > 40)
  }
})

test_that("tool inputs and thinking blocks round-trip through JSON unchanged", {
  raw <- '{"content":[{"type":"thinking","thinking":"","signature":"abc=="},{"type":"tool_use","id":"t1","name":"x","input":{}},{"type":"tool_use","id":"t2","name":"y","input":{"ids":[3],"a":{"b":[]}}}]}'
  parsed <- jsonlite::fromJSON(raw, simplifyVector = FALSE)
  expect_equal(as.character(to_json(parsed)), raw)
})

test_that("the agent loop runs tools, then answers, and keeps the full history", {
  skip_if_no_lab()
  mt <- mock_transport(list(
    mk_resp(list(list(type = "thinking", thinking = "", signature = "s"), tool_call("predict_response_time")), "tool_use"),
    function(body) {
      tr <- body$messages[[length(body$messages)]]$content[[1]]
      expect_equal(tr$type, "tool_result")
      expect_equal(tr$tool_use_id, "toolu_1")
      expect_false(tr$is_error)
      out <- jsonlite::fromJSON(tr$content)
      mk_resp(list(text_block(sprintf("Predicted **%s ms**.", out$predicted_ms))))
    }))
  events <- character()
  r <- run_agent("How slow?", scenario_ctx(), lab, transport = mt, on_event = function(t, d) events <<- c(events, paste(t, d)))
  expect_equal(events, "tool predict_response_time")
  expect_true(r$verification$ok)
  expect_equal(r$verification$total, 1)
  expect_length(r$evidence, 1)
  expect_length(r$messages, 4)
  expect_equal(r$messages[[2]]$content[[1]]$type, "thinking")
  expect_equal(r$usage$cache_read, 100)
})

test_that("ungrounded numbers trigger exactly one rewrite", {
  skip_if_no_lab()
  mt <- mock_transport(list(
    mk_resp(list(tool_call("predict_response_time")), "tool_use"),
    mk_resp(list(text_block("Roughly 73 ms."))),
    function(body) {
      last <- body$messages[[length(body$messages)]]
      expect_match(last$content, "^\\[Automatic verifier\\].*73")
      mk_resp(list(text_block("Still 74 ms.")))
    }))
  r <- run_agent("How slow?", scenario_ctx(), lab, transport = mt)
  expect_true(r$retried)
  expect_false(r$verification$ok)
  expect_match(r$html, "<mark")
  expect_length(attr(mt, "bodies")(), 3)
})

test_that("refusal, max_tokens, pause_turn and bad tool arguments are handled", {
  skip_if_no_lab()
  r <- run_agent("x", scenario_ctx(), lab, transport = mock_transport(list(mk_resp(list(), "refusal"))))
  expect_true(r$refused)
  r <- run_agent("x", scenario_ctx(), lab, transport = mock_transport(list(mk_resp(list(tool_call("predict_response_time")), "max_tokens"))))
  expect_length(r$evidence, 0)
  expect_match(r$text, "cut off")
  mt <- mock_transport(list(mk_resp(list(), "pause_turn"), mk_resp(list(text_block("Done.")))))
  expect_equal(run_agent("x", scenario_ctx(), lab, transport = mt)$text, "Done.")
  mt <- mock_transport(list(
    mk_resp(list(tool_call("predict_response_time", list(cpu_percent = 250))), "tool_use"),
    function(body) {
      tr <- body$messages[[length(body$messages)]]$content[[1]]
      expect_true(tr$is_error)
      expect_match(tr$content, "outside the allowed range")
      mk_resp(list(text_block("CPU must be between 0 and 100.")))
    }))
  expect_true(run_agent("x", scenario_ctx(), lab, transport = mt)$evidence[[1]]$is_error)
})

test_that("the loop stops after too many tool calls", {
  skip_if_no_lab()
  loop <- function(body) mk_resp(list(tool_call("dataset_summary", id = paste0("t", length(body$messages)))), "tool_use")
  r <- run_agent("x", scenario_ctx(), lab, transport = mock_transport(rep(list(loop), 20)),
                 cfg = utils::modifyList(llm_config(), list(max_turns = 3)))
  expect_match(r$text, "too many tool calls")
  expect_equal(length(r$evidence), 3)
  last <- r$messages[[length(r$messages)]]
  expect_equal(last$role, "assistant")
  expect_equal(last$content[[1]]$type, "text")
})

test_that("early stops leave a conversation the API will accept on the next question", {
  skip_if_no_lab()
  for (resp in list(mk_resp(list(tool_call("dataset_summary")), "max_tokens"),
                    mk_resp(list(), "refusal"), mk_resp(list(), "end_turn"))) {
    r <- run_agent("x", scenario_ctx(), lab, transport = mock_transport(list(function(body) resp)))
    roles <- vapply(r$messages, `[[`, "", "role")
    expect_equal(roles, c("user", "assistant"))
    expect_equal(r$messages[[2]]$content[[1]]$type, "text")
    expect_true(nzchar(r$text))
  }
})

test_that("the verifier passes display rounding but not invented or shifted numbers", {
  allowed <- c(24038, 25.68, 0.956, 60.83, 9.9e-9)
  ok <- function(tok) { n <- extract_numbers(tok); number_ok(n$value, n$decimals, allowed) }
  for (good in c("24,038", "24,000", "24k", "25.7", "26", "95.6", "60.8", "9.9e-9")) expect_true(ok(good), info = good)
  for (bad in c("24,500", "25.9", "61.5", "33", "43", "120", "3.7e-8")) expect_false(ok(bad), info = bad)
})

test_that("answers cannot carry links, images or raw HTML, even across lines", {
  bad <- c("[multi\nline](javascript:alert(1))", "[a *b\nc*](javascript:alert(1))", "![x\ny](javascript:1)",
           "<script>alert(1)</script>", "<img src=x onerror=alert(1)>", "<a href='javascript:1'>z</a>", "<svg onload=alert(1)>")
  for (b in bad) {
    h <- render_answer_html(b)
    expect_false(grepl("<(a|img|script|svg)\\b", h, perl = TRUE), info = b)
    expect_false(grepl("<[^>]*href", h, perl = TRUE), info = b)
  }
  expect_match(render_answer_html("use `a<b` and R&D"), "<code>a&lt;b</code> and R&amp;D", fixed = TRUE)
  h <- render_answer_html("```=9999\nx\n```\n\nvalue 9999 ms", "9999")
  expect_match(h, 'class="language-=9999"', fixed = TRUE)
  expect_match(h, '<mark class="unverified"[^>]*>9999</mark> ms')
})

test_that("the offline router handles negations, look-alike words and relative changes", {
  expect_equal(route_question("Don't explain, just predict"), "predict")
  expect_equal(route_question("Is it a little slow?"), "predict")
  expect_equal(route_question("Which model is public-ready?"), "compare")
  expect_equal(route_question("simulate a CPU of 90%"), "what_if")
  expect_equal(route_question("what if traffic doubles"), "headroom")
  expect_equal(route_question("Can we take 10% more traffic"), "headroom")
  expect_true(is.na(parse_scale("if CPU hits 80%, how much rate limiting do I need?")))
  expect_equal(parse_scale("increase traffic 20% instead of cutting"), 1.2)
  expect_equal(parse_scale("cut traffic by 30%"), 0.7)
  expect_equal(parse_what_if("what if cpu 95% and bandwidth 200"), list(indicator = "cpu_percent", new_value = 95))
  expect_true(parse_what_if("What if bandwidth dropped 30%")$relative)
  expect_equal(parse_what_if("what if conections were 40")$new_value, 40)
  r <- run_offline("What if bandwidth dropped 30%", scenario_ctx(), lab)
  expect_match(r$text, "relative change")
  expect_true(r$verification$ok)
})

test_that("a malformed tool call or stray argument is reported to the model, not thrown", {
  skip_if_no_lab()
  tools <- analyst_tools(lab)
  expect_true(run_tool(tools, NULL, list(), scenario_ctx()$scenario)$is_error)
  r <- run_tool(tools, "predict_response_time", list(bogus = 1), scenario_ctx())
  expect_true(r$is_error)
  expect_match(r$output$error, "Unknown argument")
  expect_error(arg_num(list(x = "0x1A"), "x", 0, 100), "single finite number")
  expect_equal(arg_num(list(x = " 55 "), "x", 0, 100), 55)
})

test_that("the HTTP transport never puts the key in an error message", {
  secret <- "sk-ant-test-NOT-A-REAL-KEY-123"
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 401, headers = list(`content-type` = "application/json"),
                    body = charToRaw('{"type":"error","error":{"type":"authentication_error","message":"invalid x-api-key"}}'))
  })
  tr <- llm_http_transport(llm_config(), list(header = "x-api-key", value = secret, source = "test"))
  err <- tryCatch(tr(list(model = "m", messages = list())), error = function(e) e)
  expect_s3_class(err, "llm_api_error")
  expect_match(conditionMessage(err), "401")
  expect_false(grepl(secret, conditionMessage(err), fixed = TRUE))
})

test_that("history is trimmed only at question boundaries", {
  msgs <- list()
  for (i in 1:8) msgs <- c(msgs, list(list(role = "user", content = paste("q", i)),
                                      list(role = "assistant", content = list(tool_call("x"))),
                                      list(role = "user", content = list(list(type = "tool_result", tool_use_id = "toolu_1", content = "{}"))),
                                      list(role = "assistant", content = list(text_block("a")))))
  t <- trim_history(msgs, keep = 3)
  expect_equal(t[[1]]$content, "q 6")
  expect_length(t, 12)
})

test_that("the offline analyst routes questions and every answer is fully verified", {
  skip_if_no_lab()
  qs <- c(predict = "How slow is the server right now?", explain = "Why is it this slow?",
          headroom = "How much rate limiting do I need?", what_if = "What if CPU were 95%?",
          compare = "Which model is best?", coverage = "Are the prediction intervals trustworthy?",
          diagnostics = "Are the regression assumptions met?", classical = "Is the polynomial justified by an F-test?",
          early = "When did the early warning fire?", little = "Does Little's law hold?",
          breaking = "What is the breaking point?", data = "Tell me about the dataset",
          incident = "Draft an incident report", help = "hello there")
  for (intent in names(qs)) {
    for (ctx in list(scenario_ctx(), scenario_ctx(14000, 80, 60, 100, sla = 60, attack = "query_flood"))) {
      r <- run_offline(qs[[intent]], ctx, lab)
      expect_equal(r$intent, intent, info = qs[[intent]])
      expect_true(r$verification$ok, info = paste(intent, paste(r$verification$unverified, collapse = " ")))
      expect_gt(r$verification$total, 0)
      expect_gt(nchar(r$text), 40)
      expect_false(grepl("could not compute", r$text), info = paste(intent, r$text))
    }
  }
})

test_that("traffic scales are read from questions", {
  expect_equal(parse_scale("what if traffic doubles"), 2)
  expect_equal(parse_scale("cut traffic by 30%"), 0.7)
  expect_equal(parse_scale("traffic grows 20%"), 1.2)
  expect_true(is.na(parse_scale("how slow is it")))
  expect_equal(parse_what_if("What if CPU were 95%?"), list(indicator = "cpu_percent", new_value = 95))
  expect_equal(parse_what_if("what if packet rate hit 15k")$new_value, 15000)
})

test_that("the scripted stand-in for Claude walks the real loop", {
  skip_if_no_lab()
  withr_env <- Sys.getenv("LAB_FAKE_LLM")
  Sys.setenv(LAB_FAKE_LLM = "1")
  on.exit(Sys.setenv(LAB_FAKE_LLM = withr_env))
  expect_equal(analyst_mode(), "fake")
  r1 <- ask_analyst("Why is it slow?", scenario_ctx(), lab)
  expect_equal(r1$mode, "fake")
  expect_true(r1$verification$ok)
  expect_equal(r1$evidence[[1]]$tool, "explain_prediction")
  r2 <- ask_analyst("And how much should I rate limit?", scenario_ctx(), lab, history = r1$messages)
  expect_equal(r2$evidence[[1]]$tool, "traffic_headroom")
  expect_length(r2$messages, 8)
  r3 <- ask_analyst("Draft an incident report", scenario_ctx(), lab)
  expect_length(r3$evidence, 4)
  expect_length(r3$messages, 4)
  expect_length(r3$messages[[3]]$content, 4)
  for (q in c("How slow is it?", "What if CPU were 95%?", "What if traffic doubles?", "Which model is best?",
              "Are the intervals trustworthy?", "Are the regression assumptions met?", "Is the polynomial justified by an F-test?",
              "Does Little's law hold?", "What is the breaking point?", "Tell me about the dataset", "hello")) {
    r <- ask_analyst(q, scenario_ctx(14000, 80, 60, 100, sla = 60, attack = "query_flood"), lab)
    expect_true(r$verification$ok, info = paste(q, paste(r$verification$unverified, collapse = " ")))
    expect_false(r$retried, info = q)
  }
})

test_that("an API error surfaces as a typed error, without the key (opt-in network test)", {
  testthat::skip_if_not(identical(Sys.getenv("LAB_TEST_NETWORK"), "1"), "set LAB_TEST_NETWORK=1 to run")
  cfg <- utils::modifyList(llm_config(), list(timeout_s = 5))
  tr <- llm_http_transport(cfg, list(header = "x-api-key", value = "sk-test-invalid", source = "test"))
  skip_if_offline <- function() {
    ok <- tryCatch({ con <- url("https://api.anthropic.com", open = "rb"); close(con); TRUE }, error = function(e) FALSE)
    testthat::skip_if_not(ok, "no network")
  }
  skip_if_offline()
  err <- tryCatch(tr(list(model = "claude-opus-5-5", max_tokens = 10, messages = list(list(role = "user", content = "hi")))),
                  error = function(e) e)
  expect_s3_class(err, "llm_api_error")
  expect_equal(err$status, 401)
  expect_false(grepl("sk-test-invalid", conditionMessage(err), fixed = TRUE))
})

test_that("gateway mode turns on only when base URL, key and model are all set", {
  withr::local_envvar(LAB_FAKE_LLM = NA, LAB_OFFLINE = NA, LAB_LLM_BASE_URL = "https://gw.example/v1/",
                      LAB_LLM_API_KEY = "test-key", LAB_LLM_MODEL = "test-model")
  cfg <- llm_config()
  expect_true(cfg$gateway$enabled)
  expect_equal(cfg$gateway$base_url, "https://gw.example/v1")
  expect_equal(cfg$gateway$host, "gw.example")
  expect_equal(cfg$model, "test-model")
  expect_equal(analyst_mode(cfg), "gateway")
  withr::local_envvar(LAB_LLM_MODEL = NA)
  expect_false(llm_config()$gateway$enabled)
})

test_that("requests are translated to Chat Completions, tool calls and results included", {
  skip_if_no_lab()
  tools <- analyst_tools(lab)
  msgs <- list(list(role = "user", content = "How slow?"),
               list(role = "assistant", content = list(text_block("Let me check."), tool_call("predict_response_time", id = "t1"),
                                                       list(type = "tool_use", id = "t2", name = "what_if_one_indicator",
                                                            input = list(indicator = "cpu_percent", new_value = 95)))),
               list(role = "user", content = list(list(type = "tool_result", tool_use_id = "t1", content = '{"predicted_ms":60.8}', is_error = FALSE),
                                                  list(type = "tool_result", tool_use_id = "t2", content = '{"error":"x"}', is_error = TRUE))))
  body <- llm_request_body(utils::modifyList(llm_config(), list(model = "m1")), "SYSTEM PROMPT", tools, msgs)
  req <- to_openai_request(body)
  expect_equal(req$model, "m1")
  expect_equal(req$messages[[1]], list(role = "system", content = "SYSTEM PROMPT"))
  expect_equal(req$messages[[2]], list(role = "user", content = "How slow?"))
  a <- req$messages[[3]]
  expect_equal(a$content, "Let me check.")
  expect_equal(vapply(a$tool_calls, function(x) x$`function`$name, ""), c("predict_response_time", "what_if_one_indicator"))
  expect_equal(jsonlite::fromJSON(a$tool_calls[[2]]$`function`$arguments), list(indicator = "cpu_percent", new_value = 95))
  expect_equal(a$tool_calls[[1]]$`function`$arguments, "{}")
  expect_equal(req$messages[[4]], list(role = "tool", tool_call_id = "t1", content = '{"predicted_ms":60.8}'))
  expect_match(req$messages[[5]]$content, "^ERROR:")
  expect_length(req$tools, length(tools))
  expect_equal(req$tools[[1]]$type, "function")
  expect_true(jsonlite::validate(to_json(req)))
  expect_match(as.character(to_json(req)), '"parameters":{"type":"object"', fixed = TRUE)
})

test_that("Chat Completions replies are translated back, including bad arguments and stop reasons", {
  r <- from_openai_response(list(model = "m1", choices = list(list(finish_reason = "tool_calls", message = list(
    role = "assistant", content = NULL, tool_calls = list(
      list(id = "c1", type = "function", `function` = list(name = "what_if_one_indicator", arguments = '{"indicator":"cpu_percent","new_value":95}')),
      list(id = "c2", type = "function", `function` = list(name = "dataset_summary", arguments = "")),
      list(id = "c3", type = "function", `function` = list(name = "predict_response_time", arguments = "not json")))))),
    usage = list(prompt_tokens = 120, completion_tokens = 30)))
  expect_equal(r$stop_reason, "tool_use")
  expect_equal(vapply(r$content, `[[`, "", "type"), rep("tool_use", 3))
  expect_equal(r$content[[1]]$input$new_value, 95)
  expect_length(r$content[[2]]$input, 0)
  expect_equal(r$content[[3]]$input, list(unparsed_arguments = "not json"))
  expect_equal(r$usage$input_tokens, 120)
  stop_of <- function(fr, ...) from_openai_response(list(choices = list(list(finish_reason = fr, message = list(content = "hi", ...)))))$stop_reason
  expect_equal(stop_of("stop"), "end_turn")
  expect_equal(stop_of("length"), "max_tokens")
  expect_equal(stop_of("content_filter"), "refusal")
  expect_equal(stop_of("stop", refusal = "I can't help with that."), "refusal")
  parts <- from_openai_response(list(choices = list(list(finish_reason = "stop", message = list(content = list(list(type = "text", text = "a"), list(type = "text", text = "b")))))))
  expect_equal(parts$content[[1]]$text, "ab")
})

test_that("the gateway runs the full agent loop over HTTP and never leaks the key", {
  skip_if_no_lab()
  secret <- "gw-test-NOT-A-REAL-KEY-987"
  withr::local_envvar(LAB_FAKE_LLM = NA, LAB_OFFLINE = NA, LAB_LLM_BASE_URL = "https://gw.example/v1",
                      LAB_LLM_API_KEY = secret, LAB_LLM_MODEL = "test-model")
  seen <- list()
  reply <- function(x, status = 200) httr2::response(status_code = status, headers = list(`content-type` = "application/json"),
                                                     body = charToRaw(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))))
  httr2::local_mocked_responses(function(req) {
    d <- req$body$data
    payload <- jsonlite::fromJSON(if (is.raw(d)) rawToChar(d) else as.character(d), simplifyVector = FALSE)
    seen[[length(seen) + 1]] <<- list(url = req$url, payload = payload)
    if (length(seen) == 1) {
      return(reply(list(error = list(message = "Unsupported parameter: 'max_tokens'. Use 'max_completion_tokens' instead.")), 400))
    }
    if (!any(vapply(payload$messages, function(m) identical(m$role, "tool"), logical(1)))) {
      reply(list(model = "test-model", choices = list(list(finish_reason = "tool_calls", message = list(
        role = "assistant", content = NULL,
        tool_calls = list(list(id = "c1", type = "function", `function` = list(name = "predict_response_time", arguments = "{}"))))))))
    } else {
      reply(list(model = "test-model", choices = list(list(finish_reason = "stop", message = list(
        role = "assistant", content = "The server is within its SLA right now.")))))
    }
  })
  r <- ask_analyst("How slow is it?", scenario_ctx(), lab)
  expect_equal(r$mode, "gateway")
  expect_equal(r$model, "test-model")
  expect_equal(r$text, "The server is within its SLA right now.")
  expect_equal(vapply(r$evidence, `[[`, "", "tool"), "predict_response_time")
  expect_true(all(vapply(seen, function(x) x$url == "https://gw.example/v1/chat/completions", logical(1))))
  expect_null(seen[[2]]$payload$max_tokens)
  expect_equal(seen[[2]]$payload$max_completion_tokens, 16000)
  expect_equal(seen[[length(seen)]]$payload$messages[[4]]$role, "tool")
  expect_equal(r$messages[[length(r$messages)]]$content[[1]]$text, "The server is within its SLA right now.")

  httr2::local_mocked_responses(function(req) reply(list(error = list(message = "The API key is invalid or unavailable.")), 401))
  err <- tryCatch(ask_analyst("x", scenario_ctx(), lab), error = function(e) e)
  expect_s3_class(err, "llm_api_error")
  expect_match(conditionMessage(err), "Model gateway error \\(401, gw.example\\)")
  expect_false(grepl(secret, conditionMessage(err), fixed = TRUE))
})
