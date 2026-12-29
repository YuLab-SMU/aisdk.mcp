# Fixture for @modelcontextprotocol/conformance. All requests go through
# the public server API. Only listen on loopback with synthetic test data.
library(aisdk.mcp)
server <- create_mcp_server("aisdk-conformance")
add_prompt <- function(name, render, arguments = list()) {
  server$add_prompt(name, render, arguments, description = paste("Render", name))
}
add <- function(name, fn, schema = NULL) {
  server$add_tool(fn, name, parameters = schema)
}
text <- function(value) list(type = "text", text = value)
embed <- function(uri) list(type = "resource", resource = list(
  uri = uri, mimeType = "text/plain", text = "Embedded resource content"))
png <- openssl::base64_decode(paste0("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwC",
  "AAAAC0lEQVR42mP8/x8AAwMCAO+jRZkAAAAASUVORK5CYII="))
image <- mcp_media(png)
audio <- mcp_media(openssl::base64_decode(
  "UklGRiYAAABXQVZFZm10IBAAAAABAAEAQB8AAEAfAAABAAgAZGF0YQIAAACAgA=="), "audio/wav")
add("test_simple_text", function() "This is a simple text response.")
add("test_image_content", function() image)
add("test_audio_content", function() audio)
add("test_embedded_resource", function() embed("test://embedded-resource"))
add("test_multiple_content_types", function() list(
  content = list(text("Mixed content"), image, embed("test://mixed-content-resource"))))
add("test_tool_with_progress", function() {
  for (i in 1:3) server$progress(i, 3, paste("Step", i))
  "Progress complete"
})
log_tool <- function() {
  for (i in 1:3) server$log_message("info", paste("Log", i), "fixture")
  "Logging complete"
}
add("test_tool_with_logging", log_tool)
add("test_logging_tool", log_tool)
add("test_error_handling", function() stop("Intentional test error"))
add("test_dynamic_tool", function() "Dynamic tool")
add("test_trigger_tool_change", function() {
  add("test_dynamic_tool", function() "Updated tool")
  "Updated"
})
add("test_trigger_prompt_change", function() {
  add_prompt("dynamic", function(args) "Updated prompt")
  "Updated"
})
add("test_headers", function(region) region, list(type = "object", properties = list(
  region = list(type = "string", `x-mcp-header` = "Region"))))
string <- list(type = "string")
required <- function(field) list(required = list(field))
address <- list(`$anchor` = "addressDef", type = "object", properties = list(
  street = string, city = string))
add("json_schema_2020_12_tool", function(...) "OK", list(
  `$schema` = "https://json-schema.org/draft/2020-12/schema",
  type = "object", `$defs` = list(address = address),
  properties = list(name = string, address = list(`$ref` = "#/$defs/address"),
    contactMethod = list(type = "string", enum = list("phone", "email")),
    phone = string, email = string),
  allOf = list(list(anyOf = list(required("phone"), required("email")))),
  `if` = list(properties = list(contactMethod = list(const = "phone")),
              required = list("contactMethod")),
  then = required("phone"), `else` = required("email"), additionalProperties = FALSE
))

server$add_resource("test://static-text", "Static Text", read_fn = function() "This is a static text resource.")
server$add_resource("test://static-binary", "Static Binary", mime_type = "image/png", read_fn = function() png)
server$add_resource("test://watched-resource", "Watched", read_fn = function() "Watched")
server$add_resource_template("test://template/{id}/data", "Template", function(args) paste("Data for", args$id))
add_prompt("test_simple_prompt", function(args) "This is a simple prompt.")
argument <- function(name) list(name = name, required = TRUE)
add_prompt("test_prompt_with_arguments", function(args) paste(args$arg1, args$arg2),
                  list(argument("arg1"), argument("arg2")))
add_prompt("test_prompt_with_embedded_resource", function(args) {
  list(list(role = "user", content = embed(args$resourceUri)))
}, list(argument("resourceUri")))
add_prompt("test_prompt_with_image", function(args) {
  list(list(role = "user", content = image), list(role = "user", content = text("Describe this image")))
})
server$set_completion(function(ref, argument, context) paste0(argument$value, 1:3))

form <- function(properties, required = names(properties)) {
  list(method = "elicitation/create", params = list(
    message = "Provide the requested test values",
    requestedSchema = list(type = "object", properties = properties, required = as.list(required))))
}
ask <- function(...) server$request_input(list(...))
user <- form(list(name = string))
confirmation <- form(list(ok = list(type = "boolean")))
sample_request <- list(method = "sampling/createMessage", params = list(
  messages = list(list(role = "user", content = text("What is the capital of France?"))),
  maxTokens = 100L))
sample_tool <- function() ask(capital_question = sample_request)$capital_question$content$text
name_tool <- function() paste0("Hello, ", ask(user_name = user)$user_name$content$name, "!")
add("test_missing_capability", sample_tool)
add("test_streaming_elicitation", name_tool)
add("test_sampling", function(prompt) {
  request <- sample_request
  request$params$messages[[1]]$content$text <- prompt
  ask(sample = request)$sample$content$text
})
add("test_elicitation", function(message) {
  request <- form(list(username = string, email = string))
  request$params$message <- message
  ask(answer = request)$answer
})
add("test_elicitation_sep1034_defaults", function() {
  ask(defaults = form(list(
    name = list(type = "string", default = "John Doe"),
    age = list(type = "integer", default = 30),
    score = list(type = "number", default = 95.5),
    status = list(type = "string", enum = list("active", "inactive", "pending"), default = "active"),
    verified = list(type = "boolean", default = TRUE)
  ), character()))
})
choices <- function(kind) lapply(1:3, function(i) {
  list(const = paste0("value", i), title = paste(c("First", "Second", "Third")[i], kind))
})
options3 <- list(type = "string", enum = as.list(paste0("option", 1:3)))
add("test_elicitation_sep1330_enums", function() {
  ask(enums = form(list(
    untitledSingle = options3,
    titledSingle = list(type = "string", oneOf = choices("Option")),
    legacyEnum = list(type = "string", enum = as.list(paste0("opt", 1:3)),
                      enumNames = list("Option One", "Option Two", "Option Three")),
    untitledMulti = list(type = "array", items = options3, minItems = 1, maxItems = 3),
    titledMulti = list(type = "array", items = list(anyOf = choices("Choice")),
                       minItems = 1, maxItems = 3)
  ), character()))
})
input <- function(suffix, fn) add(paste0("test_input_required_result_", suffix), fn)
input("elicitation", function() {
  who <- server$request_input(list(user_name = user), require_state = FALSE)
  paste0("Hello, ", who$user_name$content$name, "!")
})
input("sampling", sample_tool)
input("list_roots", function() ask(client_roots = list(method = "roots/list"))$client_roots)
confirm <- function() {
  ask(confirm = confirmation)
  "state-ok: requestState validated"
}
input("request_state", confirm)
input("tampered_state", confirm)
input("multiple_inputs", function() {
  result <- ask(user_name = user, greeting = sample_request, roots = list(method = "roots/list"))
  paste(result$user_name$content$name, result$greeting$content$text)
})
input("multi_round", function() {
  who <- ask(step1 = user)$step1$content$name
  color <- ask(step2 = form(list(color = string)))$step2$content$color
  paste(who, color)
})
input("capabilities", function() {
  caps <- server$client_capabilities()
  if (!is.null(caps$sampling)) sample_tool() else if (!is.null(caps$elicitation)) name_tool() else "OK"
})
add_prompt("test_input_required_result_prompt", function(args) {
  ask(user_context = form(list(context = string)))$user_context$content$context
})
server$add_tool(function(name) paste0("Hello, ", name, "!"), "greet",
                parameters = list(type = "object", properties = list(name = string)))
server$add_tool(function(seconds, label = "") {
  mcp_task(function(seconds, label) {
    Sys.sleep(seconds)
    paste("Computed", label)
  }, list(seconds, label))
}, "slow_compute", parameters = list(type = "object", properties = list(
  seconds = list(type = "number", minimum = 0, maximum = 120), label = string),
  required = list("seconds")), task_support = "optional")
server$add_tool(function() mcp_task(function() {
  list(content = list(list(type = "text", text = "Tool error")), isError = TRUE)
}), "failing_job", task_support = "required")
server$add_tool(function() mcp_task(function() stop("Worker error")),
                "protocol_error_job", task_support = "required")
confirm_file <- form(list(confirm = list(type = "boolean")))
server$add_tool(function(filename) {
  mcp_task(function(filename, inputs) {
    if (isTRUE(inputs$decision$content$confirm)) paste("Confirmed", filename) else "Declined"
  }, list(filename), list(decision = confirm_file))
}, "confirm_delete", parameters = list(type = "object", properties = list(filename = string)),
  task_support = "required")
server$add_tool(function() {
  mcp_task(function(inputs) paste("Received", length(inputs)),
           input_requests = list(first = user, second = confirm_file))
}, "multi_input", task_support = "required")
server$add_tool(function() {
  who <- ask(user_name = user)$user_name$content$name
  mcp_task(function(who) paste("Hello", who), list(who))
}, "test_tool_with_task", task_support = "required")

server$add_skill(list(
  "SKILL.md" = "---\nname: example\ndescription: Example skill\n---\nUse the reference.\n",
  "references/guide.md" = "Reference text.\n", "data.bin" = as.raw(c(1, 2, 3))
))
add("test_reconnection", function() "Reconnected")
server$listen_http(port = as.integer(commandArgs(TRUE)[[1L]]), poll_tools = "test_reconnection")
