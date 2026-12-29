library(aisdk.mcp)
s <- create_mcp_server("r-interop", page_size = 2)
s$add_tool(function(x) {
  cat("This belongs on stderr.\n")
  paste("Got", x)
}, "echo", parameters = aisdk::z_object(x = aisdk::z_string()))
s$add_tool(function() data.frame(id = 1L, score = pi), "table")
s$add_tool(function() {
  answer <- s$request_input(list(person = list(method = "elicitation/create",
    params = list(message = "Test name", requestedSchema = list(type = "object",
      properties = list(name = list(type = "string")), required = list("name"))))))
  s$progress(1, 2)
  s$progress(2, 2)
  answer$person$content$name
}, "ask")
s$add_resource("test://static", "static", read_fn = function() "resource")
s$add_tool(function() {
  s$resource_updated("test://static")
  "changed"
}, "update")
s$add_prompt("hello", function(p) paste("Hello", p$name),
             arguments = list(list(name = "name", required = TRUE)))
args <- commandArgs(TRUE)
if (length(args) == 2L && args[2] == "protected") {
  endpoint <- paste0("http://127.0.0.1:", args[1], "/mcp")
  s$listen_http(port = as.integer(args[1]),
    authorize = function(token) {
      if (token %in% c("test-user-a", "test-user-b")) token else FALSE
    },
    resource_metadata = list(resource = endpoint, authorization_servers = list(endpoint)))
} else if (length(args)) {
  s$listen_http(port = as.integer(args[1]))
} else {
  s$listen()
}
