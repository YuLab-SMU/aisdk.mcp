root <- commandArgs(TRUE)
if (length(root)) pkgload::load_all(root[[1L]], quiet = TRUE) else library(aisdk.mcp)
server <- create_mcp_server("roundtrip", page_size = 1)
server$add_tool(function() {
  cat("diagnostics from a tool\n")
  "pong"
}, "noop")
server$add_tool(function(x) {
  server$progress(1, 2)
  server$progress(2, 2)
  list(x = x)
}, "echo", parameters = aisdk::z_object(x = aisdk::z_string()))
server$add_tool(function() {
  answer <- server$request_input(list(ask = list(method = "elicitation/create",
    params = list(message = "Name?", requestedSchema = list(type = "object",
      properties = list(name = list(type = "string")), required = list("name"))))))
  answer$ask$content$name
}, "ask")
server$add_tool(function() {
  for (i in seq_len(100L)) {
    server$progress(i, 100)
    Sys.sleep(0.01)
  }
  "done"
}, "slow")
server$add_resource("data://one", "one", read_fn = function() as.raw(1:3))
server$add_resource_template("data://item/{id}", "item", function(p) p$id)
server$add_prompt("hello", function(p) paste("Hello", p$name),
                  arguments = list(list(name = "name", required = TRUE)))
server$listen()
