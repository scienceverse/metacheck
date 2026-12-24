test_that("the local RegCheck server started with Python does not get an OpenAI key", {
  skip_if_not_installed("processx")
  skip_on_os("windows")
  # with the key it sends the texts to OpenAI, also with client = "ollama". In
  # place of the server, a script that prints the key and stops
  venv <- withr::local_tempdir()
  dir.create(file.path(venv, "bin"))
  uvicorn <- file.path(venv, "bin", "uvicorn")
  writeLines(c("#!/bin/sh", "echo \"key=[${OPENAI_API_KEY-not set}] model=[$OLLAMA_MODEL]\"", "exit 1"), uvicorn)
  Sys.chmod(uvicorn, "755")
  withr::local_envvar(OPENAI_API_KEY = "sk-test", REGCHECK_API_TOKEN = "x", OLLAMA_MODEL = NA)
  local_mocked_bindings(.regcheck_venv_dir = function() venv, .package = "metacheck")
  expect_error(suppressMessages(regcheck_start_local("python", model = "llama3.2", port = 65001)),
               "key=[] model=[llama3.2]", fixed = TRUE)
})
