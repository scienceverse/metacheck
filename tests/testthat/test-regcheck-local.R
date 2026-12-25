test_that("the local RegCheck server started with Python strips OPENAI_API_KEY and sets OLLAMA_EMBEDDING_MODEL", {
  skip_if_not_installed("processx")
  skip_on_os("windows")
  # with the key it sends the texts to OpenAI, also with client = "ollama". In
  # place of the server, a script that prints the env vars and stops.
  venv <- withr::local_tempdir()
  dir.create(file.path(venv, "bin"))
  uvicorn <- file.path(venv, "bin", "uvicorn")
  writeLines(c(
    "#!/bin/sh",
    "echo \"key=[${OPENAI_API_KEY-not set}] model=[$OLLAMA_MODEL] embed=[${OLLAMA_EMBEDDING_MODEL-not set}]\"",
    "exit 1"
  ), uvicorn)
  Sys.chmod(uvicorn, "755")
  local_mocked_bindings(.regcheck_venv_dir = function() venv, .package = "metacheck")

  withr::with_envvar(
    c(OPENAI_API_KEY = "sk-test", REGCHECK_API_TOKEN = "x", OLLAMA_MODEL = NA, OLLAMA_EMBEDDING_MODEL = NA),
    expect_error(
      suppressMessages(regcheck_start_local("python", model = "llama3.2", port = 65001)),
      "key=[] model=[llama3.2] embed=[nomic-embed-text-v2-moe]",
      fixed = TRUE
    )
  )

  # Respects a user-configured OLLAMA_EMBEDDING_MODEL
  withr::with_envvar(
    c(OPENAI_API_KEY = "sk-test", REGCHECK_API_TOKEN = "x", OLLAMA_MODEL = NA, OLLAMA_EMBEDDING_MODEL = "mxbai-embed-large"),
    expect_error(
      suppressMessages(regcheck_start_local("python", model = "llama3.2", port = 65001)),
      "key=[] model=[llama3.2] embed=[mxbai-embed-large]",
      fixed = TRUE
    )
  )
})
