library(plumber)

# Create the API router.
api <- pr()

# Provide a simple endpoint to check that R is running.
api <- pr_get(
  api,
  "/health",
  function() {
    list(
      status = "ok",
      message = "DTS R API is running",
      r_version = R.version.string
    )
  },
  serializer = serializer_json(auto_unbox = TRUE)
)

# Listen only on this computer.
pr_run(
  api,
  host = "127.0.0.1",
  port = 8000,
  docs = FALSE
)
