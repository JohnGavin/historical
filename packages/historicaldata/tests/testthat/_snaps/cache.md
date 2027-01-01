# hf:// addresses translate to https resolve URLs; anything else aborts

    Code
      to_https("https://example.org/x.parquet")
    Condition
      Error:
      ! Not an "hf://datasets/<owner>/<repo>[@rev]/<path>" address.
      x Got "https://example.org/x.parquet".

# a failed download gives NA for that name, a warning and no file

    Code
      res <- suppressMessages(hd_download("fundamentals"))
    Condition
      Warning:
      Failed to download fundamentals: cannot open URL: HTTP status was '404 Not Found'

