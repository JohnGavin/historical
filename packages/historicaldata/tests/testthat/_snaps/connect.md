# a failed httpfs set-up aborts with the cause and is retried

    Code
      historicaldata:::hd_ensure_httpfs(dbExecute = boom, state = st)
    Condition
      Error:
      ! The httpfs extension could not be installed or loaded.
      x no network to download the extension
      i Every "hf://" and other remote read needs it.

# hd_connect() closes its connection and aborts when httpfs cannot be set up

    Code
      historicaldata::hd_connect()
    Condition
      Error:
      ! The httpfs extension could not be installed or loaded.
      x no network to download the extension
      i Every "hf://" and other remote read needs it.

