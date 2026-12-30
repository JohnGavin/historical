# a set key that fails aborts with the redacted reason and does not fall back

    Code
      hl_fetch_fred_dtb3(api_key = key, fetch_api = api, fetch_csv = csv)
    Condition
      Error:
      x The FRED API request for DTB3 failed.
      i request to https://api.stlouisfed.org/x?api_key=<redacted>&file_type=json failed
      i FRED_API_KEY is set, so the keyless fredgraph.csv path is not tried.

