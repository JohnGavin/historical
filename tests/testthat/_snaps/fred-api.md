# an API error object aborts

    Code
      fred_parse_observations(err, "DGS10")
    Condition
      Error in `fred_parse_observations()`:
      x FRED API error for "DGS10".
      i Code 400: Bad Request. The value for variable api_key is not registered.

# a response without observations aborts

    Code
      fred_parse_observations("{\"count\":0}", "DGS10")
    Condition
      Error in `fred_parse_observations()`:
      x FRED response for "DGS10" has no observations field.

