# a gate check with no row for a table gets a table-level row, never PASS

    Code
      print(b2[order(b2$check_id), c("check_id", "scope", "level", "status", "reason")],
      row.names = FALSE)
    Output
       check_id   scope level  status
       G_FUTURE perp_4h table NOT RUN
           G_NA perp_4h table NOT RUN
             Q2 perp_4h table NOT RUN
             Q3 perp_4h table NOT RUN
                                                                      reason
       the gate saved no result for this check: perp_4h: the file is missing
       the gate saved no result for this check: perp_4h: the file is missing
       the gate saved no result for this check: perp_4h: the file is missing
       the gate saved no result for this check: perp_4h: the file is missing

# the builder, the arrow reader and the writer agree: ok, and equal frames

    Code
      print(data.frame(column = names(back$data), type = vapply(back$data, function(v)
        class(v)[1], character(1)), row.names = NULL), row.names = FALSE)
    Output
                column      type
        schema_version   integer
                run_id character
         code_revision character
             judged_at   POSIXct
            bars_state character
              row_kind character
              check_id character
                  role character
                 scope character
                 grain character
           market_type character
                 level character
                market character
             pair_name character
            comparison character
                status character
             n_problem   integer
                reason character
          detail_class character
              last_bar   POSIXct
                 value   numeric
            value_name character
                   day      Date
            grains_out character
       column_position   integer
           column_name character
           column_type character
                n_rows   numeric
             first_bar   POSIXct

# each fault gives 'invalid' with its own message

    Code
      cat(r1$reason, r2$reason, r3$reason, r4$reason, r5$reason, r6$reason, r7$reason,
      r8$reason, r9$reason, sep = "\n")
    Output
      x quality results: column schema_version is 2, this code reads version 1
      x quality results: column reason is missing
      i all missing: "reason"
      x quality results: column status has value "PASSED" outside its vocabulary
      i allowed: "PASS", "FAIL", "INDETERMINATE", "NOT RUN", and "shown"
      x quality results: column check_id has value "Q99" outside its vocabulary
      i allowed: "Q1", "Q2", "Q3", "G_NA", "G_FUTURE", "GATE", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q9P", "Q10", and "EXU"
      x quality results: column run_id has more than one value: "other" and "77"
      x quality results: column (key) has a duplicate row: row_kind=check, check_id=Q4, level=market, scope=perp 15m/1h/1d, market=BTC, comparison=daily high = max hourly high, day=NA, column_position=NA
      i 1 duplicate row in all
      x quality results: column extra is not part of version 1
      i all extra: "extra"
      x quality results: column n_problem must be integer, not <numeric>
      x quality results: column status is NA in 1 row that must carry it (check)

# the writer refuses a temporary folder inside the stage, or absent, and leaves the stage as it was

    Code
      msg(x, path, inside)
    Output
      x the temporary folder '<path> is inside the stage '<path>
      i a stray file in the stage would block the whole publish 
    Code
      msg(x, path, file.path(withr::local_tempdir(), "nope"))
    Output
      x the temporary folder '<path> does not exist 

