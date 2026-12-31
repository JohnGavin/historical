# a malformed vocabulary aborts: duplicate row, parent not a class, missing word

    Code
      mt_read_vocab(dup, .venues_p)
    Condition
      Error in `mt_vocab_malformed()`:
      x The market vocabulary is not valid
      i a row is listed twice: value / instrument_type / perpetual /

---

    Code
      mt_read_vocab(bad_parent, .venues_p)
    Condition
      Error in `mt_vocab_malformed()`:
      x The market vocabulary is not valid
      i a subclass has a parent that is not a class: equities

---

    Code
      mt_read_vocab(no_word, .venues_p)
    Condition
      Error in `mt_vocab_malformed()`:
      x The market vocabulary is not valid
      i a word row is missing for role: not_read

# a malformed mapping aborts; the allowed class and subclass pairs are accepted

    Code
      mt_read_map(.map_with(row("stock", "")), .vocab)
    Condition
      Error in `mt_map_malformed()`:
      x The market mapping file is not valid
      i asset_class outside the vocabulary: stock

---

    Code
      mt_read_map(.map_with(row("equity", "yield")), .vocab)
    Condition
      Error in `mt_map_malformed()`:
      x The market mapping file is not valid
      i class and subclass are not an allowed pair: equity / yield

# the published class_source has four defined shapes; any other aborts

    Code
      mt_source_hyperliquid(.pub("xyz:D", class_source = "guess: x"), .vocab)
    Condition
      Error in `mt_source_malformed()`:
      x The Hyperliquid market table is not in the expected form
      i class_source has an undefined shape: guess: x

# a source value with no mapping row aborts naming it; nothing is guessed

    Code
      .apply_pub(weather)
    Condition
      Error in `mt_unmapped_abort()`:
      x A source value has no mapping row
      i annotation_category: weather
      i add a row to the mapping file, or fix the source

# coverage: PASS / FAIL / INDETERMINATE, falsified by a planted market

    Code
      str(mt_coverage(planted, .vocab))
    Output
      List of 7
       $ status                : chr "FAIL"
       $ reason                : chr "1 live market(s) read but with no asset class"
       $ n_live                : int 2
       $ unspecified_class     : chr "xyz:TSLA"
       $ not_read              : chr(0) 
       $ unmapped              : chr(0) 
       $ n_subclass_unspecified: int 1

# the published class word: read right to left; a pair with no word aborts, or is unclassified

    Code
      mt_legacy_hl_class(data.frame(asset_class = "other", asset_subclass = "unspecified"),
      .vocab)
    Condition
      Error in `mt_legacy_hl_class()`:
      x A class and subclass have no word in today's published classes
      i "other / unspecified"

# the job's table on fixtures: the targets' path reads back as its class on every row

    Code
      print(table(m$asset_class, m$asset_subclass))
    Output
                   
                    currency_pair index leveraged_fund private_company
        commodity               0     0              0               0
        crypto                  0     0              0               0
        equity                  0     2              1               1
        fx                      1     0              0               0
        not_read                0     0              0               0
        rates                   0     0              0               0
        unspecified             0     0              0               0
                   
                    single_commodity single_stock unspecified
        commodity                  2            0           0
        crypto                     0            0           4
        equity                     0            4           2
        fx                         0            0           0
        not_read                   0            0           1
        rates                      0            0           1
        unspecified                0            0           2

# a coverage result that is not PASS warns; PASS is silent; the value comes back

    Code
      out_nr <- mt_coverage_warn(nr)
    Condition <rlang_warning>
      Warning:
      ! Market coverage is INDETERMINATE
      i 1 live market(s) were not read
      i Markets affected: xyz:TSLA

---

    Code
      out_fl <- mt_coverage_warn(fl)
    Condition <rlang_warning>
      Warning:
      ! Market coverage is FAIL
      i 1 live market(s) read but with no asset class
      i Markets affected: BTC

