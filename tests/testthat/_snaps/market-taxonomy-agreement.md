# planted: a sixth word, a changed regex character, a new class-map row each go red

    Code
      .disagreements(.map, .vocab, six, cm)
    Output
      [1] "annotation word weather has no mapping row"

# the job's table on fixtures: the mapping reads back as its class on every row

    Code
      print(table(m$asset_class, m$asset_subclass))
    Output
                 
                  currency_pair index leveraged_fund private_company single_commodity
        commodity             0     0              0               0                2
        crypto                0     0              0               0                0
        equity                0     2              1               1                0
        fx                    1     0              0               0                0
        not_read              0     0              0               0                0
        rates                 0     0              0               0                0
                 
                  single_stock unspecified
        commodity            0           0
        crypto               0           4
        equity               4           2
        fx                   0           0
        not_read             0           3
        rates                0           1

