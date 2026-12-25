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

