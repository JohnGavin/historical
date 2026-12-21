# hd_delta_z interface is stable (snapshot)

    Code
      args(hd_delta_z)
    Output
      function (z_is, z_oos, k_eff_count, n_sim = 5000L, seed = 42L) 
      NULL

---

    Code
      names(hd_delta_z(z_is, z_oos, k_eff_count = 5.41, n_sim = 200L, seed = 1L))
    Output
      [1] "delta_z"      "z_star_is"    "z_star_oos"   "threshold_99" "is_overfit"  

