# the publish job is fail-closed: every fact holds on the real workflow

    Code
      print(unlist(f))
    Output
                 publish_calls_upload_on_stage 
                                          TRUE 
                        publish_has_policy_env 
                                          TRUE 
                                no_if_on_token 
                                          TRUE 
              publish_if_is_dry_run_expression 
                                          TRUE 
                          token_not_in_job_env 
                                          TRUE 
      token_in_exactly_check_preflight_publish 
                                          TRUE 
                    check_exits_3_before_build 
                                          TRUE 
                                  pin_is_2_4_0 
                                          TRUE 
                           no_unpinned_install 
                                          TRUE 
                       old_uploader_not_called 
                                          TRUE 

# a planted fault turns exactly its fact red

    Code
      print(res)
    Output
         publish_calls_upload_on_stage           publish_has_policy_env 
                                  TRUE                             TRUE 
      publish_if_is_dry_run_expression                   no_if_on_token 
                                  TRUE                             TRUE 
                          pin_is_2_4_0              no_unpinned_install 
                                  TRUE                             TRUE 
            check_exits_3_before_build             token_not_in_job_env 
                                  TRUE                             TRUE 

