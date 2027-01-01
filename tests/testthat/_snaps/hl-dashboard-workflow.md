# the gate reads the weekly job's conclusion with three outcomes, and a dispatch skips it on purpose

    Code
      print(c(jobs = names(.wd()$jobs), triggers = names(.wd_on(.wd())), on_types = unlist(
        .wd_on(.wd())$workflow_run$types)))
    Output
                    jobs1               jobs2           triggers1           triggers2 
                   "gate"         "dashboard"      "workflow_run" "workflow_dispatch" 
                 on_types 
              "completed" 

# the steps run in order: build, check facts, publish, read back; nothing writes to the repository

    Code
      print(nm)
    Output
       [1] "actions/checkout@11bd71901bbe5b1630ceea73d27597364c9af683"     
       [2] "Preflight, secrets configured"                                 
       [3] "r-lib/actions/setup-r@f9a764fea8d5c63df6ef9a5c7795bf7deb5d7e05"
       [4] "Install system dependencies"                                   
       [5] "Install R dependencies"                                        
       [6] "Install the Hugging Face CLI (pinned)"                         
       [7] "Pin the dataset revision"                                      
       [8] "Download the tables"                                           
       [9] "Build the files"                                               
      [10] "Every data-fact of the page has a value"                       
      [11] "Publish to Hugging Face (one commit)"                          
      [12] "Read back over the public URL"                                 
      [13] "Keep the staged files as an artifact"                          

