# the dashboard-freshness check step cannot lose its exit status behind tee (#1283)

    Code
      cat(step$shell, "\n")
    Output
      bash 

---

    Code
      cat(step$run)
    Output
      set -o pipefail
      nix develop --command Rscript scripts/check_dashboard_freshness.R --data-staleness \
        | tee ./dashboard-freshness-out.md

# the dashboard-freshness schedule-failure step comments on the open issue, else opens one, with no duplicate per Monday

    Code
      cat(txt)
    Output
      # gh's --search is fuzzy: keep only an EXACT title match, so a failing Monday
      # comments on the open issue instead of opening a duplicate.
      MATCH_NUMBER="$(gh issue list --repo "$GITHUB_REPOSITORY" --state open \
        --search "$TITLE" --json number,title \
        --jq '[.[] | select(.title == env.TITLE)][0].number // empty')"
      if [[ -n "$MATCH_NUMBER" ]]; then
        gh issue comment "$MATCH_NUMBER" --repo "$GITHUB_REPOSITORY" --body-file ./dashboard-freshness-out.md
      else
        gh issue create --repo "$GITHUB_REPOSITORY" --title "$TITLE" \
          --body-file ./dashboard-freshness-out.md --label "bug,theme:infra,dashboard-freshness"
      fi

