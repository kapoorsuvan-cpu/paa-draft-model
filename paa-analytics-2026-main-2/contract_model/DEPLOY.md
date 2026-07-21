# Deploying the PAA contract model

The deployment directory is this `contract_model` directory, not the repository root.

## Test locally

From this directory, run:

```r
renv::restore()
shiny::runApp()
```

## Deploy to shinyapps.io

1. Create or sign in to a shinyapps.io account.
2. Open **Account > Tokens**, add a token, and copy the `setAccountInfo` command.
3. Run the following from an R console, replacing the account placeholders:

```r
install.packages("rsconnect")

rsconnect::setAccountInfo(
  name = "YOUR_ACCOUNT",
  token = "YOUR_TOKEN",
  secret = "YOUR_SECRET"
)

rsconnect::deployApp(
  appDir = ".",
  appName = "paa-contract-model"
)
```

Do not commit the shinyapps.io token or secret.

## Refresh the bundled data

The deployed app uses bundled 2025 season statistics and 2020-2026 recruiting
data so it does not depend on external API calls while serving users. To update
the snapshot, run this from the app directory and redeploy:

```r
source("refresh_data.r")
```
