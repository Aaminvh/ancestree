# Updating the web app

The live app is at **https://aminvahdati.shinyapps.io/ancestree/** (shinyapps.io account
`aminvahdati`). The server runs `deploy/app.R`, which loads the package from GitHub.

This file contains no keys or passwords. Never commit them to GitHub.

## One-time setup on a computer

1. Install R and RStudio, then in R:

   ```r
   install.packages(c("remotes", "rsconnect"))
   ```

2. **shinyapps.io login.** Go to shinyapps.io → *Account* → *Tokens*. Click *Show*, then
   *Show secret*, and copy the `rsconnect::setAccountInfo(...)` command. Run it once in the
   RStudio Console. It is saved on that computer.

3. **OpenAlex API key** (gives the app a large daily allowance). Create a plain text file
   `deploy/.Renviron` in this project with one line, followed by an empty line:

   ```
   OPENALEX_API_KEY=your-key-here
   ```

   Replace `your-key-here` with the key from https://openalex.org/settings/api. Sign in
   there to see the key or make a new one. `.Renviron` is listed in `.gitignore`, so it
   stays off GitHub, but it is uploaded with the app.

## Updating the app after a change

1. Push the code changes to GitHub (`Aaminvh/ancestree`, branch `main`).
2. In R, from the `ancestree` project folder:

   ```r
   remotes::install_github("Aaminvh/ancestree", force = TRUE, upgrade = "never")
   rsconnect::deployApp("deploy", appName = "ancestree", account = "aminvahdati",
                        server = "shinyapps.io", forceUpdate = TRUE)
   ```

   Wait for "Successfully deployed".

## Checking it worked

Open the app link, paste one DOI (e.g. `10.1016/j.kint.2020.07.035`) and click *Search*.
The references should appear within a minute or two.

## Troubleshooting

* **"daily OpenAlex allowance has been used up"**: the key is missing or wrong in
  `deploy/.Renviron`. Fix it and redeploy. Without a key, the allowance resets at
  midnight UTC.
* **`setAccountInfo` error**: the token or secret was copied wrongly. Click
  *Show secret* and copy the full command again.
* **Tests** (optional, before deploying): `testthat::test_local(".")`.
