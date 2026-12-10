# Deployment Guide

## Development Workflow

### 1. Develop & Test Locally

Work in this folder (`/Users/claireboulange/Desktop/modules/06_survey_data_fetcher`):

```r
# Make your code changes to app.R, R/*.R, etc.

# Test locally
shiny::runApp()
```

### 2. Commit Your Changes

```bash
git add <files you changed>
git commit -m "Add feature X"
git push origin main  # GitHub (FASTR-Analytics/survey-data-fetcher)
```

### 3. Publish to Hugging Face

```bash
./deploy_to_hf.sh
```

This checks that you are on `main` with no uncommitted changes, then runs
`git push huggingface main`. Hugging Face rebuilds the app (~5 min).

Only committed files are published. Local files that are not in git (PDFs,
scratch CSVs at the top level) never go to Hugging Face.

### Manual Publishing (if needed)

```bash
git push huggingface main
```

## Logging in to Hugging Face

Publishing needs a Hugging Face access token with **Write** permission.
Create one at huggingface.co → Settings → Access Tokens → Create new token.
When git asks for a password, enter your Hugging Face username and paste the
token as the password. The Mac keychain remembers it.

Never write the token into a git remote URL or into `.git/config`.

### HuggingFace URLs

- **Live App**: https://huggingface.co/spaces/CIJBoulange/survey-data-fetcher
- **Build Logs**: https://huggingface.co/spaces/CIJBoulange/survey-data-fetcher/logs

## Build Time

- First build: ~15-20 minutes
- Subsequent builds: ~5 minutes (with optimized Dockerfile)
- The app auto-restarts after build completes

## Troubleshooting

**Build fails?**
- Check logs at: https://huggingface.co/spaces/CIJBoulange/survey-data-fetcher/logs
- Common issues: missing packages, binary files (use CSV not Excel)

**App crashes?**
- Check runtime logs (same URL as build logs)
- Test locally first with `shiny::runApp()`

**Push refused (authentication)?**
- The saved token was revoked or expired. Create a new Write token (see above).

**Changes not appearing?**
- Wait for build to complete (~5 min)
- Check what Hugging Face has: `git fetch huggingface && git log -1 huggingface/main`
