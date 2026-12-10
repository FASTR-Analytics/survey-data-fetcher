#!/bin/bash
# Publish the Survey Data Fetcher to Hugging Face
# Usage: ./deploy_to_hf.sh
#
# Sends the committed main branch straight to the Hugging Face Space
# (git remote "huggingface"). Only committed files are published:
# commit your changes (and push them to GitHub) first.

set -e  # Exit on error

GREEN='\033[0;32m'
BLUE='\033[0;34m'
YELLOW='\033[1;33m'
NC='\033[0m' # No Color

cd "$(dirname "$0")"

if [ "$(git branch --show-current)" != "main" ]; then
    echo -e "${YELLOW}You are not on main. Switch to main first: git checkout main${NC}"
    exit 1
fi

if ! git diff --quiet || ! git diff --cached --quiet; then
    echo -e "${YELLOW}You have uncommitted changes to tracked files. Commit them first.${NC}"
    exit 1
fi

echo -e "${BLUE}→${NC} Publishing main ($(git rev-parse --short HEAD)) to Hugging Face..."
git push huggingface main
echo -e "${GREEN}✓ Published.${NC} The Space rebuilds in about 5 minutes."
echo -e "App:        ${GREEN}https://huggingface.co/spaces/CIJBoulange/survey-data-fetcher${NC}"
echo -e "Build logs: ${GREEN}https://huggingface.co/spaces/CIJBoulange/survey-data-fetcher/logs${NC}"
