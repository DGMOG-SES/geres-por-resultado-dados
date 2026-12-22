#!/usr/bin/env bash
# Publica o que mudou em dados/. Roda depois de cada fonte, para que uma fonte
# lenta não segure as outras.
set -euo pipefail
git config user.name "github-actions[bot]"
git config user.email "41898282+github-actions[bot]@users.noreply.github.com"
git add dados
if git diff --cached --quiet; then
  echo "Sem mudanças."
else
  git commit -m "Atualiza $1 ($(date +%Y-%m-%d))"
  git pull --rebase -X theirs origin "$GITHUB_REF_NAME"
  git push
fi
