name: Veille quotidienne

on:
  schedule:
    - cron: "17 5 * * *"          # 05:17 heure de Paris
      timezone: "Europe/Paris"
    - cron: "43 6 * * *"          # créneaux de secours si GitHub saute le premier
      timezone: "Europe/Paris"
    - cron: "13 8 * * *"
      timezone: "Europe/Paris"
  workflow_dispatch:               # bouton « Run workflow » pour lancer à la main
  push:
    branches: [main]
    paths: ["themes.txt", "R/**", "docs/index.html", ".github/workflows/veille.yml"]

permissions:
  contents: write
  pages: write
  id-token: write

concurrency:
  group: veille
  cancel-in-progress: false

env:
  LANG: C.UTF-8
  LC_ALL: C.UTF-8

jobs:
  veille:
    runs-on: ubuntu-latest
    timeout-minutes: 40
    environment:
      name: github-pages
      url: ${{ steps.deploiement.outputs.page_url }}
    steps:
      - uses: actions/checkout@v5

      - uses: r-lib/actions/setup-r@v2
        with:
          use-public-rspm: true

      - name: Paquets R
        run: Rscript -e 'install.packages(c("httr2", "xml2", "jsonlite"))'

      - name: Collecte et synthèses
        env:
          ANTHROPIC_API_KEY: ${{ secrets.ANTHROPIC_API_KEY }}
          NCBI_EMAIL: ${{ secrets.NCBI_EMAIL }}
          NCBI_API_KEY: ${{ secrets.NCBI_API_KEY }}
          OPENALEX_API_KEY: ${{ secrets.OPENALEX_API_KEY }}
        run: Rscript R/veille.R

      - name: Enregistrer les données
        run: |
          git config user.name "github-actions[bot]"
          git config user.email "41898283+github-actions[bot]@users.noreply.github.com"
          git add docs
          git diff --cached --quiet || git commit -m "Veille du $(TZ=Europe/Paris date +%F)"
          git pull --rebase --autostash
          git push

      - uses: actions/configure-pages@v5
      - uses: actions/upload-pages-artifact@v4
        with:
          path: docs
      - id: deploiement
        uses: actions/deploy-pages@v4
