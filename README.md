# NFL Numbers

NFL metrics and analysis, built with [Quarto](https://quarto.org) and published free on Cloudflare Pages (and GitHub Pages).

- Write a new post: add a folder under `posts/` with an `index.qmd` file.
- Publish: push to `main`. The workflow in `.github/workflows/publish.yml` builds the site, puts it live on GitHub Pages, and copies the built site to the `cloudflare-site` branch, which Cloudflare Pages serves.
- Data: [nflverse](https://github.com/nflverse) play-by-play.
