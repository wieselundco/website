

## Notes for publishers


[![Netlify Status](https://api.netlify.com/api/v1/badges/daf44d97-4a2f-4da6-88b2-d45ea8bc36b1/deploy-status)](https://app.netlify.com/sites/wieselundco/deploys)

The site is published via [Netlify](https://netlify.com), because [URL redirects](https://docs.netlify.com/routing/redirects/) are very simple to configure there (see `_redirects`).

**Netlify project:** [wieselundco](https://app.netlify.com/sites/wieselundco) (site ID: `daf44d97-4a2f-4da6-88b2-d45ea8bc36b1`)
**Netlify login:** GitHub account `ratnanil`

**Publish workflow:**

1. Edit source `.qmd` files and render locally with `quarto render` (output goes to `docs/`).
2. Commit and push to [github.com/wieselundco/website](https://github.com/wieselundco/website).
3. Netlify detects the push, copies the `docs/` directory as-is, and publishes it to [wieselundco.ch](https://wieselundco.ch).

Netlify does **not** run Quarto — it only serves the pre-rendered `docs/` folder. The build command in Netlify is therefore empty; the publish directory is set to `docs`.

**Domain:** `wieselundco.ch` has a CNAME record in Metanet pointing to `wieselundco.netlify.app`. TLS is handled automatically via Let’s Encrypt.

