# AD4M docs site

The source of docs.ad4m.dev (Next.js and Nextra, static export), and the language interface
specs beside it.

```bash
pnpm install
cd docs-src
pnpm dev      # local preview
pnpm build    # the site, in docs-src/out
```

`pnpm build` first generates the API reference from `core/src` into `pages/jsdoc/`. Neither that
folder nor `out/` is committed. `public/` is copied into the site as it is, `CNAME` included.

The release workflows build and deploy the site: see "Release artefacts" in
[`.circleci/AGENTS.md`](../.circleci/AGENTS.md).
