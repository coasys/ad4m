// Run by scripts/build-we.sh after a web build: writes /build-info.json and a console line saying
// which WE and ad4m commits the page was built from, so that a tester's report can be traced.
const fs = require('node:fs')
const path = require('node:path')

const we = path.resolve(process.argv[2])
const dist = path.join(we, 'apps/we-web/dist')
const { AD4M_SHA, WE_SHA } = process.env
if (!AD4M_SHA || !WE_SHA) throw new Error('we-build-info: set AD4M_SHA and WE_SHA')

const info = {
  weVersion: JSON.parse(fs.readFileSync(path.join(we, 'package.json'), 'utf8')).version,
  ad4mPin: 'in-tree',
  ad4mSha: AD4M_SHA,
  weCommit: WE_SHA,
  builtAt: new Date().toISOString(),
}
fs.writeFileSync(path.join(dist, 'build-info.json'), `${JSON.stringify(info, null, 2)}\n`)

const summary = `WE ${info.weVersion} (coasys/we@${WE_SHA.slice(0, 9)}), built with coasys/ad4m@${AD4M_SHA.slice(0, 9)}`
const index = path.join(dist, 'index.html')
const html = fs.readFileSync(index, 'utf8')
if (!html.includes('</head>')) throw new Error(`we-build-info: ${index} has no </head>`)
const tag =
  `<meta name="we:ad4m-build" content="${summary.replace(/"/g, '&quot;')}">` +
  `<script>console.info('[we] ' + ${JSON.stringify(summary)})</script>`
fs.writeFileSync(index, html.replace('</head>', `${tag}</head>`))
console.log(summary)
