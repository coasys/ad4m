// The launcher's own services, run as detached processes: `node runner.mjs <mail|site|captcha-page> '<json>'`.
// The JSON is the service's settings; see stack.mjs for who passes it. Each prints `listening on <url>` and
// stops on SIGTERM.
import { createMailServer, MailStore, parseMailLine, tailFiles } from './mail.mjs';
import { createHostProxy, createSiteServer } from './site-server.mjs';

const [kind, json] = process.argv.slice(2);
const config = JSON.parse(json ?? '{}');
let stopTail = () => {};

let server;
if (kind === 'mail') {
  const store = new MailStore(config.dir);
  server = createMailServer(store);
  stopTail = tailFiles(config.tail ?? [], (line, file) => {
    const mail = parseMailLine(line);
    if (mail) store.add(mail, `${file}\n${line}`);
  });
} else if (kind === 'site') {
  server = createSiteServer({ dist: config.dist, upstream: config.upstream });
} else if (kind === 'captcha-page') {
  server = createHostProxy({ upstream: config.upstream });
} else {
  console.error(`Unknown service "${kind}".`);
  process.exit(2);
}

server.on('error', (error) => {
  console.error(`${kind}: ${error.message}`);
  process.exit(1);
});
server.listen(config.port, '127.0.0.1', () => console.log(`${kind} listening on http://127.0.0.1:${config.port}`));

const stop = () => {
  stopTail();
  server.closeAllConnections();
  server.close(() => process.exit(0));
  setTimeout(() => process.exit(0), 2000).unref();
};
process.on('SIGTERM', stop);
process.on('SIGINT', stop);
