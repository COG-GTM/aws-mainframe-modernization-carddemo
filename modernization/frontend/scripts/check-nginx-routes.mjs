// Fails when nginx/default.conf.template and api-routes.json route a /api/v1 prefix differently.
import { readFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const { routes } = JSON.parse(readFileSync(resolve(here, '../api-routes.json'), 'utf8'));
const conf = readFileSync(resolve(here, '../nginx/default.conf.template'), 'utf8');

const nginx = new Map(
  [...conf.matchAll(/location\s+~\s+\^(\/api\/v1\/[\w-]+)\(\/\|\$\)\s*\{\s*set \$up http:\/\/([\w-]+):(\d+);/g)].map((m) => [
    m[1],
    `${m[2]}:${m[3]}`,
  ]),
);
const expected = new Map(routes.map((r) => [r.prefix, `${r.service}:${r.port}`]));
const problems = [];
for (const [prefix, target] of expected) {
  if (nginx.get(prefix) !== target) problems.push(`${prefix}: api-routes.json → ${target}, nginx → ${nginx.get(prefix) ?? 'missing'}`);
}
for (const prefix of nginx.keys()) if (!expected.has(prefix)) problems.push(`${prefix}: in nginx only`);
if (problems.length) {
  console.error(`nginx routes drift from api-routes.json:\n  ${problems.join('\n  ')}`);
  process.exit(1);
}
console.log(`nginx routes match api-routes.json (${expected.size} prefixes).`);
