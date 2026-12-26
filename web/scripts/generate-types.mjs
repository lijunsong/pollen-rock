// Generates src/protocol/types.gen.ts from protocol/schema.json.
// With --check, fails if the committed file is out of date.
import { readFile, writeFile } from 'node:fs/promises';
import { fileURLToPath } from 'node:url';
import { compile } from 'json-schema-to-typescript';

const schemaPath = fileURLToPath(new URL('../../protocol/schema.json', import.meta.url));
const outputPath = fileURLToPath(new URL('../src/protocol/types.gen.ts', import.meta.url));

const schema = JSON.parse(await readFile(schemaPath, 'utf8'));
const code = await compile(schema, 'Protocol', {
  bannerComment: '// Generated from protocol/schema.json by `npm run generate`. Do not edit.',
});

if (process.argv.includes('--check')) {
  const current = await readFile(outputPath, 'utf8').catch(() => '');
  if (current !== code) {
    console.error('src/protocol/types.gen.ts is out of date. Run `npm run generate`.');
    process.exit(1);
  }
} else {
  await writeFile(outputPath, code);
}
