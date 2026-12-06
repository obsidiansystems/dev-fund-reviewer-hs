// Writes the fixtures of this folder: each text with the criteria that the reader of the TypeScript prototype gives
// it. A proposal gets the criteria of each of its milestones, and an issue body the criteria of the whole body.
// The README beside this file says how to run it.
import { createHash } from 'node:crypto';
import { readFileSync, writeFileSync } from 'node:fs';

const [prototype, out, proposalsFile, bodiesFile, recordedFile] = process.argv.slice(2);
const { layoutOf, findSection } = await import(`${prototype}/src/milestone/spec/sections.ts`);
const { milestoneCriteria, bodyCriteria } = await import(`${prototype}/src/milestone/spec/criteria.ts`);
const { milestoneOf } = await import(`${prototype}/src/milestone/spec/milestone-ref.ts`);

const item = (c: any) => ({ id: c.id, kind: c.kind, line: c.line, text: c.text });

/** What the prototype reads for each milestone of a proposal. */
function milestonesOf(text: string) {
  const milestones: any[] = [];
  const seen = new Set<string>();
  for (const s of layoutOf(text).sections) {
    if (s.replacement || seen.has(s.number)) continue;
    seen.add(s.number);
    const found = findSection(text, milestoneOf(`Milestone ${s.number}: ${s.title ?? ''}`));
    if (!found) {
      milestones.push({ milestone: s.number, title: s.title, found: false });
      continue;
    }
    const c = milestoneCriteria(text, found);
    milestones.push({
      milestone: s.number,
      title: s.title,
      found: true,
      start: found.start,
      end: found.end,
      style: found.style,
      // what the milestone is judged by: its own, those for every milestone, those for the whole grant
      items: [...c.items, ...c.general, ...c.grant].map(item),
      notJudged: c.notJudged.map((x: any) => ({ line: x.line, text: x.text, milestones: x.milestones })),
      process: c.process.map((x: any) => ({ line: x.line, text: x.text })),
    });
  }
  return milestones;
}

const write = (name: string, value: unknown) =>
  writeFileSync(`${out}/${name}.json`, JSON.stringify(value, null, 1) + '\n');

// the named fixtures: [name, path of the proposal's Markdown] and [name, milestone number, path of the body's Markdown]
const named = new Set<string>();
for (const [name, file] of JSON.parse(readFileSync(proposalsFile, 'utf8')) as [string, string][]) {
  const text = readFileSync(file, 'utf8');
  named.add(text);
  write(name, { name, text, milestones: milestonesOf(text) });
}
for (const [name, milestone, file] of JSON.parse(readFileSync(bodiesFile, 'utf8')) as [string, string, string][]) {
  const text = readFileSync(file, 'utf8');
  named.add(text);
  write(name, { name, text, body: { milestone, items: bodyCriteria(text).items.map(item) } });
}

// the short cases: every text the prototype's own tests gave its reader, as record.patch wrote them down. A case is
// named after the hash of its text. Texts over 20,000 characters test limits of size, and are left out.
if (recordedFile) {
  const seen = new Set<string>();
  const proposals: any[] = [];
  const bodies: any[] = [];
  for (const line of readFileSync(recordedFile, 'utf8').split('\n')) {
    if (!line) continue;
    const { kind, text } = JSON.parse(line) as { kind: 'proposal' | 'body'; text: string };
    const name = createHash('sha256').update(`${kind}\n${text}`).digest('hex').slice(0, 8);
    if (text.length > 20000 || named.has(text) || seen.has(name)) continue;
    seen.add(name);
    if (kind === 'body') bodies.push({ name, text, body: { items: bodyCriteria(text).items.map(item) } });
    else proposals.push({ name, text, milestones: milestonesOf(text) });
  }
  write('cases-proposals', proposals);
  write('cases-bodies', bodies);
}
