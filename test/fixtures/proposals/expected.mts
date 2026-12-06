// Writes the fixtures of this folder: each proposal's text with the criteria that the TypeScript
// prototype's reader gives each of its milestones, and each issue body with the criteria it gives the body.
// The README beside this file says how to run it.
import { readFileSync, writeFileSync } from 'node:fs';

const [prototype, out, proposalsFile, bodiesFile] = process.argv.slice(2);
const { layoutOf, findSection } = await import(`${prototype}/src/milestone/spec/sections.ts`);
const { milestoneCriteria, bodyCriteria } = await import(`${prototype}/src/milestone/spec/criteria.ts`);
const { milestoneOf } = await import(`${prototype}/src/milestone/spec/milestone-ref.ts`);

const item = (c: any) => ({ id: c.id, kind: c.kind, line: c.line, text: c.text });

// [name, path of the proposal's Markdown]
for (const [name, file] of JSON.parse(readFileSync(proposalsFile, 'utf8')) as [string, string][]) {
  const text = readFileSync(file, 'utf8');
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
  writeFileSync(`${out}/${name}.json`, JSON.stringify({ name, text, milestones }, null, 1) + '\n');
}

// [name, milestone number, path of the body's Markdown]
for (const [name, milestone, file] of JSON.parse(readFileSync(bodiesFile, 'utf8')) as [string, string, string][]) {
  const text = readFileSync(file, 'utf8');
  const items = bodyCriteria(text).items.map(item);
  writeFileSync(`${out}/${name}.json`, JSON.stringify({ name, text, body: { milestone, items } }, null, 1) + '\n');
}
