// 开卷包验收：
//   1. 每个 .R 文件在夹具数据上逐条语句运行，不能有报错（夹具在 tests/fixtures，不联网、不读真实文件）
//   2. 静态检查：不出现 show3；占位变量不用 gender / age 这类长单词；每个文件有「目录」；dist 里没有 .md
//   3. 检索表里每一行「搜这个词」都真的出现在对应文件里
// 运行：node tests/run_tests.mjs [文件编号，如 08]
import fs from 'node:fs';
import path from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '..');
const srcDir = path.join(root, 'src');
const RSCRIPT = process.env.RSCRIPT || 'C:/Program Files/R/R-4.5.3/bin/Rscript.exe';
const only = process.argv[2];

const files = fs.readdirSync(srcDir).filter(f => f.endsWith('.R')).sort();
const problems = [];
let ran = 0;

// ---- 2 静态检查 ----
for (const f of files) {
  const text = fs.readFileSync(path.join(srcDir, f), 'utf8');
  if (!/^# 目录/m.test(text)) problems.push(`${f}：文件顶部没有「# 目录」`);
  text.split(/\r?\n/).forEach((line, i) => {
    const code = line.replace(/#.*$/, '');
    if (/show3/.test(line)) problems.push(`${f}:${i + 1} 出现 show3（整数会被写成三位小数，只用 round）`);
    if (/\b(gender|age|salary|dept)\b/.test(code)) problems.push(`${f}:${i + 1} 占位变量用了长单词，改成单个字母：${line.trim().slice(0, 50)}`);
  });
}
const distDir = path.join(root, '心统R开卷包');
if (fs.existsSync(distDir)) {
  const md = fs.readdirSync(distDir).filter(f => f.endsWith('.md'));
  if (md.length) problems.push(`dist 里有 .md（叙述部分要用 Word）：${md.join('、')}`);
}

// ---- 3 检索表的搜索词 ----
const indexMd = fs.readFileSync(path.join(root, 'docs', '检索表.md'), 'utf8');
for (const line of indexMd.split(/\r?\n/)) {
  const m = line.match(/^\|\s*(.+?)\s*\|\s*(\d\d) [^|]*\|\s*(.+?)\s*\|$/);
  if (!m) continue;
  const f = files.find(x => x.startsWith(m[2]));
  const text = f ? fs.readFileSync(path.join(srcDir, f), 'utf8') : '';
  if (!text.includes(m[3])) problems.push(`检索表「${m[1]}」：${m[2]} 号文件里搜不到「${m[3]}」`);
}

// ---- 1 逐条运行 ----
const runner = `commandArgs <- function(trailingOnly = FALSE) c(file.path(Sys.getenv("RF")), file.path(Sys.getenv("FX"))); source(file.path(Sys.getenv("RUNNER")), encoding = "UTF-8")`;
for (const f of files) {
  const num = f.slice(0, 2);
  if (only && num !== only) continue;
  const fx = path.join(here, 'fixtures', `f${num}.R`);
  if (!fs.existsSync(fx)) { if (num !== '01') problems.push(`${f}：缺少夹具 fixtures/f${num}.R`); continue; }
  const r = spawnSync(RSCRIPT, ['--vanilla', '-e', runner], {
    encoding: 'utf8', timeout: 240000,
    env: { ...process.env, RF: path.join(srcDir, f), FX: fx, RUNNER: path.join(here, 'run_file.R'),
           R_LIBS_USER: process.env.R_LIBS_USER || path.join(process.env.USERPROFILE || '', 'AppData/Local/R/win-library/4.5') }
  });
  ran++;
  const out = (r.stdout || '') + (r.stderr || '');
  const last = out.split('\n').filter(l => /运行 \d+ 条语句/.test(l)).pop() || '没有得到运行结果';
  console.log(`  ${last.trim()}`);
  if (r.status !== 0) problems.push(`${f} 运行有报错：\n${out.split('\n').filter(l => !/invalid UTF-8|^Warning/.test(l)).slice(-12).join('\n')}`);
}

console.log(problems.length ? `\n有 ${problems.length} 个问题：\n- ${problems.join('\n- ')}` : `\n全部通过（运行了 ${ran} 个文件，静态检查与检索表核对均通过）`);
process.exit(problems.length ? 1 : 0);
