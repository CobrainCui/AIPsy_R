'use strict';
/**
 * 心统 R 开卷包的唯一源头读取器。
 * 源头 = packs/psystat-r/src/*.R（代码）+ packs/psystat-r/docs/检索表.md（入口）。
 * 网站、压缩包、Word 都从这里读，不再另存一份。
 */
const fs = require('node:fs');
const path = require('node:path');
const crypto = require('node:crypto');

const ROOT = __dirname;
const SRC_DIR = path.join(ROOT, 'src');
const INDEX_MD = path.join(ROOT, 'docs', '检索表.md');

function packagesIn(code) {
  const set = new Set();
  for (const line of String(code).split(/\r?\n/)) {
    const body = line.replace(/#.*$/, '');
    for (const m of body.matchAll(/library\(\s*["']?([A-Za-z][A-Za-z0-9.]*)["']?\s*\)/g)) set.add(m[1]);
  }
  return [...set];
}

// 检索表在网站上显示成普通文字（不用 | 表格）：每行「想做什么 → 文件，搜：词」
function indexAsR(md) {
  const out = [];
  let inTable = false;
  for (const raw of String(md).split(/\r?\n/)) {
    if (raw.startsWith('|')) {
      const cells = raw.replace(/^\||\|$/g, '').split('|').map(c => c.trim());
      if (/^-+$/.test(cells[0])) { inTable = true; continue; }
      if (!inTable) { out.push(`# [${cells[0]}：${cells.slice(1).join('；')}]`); continue; }
      out.push(cells.length === 3 ? `#   ${cells[0]}  →  ${cells[1]}，搜：${cells[2]}` : `#   ${cells.join('  →  ')}`);
      continue;
    }
    inTable = false;
    out.push(('# ' + raw.replace(/^#{1,3}\s+/, '■ ').replace(/\*\*/g, '')).trimEnd());
  }
  const bar = '# ==============================================================';
  return [bar, '# 检索表（入口）', bar, ...out, ''].join('\n');
}

function loadPackModules() {
  const mods = [];
  if (fs.existsSync(INDEX_MD)) {
    const md = fs.readFileSync(INDEX_MD, 'utf8');
    mods.push({
      module_key: 'pk_index', title: '检索表（入口）', sort_order: 1,
      file_name: '00_检索表.R', packages: [], code_content: indexAsR(md)
    });
  }
  const files = fs.readdirSync(SRC_DIR).filter(f => f.endsWith('.R')).sort();
  const seen = new Set();
  files.forEach((f, i) => {
    const num = f.slice(0, 2);
    if (!/^[0-9]{2}$/.test(num) || seen.has(num)) throw new Error(`开卷包文件编号重复或不规范：${f}`);
    seen.add(num);
    const code = fs.readFileSync(path.join(SRC_DIR, f), 'utf8');
    mods.push({
      module_key: `pk_${num}`,
      title: `${num} · ${f.slice(3, -2).replace(/_/g, ' ')}`,
      sort_order: i + 2,
      file_name: f,
      packages: packagesIn(code),
      code_content: code
    });
  });
  return mods;
}

function hashOf(mod) {
  return crypto.createHash('sha1').update([mod.title, mod.sort_order, (mod.packages || []).join(','), mod.code_content].join('\n')).digest('hex');
}

module.exports = { loadPackModules, hashOf, packagesIn, SRC_DIR, INDEX_MD };
