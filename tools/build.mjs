// 生成开卷包成品：心统R开卷包/
//   · 01～12 号 .R 文件（原样复制；代码文件里只有代码和简短注释）
//   · 00_检索表.docx、00_老师口径与易错点.docx（所有非代码的叙述都用 Word，不给 md）
// 运行：node tools/build.mjs        零依赖（自带最小 docx/zip 写法）
import fs from 'node:fs';
import path from 'node:path';
import zlib from 'node:zlib';
import { fileURLToPath } from 'node:url';

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
const out = path.join(root, '心统R开卷包');
fs.rmSync(out, { recursive: true, force: true });
fs.mkdirSync(out, { recursive: true });
for (const f of fs.readdirSync(out)) fs.unlinkSync(path.join(out, f));      // rmSync 在这个中文路径下清不干净，逐个删
if (fs.readdirSync(out).length) throw new Error(`没能清空 ${out}（旧文件被占用？先关掉正在打开它的窗口再重试），否则新旧文件会混在一起`);

const rFiles = fs.readdirSync(path.join(root, 'src')).filter(f => f.endsWith('.R')).sort();
for (const f of rFiles) fs.copyFileSync(path.join(root, 'src', f), path.join(out, f));

// ---------------- 最小 docx ----------------
const esc = s => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
const run = (text, { bold = false, mono = false, size, color } = {}) => {
  const rpr = [
    mono ? '<w:rFonts w:ascii="Consolas" w:hAnsi="Consolas" w:eastAsia="等线"/>' : '',
    bold ? '<w:b/>' : '', color ? `<w:color w:val="${color}"/>` : '',
    size ? `<w:sz w:val="${size}"/>` : ''
  ].join('');
  return `<w:r><w:rPr>${rpr}</w:rPr><w:t xml:space="preserve">${esc(text)}</w:t></w:r>`;
};
const inline = (text, base = {}) => text.split(/(\*\*[^*]+\*\*|`[^`]+`)/).filter(Boolean).map(t =>
  t.startsWith('**') ? run(t.slice(2, -2), { ...base, bold: true }) :
  t.startsWith('`') ? run(t.slice(1, -1), { ...base, mono: true }) : run(t, base)).join('');
const para = (inner, style, extra = '') => `<w:p><w:pPr>${style ? `<w:pStyle w:val="${style}"/>` : ''}${extra}</w:pPr>${inner}</w:p>`;
const pageBreak = '<w:p><w:r><w:br w:type="page"/></w:r></w:p>';

function mdToXml(md) {
  const lines = md.split(/\r?\n/);
  const xml = [];
  let table = [];
  const flushTable = () => {
    if (!table.length) return;
    const rows = table.filter(r => !/^\|\s*-/.test(r)).map(r => r.replace(/^\||\|$/g, '').split(/(?<!\\)\|/).map(c => c.trim().replace(/\\\|/g, '|')));
    const border = '<w:tblBorders><w:top w:val="single" w:sz="8"/><w:bottom w:val="single" w:sz="8"/><w:insideH w:val="single" w:sz="2" w:color="BBBBBB"/></w:tblBorders>';
    const grid = '<w:tblGrid>' + rows[0].map(() => `<w:gridCol w:w="${Math.floor(9600 / rows[0].length)}"/>`).join('') + '</w:tblGrid>';
    xml.push(`<w:tbl><w:tblPr><w:tblW w:w="5000" w:type="pct"/>${border}</w:tblPr>${grid}` + rows.map((cells, i) =>
      `<w:tr>${cells.map(c => `<w:tc><w:p>${inline(c, { bold: i === 0, size: 20 })}</w:p></w:tc>`).join('')}</w:tr>`).join('') + '</w:tbl>');
    table = [];
  };
  for (const l of lines) {
    if (l.startsWith('|')) { table.push(l); continue; }
    flushTable();
    if (/^---\s*$/.test(l) || !l.trim()) continue;
    const h = l.match(/^(#{1,3})\s+(.*)/);
    if (h) { xml.push(para(inline(h[2]), `Heading${h[1].length}`)); continue; }
    if (l.startsWith('> ')) { xml.push(para(inline(l.slice(2), { color: '666666' }))); continue; }
    const li = l.match(/^\s*(?:[-*]|\d+\.)\s+(.*)/);
    if (li) { xml.push(para(run('• ') + inline(li[1]), null, '<w:ind w:left="360" w:hanging="240"/>')); continue; }
    xml.push(para(inline(l)));
  }
  flushTable();
  return xml.join('');
}

const docBody = f => mdToXml(fs.readFileSync(path.join(root, 'docs', f), 'utf8'));
const docxJobs = [['检索表.md', '00_检索表.docx'], ['易错点与老师口径.md', '00_老师口径与易错点.docx'], ['报告写法_通用.md', '00_报告写法_通用.docx'], ['常见报错指南.md', '00_常见报错指南.docx']];

const documentXml = body => `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"><w:body>${body}<w:sectPr><w:pgSz w:w="11906" w:h="16838"/><w:pgMar w:top="1134" w:right="1134" w:bottom="1134" w:left="1134" w:header="720" w:footer="720" w:gutter="0"/></w:sectPr></w:body></w:document>`;
const heading = (id, name, size, outline) => `<w:style w:type="paragraph" w:styleId="${id}"><w:name w:val="${name}"/><w:basedOn w:val="Normal"/><w:next w:val="Normal"/><w:qFormat/><w:pPr><w:keepNext/><w:spacing w:before="240" w:after="120"/><w:outlineLvl w:val="${outline}"/></w:pPr><w:rPr><w:b/><w:sz w:val="${size}"/></w:rPr></w:style>`;
const styles = `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii="Calibri" w:hAnsi="Calibri" w:eastAsia="等线"/><w:sz w:val="22"/></w:rPr></w:rPrDefault><w:pPrDefault><w:pPr><w:spacing w:after="80" w:line="300" w:lineRule="auto"/></w:pPr></w:pPrDefault></w:docDefaults>
<w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/><w:qFormat/></w:style>
<w:style w:type="paragraph" w:styleId="Title"><w:name w:val="Title"/><w:basedOn w:val="Normal"/><w:qFormat/></w:style>
${heading('Heading1', 'heading 1', 32, 0)}${heading('Heading2', 'heading 2', 28, 1)}${heading('Heading3', 'heading 3', 24, 2)}
</w:styles>`;
const filesFor = body => ({
  '[Content_Types].xml': `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/><Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/></Types>`,
  '_rels/.rels': `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/></Relationships>`,
  'word/_rels/document.xml.rels': `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/></Relationships>`,
  'word/document.xml': documentXml(body),
  'word/styles.xml': styles
});

// ---------------- 最小 zip（deflate） ----------------
function zip(entries) {
  const locals = [], centrals = [];
  let offset = 0;
  for (const [name, content] of Object.entries(entries)) {
    const nameBuf = Buffer.from(name, 'utf8');
    const data = Buffer.from(content, 'utf8');
    const comp = zlib.deflateRawSync(data);
    const crc = zlib.crc32(data);
    const head = Buffer.alloc(30);
    head.writeUInt32LE(0x04034b50, 0); head.writeUInt16LE(20, 4); head.writeUInt16LE(0x0800, 6); head.writeUInt16LE(8, 8);
    head.writeUInt32LE(0, 10); head.writeUInt32LE(crc, 14); head.writeUInt32LE(comp.length, 18); head.writeUInt32LE(data.length, 22);
    head.writeUInt16LE(nameBuf.length, 26); head.writeUInt16LE(0, 28);
    locals.push(head, nameBuf, comp);
    const cen = Buffer.alloc(46);
    cen.writeUInt32LE(0x02014b50, 0); cen.writeUInt16LE(20, 4); cen.writeUInt16LE(20, 6); cen.writeUInt16LE(0x0800, 8); cen.writeUInt16LE(8, 10);
    cen.writeUInt32LE(0, 12); cen.writeUInt32LE(crc, 16); cen.writeUInt32LE(comp.length, 20); cen.writeUInt32LE(data.length, 24);
    cen.writeUInt16LE(nameBuf.length, 28); cen.writeUInt32LE(offset, 42);
    centrals.push(cen, nameBuf);
    offset += 30 + nameBuf.length + comp.length;
  }
  const cenBuf = Buffer.concat(centrals);
  const end = Buffer.alloc(22);
  end.writeUInt32LE(0x06054b50, 0); end.writeUInt16LE(Object.keys(entries).length, 8); end.writeUInt16LE(Object.keys(entries).length, 10);
  end.writeUInt32LE(cenBuf.length, 12); end.writeUInt32LE(offset, 16);
  return Buffer.concat([...locals, cenBuf, end]);
}

for (const [src, dst] of docxJobs) fs.writeFileSync(path.join(out, dst), zip(filesFor(docBody(src))));
console.log(`已生成 ${out}
  ${rFiles.length} 个 .R 文件、${docxJobs.length} 份 Word`);
