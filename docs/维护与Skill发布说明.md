# 维护说明与 Skill 发布指南

## 一、单一完整版原则

本仓库只维护**唯一一套完整版**开卷资料（已取消早期的「考场极简版」裁剪模式）：
- `src/01_安装与加载包.R` ~ `src/NN_*.R` 为唯一代码源头（UTF-8 无 BOM）；
- `docs/*.md` 为非代码说明源头，运行 `node tools/build.mjs` 自动编译成 `心统R开卷包/` 下的 4 份 Word 文档；
- 严禁将真实课件原文、学生数据或隐私信息写入仓库（`tests/private-data/` 已加入 `.gitignore`）。

## 二、新增章节步骤（以第 16 章为例）

1. 先阅读 `skill/r-openbook-pack-authoring/SKILL.md` 与 `references/`。
2. 在 `src/` 新增 `16_章节名.R`（含标题条、`# 目录`、`# 记号：...`、可执行代码及底部报告写法填空模板）。
3. 在 `tests/fixtures/` 新增 `f16.R` 构造合成夹具数据。
4. 同步更新 `src/01_安装与加载包.R`（若有新包或同名函数冲突，同时补记到 `skill/r-openbook-pack-authoring/references/包冲突实测表.md`）、`docs/检索表.md`、`docs/易错点与老师口径.md` 与 `docs/报告写法_通用.md`。
5. 运行验收与构建：
   ```powershell
   node tests/run_tests.mjs
   node tools/build.mjs
   ```
6. 将刷新后的 `心统R开卷包/` 重新压缩为根目录 `R开卷包.zip`。

## 三、独立发布 Skill 准备

`skill/r-openbook-pack-authoring/` 已包含核心 `SKILL.md` 与两份参考表，后续可将 `tools/build.mjs` 与 `tests/run_tests.mjs` 并入 `skill/r-openbook-pack-authoring/scripts/` 作为开箱即用的独立 Skill 发布。
