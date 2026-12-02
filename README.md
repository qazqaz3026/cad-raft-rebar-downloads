# 筏板附加钢筋 CAD 插件

## 下载

在 GitHub 点 **Code → Download ZIP**，解压后在 AutoCAD 模型空间用 `APPLOAD` 加载需要的 LSP。程序文件使用 GBK 编码。

| 插件 | 一键命令 | 主要用途 |
| --- | --- | --- |
| [RBZD](RBZD) | `RBZD` | 从筏板计算图读取需求，布置附加钢筋并分层出图 |
| [RBDW](RBDW) | `RBDW` | 将配筋与轴网关联，取整并整理 CAD 尺寸 |

每套插件都有「一键版」和「分步版」。日常出图加载对应的一键文件即可。排查个别步骤时，可使用分步文件和相应命令。

## 一键使用

**RBZD**　框选计算图，确认 X／Y、底筋／顶筋、数字与网格图层，再确认附加筋间距、承台和出图设置。用 `RBOUTPUTFRAME` 显示或隐藏布筋范围框。

**RBDW**　将 RBZD 出图结果与轴网对齐。选方向，框选配筋和参考轴线，确认批次后点轴线。以毫米输入步长和局部加长基准，核对预览后输入 `Apply`。

## 分步版

- [RBZD 的 11 个分步](RBZD/分步版)按 `RBCELL`、`RBZONE`、`RBMERGE`、`RBRECT`、`RBOVERLAP`、`RBTRIM`、`RBAUDIT`、`RBREGULAR`、`RBDIRTRIAL`、`RBBAND`、`RBOUTPUT` 运行。用 `RBVIEW` 查看各阶段结果。
- [RBDW 的 16 个分步](RBDW/分步版)依次运行 `RBDW01`、`RBDW02`、`RBDW031` 至 `RBDW036`、`RBDW041` 至 `RBDW046`、`RBDW051` 与 `RBDW052`。

试用图纸可用副本。正式出图前，应结合原需求和实际边界核对钢筋范围、规格与定位尺寸。

## 使用说明

允许下载并在 AutoCAD 中使用本仓库提供的插件版本。其余版权保留。

<!-- 元柳桜 -->
