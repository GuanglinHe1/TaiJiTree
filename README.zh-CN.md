# TaiJiTree 🌳

[English](README.md) | **简体中文**

<p align="center"><img src="img/taijitree.svg" alt="TaiJiTree logo" width="180"></p>

**在 R 与浏览器中进行系统发育树可视化。**

TaiJiTree 将简洁的、基于图层的 R 接口与 **TaiJiTree studio** 结合在一起。后者是基于 WebGL 的交互式环境，用于探索、注释和导出系统发育树。它面向需要灵活组合图形、保证分析可复现，并能流畅操作大型树的研究人员。


## ✨ 主要特点

- **一致的可视化流程。** 可在 R 中构建并定制树图，也可在 TaiJiTree studio 中交互式探索。
- **灵活的布局。** 支持矩形、圆形、辐射、扇形、无根等多种树的表示方式。
- **丰富的注释。** 可添加末端与节点标签、高亮、节点饼图、分支信息、比例尺参考，以及热图和统计图等外部数据图层。
- **数据驱动的美学映射。** 可将分类变量和连续变量映射到颜色、大小、形状等图形属性。
- **交互式探索。** 可在浏览器中浏览大型树、搜索分类单元、查看节点，并执行受支持的树编辑操作。
- **可复现的输出。** 可通过代码配置可视化，并导出图形供后续使用。

## 两种使用方式

| | **TaiJiTree R 包** | **TaiJiTree studio** |
| --- | --- | --- |
| 主要流程 | 可脚本化的可视化与图形生成 | 交互式可视探索与编辑 |
| 界面 | R 函数与分层绘图操作 | 基于浏览器的图形界面 |
| 优势 | 可复现的分析与精细定制 | 流畅的浏览与直接操作 |
| 渲染 | 静态绘图后端 | 基于 WebGL 的交互式渲染器 |

两种界面同步开发，重点保证树拓扑、节点关联、注释和视觉设置的一致性。

## 📦 安装

克隆或下载本仓库，在项目目录中打开 R，从源码安装：

```r
install.packages("remotes")
remotes::install_local(".", dependencies = TRUE)
```

加载包，查看内置示例数据和可用函数：

```r
library(taijitree)

data("Example_tree", package = "taijitree")
help(package = "taijitree")
```

完整的绘图示例请从 [TaiJiTree 入门](vignettes/taijitree.qmd) 开始，并参阅 [`vignettes/`](vignettes/) 中的专题指南。

## 🖥️ TaiJiTree studio

TaiJiTree studio 为系统发育树提供交互式工作区，包括布局选择、注释控制、节点与进化枝操作、数据映射和图形导出。可通过以下链接在浏览器中打开：[TaiJiTree studio](http://47.109.158.115:8070/)。

Studio 的源码位于 [`webgl/`](webgl/)，浏览器入口为 [`webgl/index.html`](webgl/index.html)。概览请见 [Studio 指南](vignettes/studio.qmd)，实现细节请见 [`webgl/ARCHITECTURE.md`](webgl/ARCHITECTURE.md)。

独立运行的 Studio 与 R 包有共同的开发目标：视觉上的改动必须在不同工作流中保持科学上的准确性和可复现性。

## 🧬 注释与布局功能

TaiJiTree 支持常见的系统发育图构建任务：

- 显示分支、末端、内部节点、标签和分支长度。
- 高亮进化枝，并将元数据编码为图形美学属性。
- 在树旁添加节点层面的汇总和注释轨道。
- 调整树的方向、标签、样式和绘图元素。
- 导出可用于演示文稿和科研论文的图形。

可用的控制项取决于所选的 R 或 Studio 工作流，对应的函数和设置请参阅包参考文档和各指南。

## ⚡ 性能与可复现性

大型系统发育树是重要的设计目标。本仓库包含基准测试的输入数据、脚本、环境记录和结果，涵盖多种树规模与结构，最大测试规模达一百万个末端。

基准测试方法请见 [`benchmark/README.md`](benchmark/README.md)，已记录的结果见 [`benchmark/results/`](benchmark/results/)。解读性能时，请同时参考测试所用的硬件、浏览器、树结构和渲染负载。

## 📚 文档

| 资源 | 内容 |
| --- | --- |
| [`vignettes/`](vignettes/) | 涵盖布局、标签、分支、颜色、注释轨道和导出的教程 |
| [`man/`](man/) | R 函数参考 |
| [`webgl/ARCHITECTURE.md`](webgl/ARCHITECTURE.md) | Studio 架构 |
| [`benchmark/README.md`](benchmark/README.md) | 基准测试设置与方法 |

## 🗂️ 仓库结构

```text
R/           R 包实现
man/         R 函数文档
data/        内置示例数据
inst/        安装资源与 widget 资产
tests/       R 包测试
vignettes/   教程与使用指南
webgl/       TaiJiTree studio 源码与测试
benchmark/   性能评估与可复现性资源
pkgdown/     文档网站源文件
```

## 🛠️ 开发

R 包贡献者可使用：

```r
devtools::load_all()
devtools::test()
devtools::check()
```

涉及树操作或渲染的改动应保持拓扑、分支长度、稳定的节点标识和相关元数据不变。

## 🤝 参与贡献

欢迎通过 GitHub issue 和 pull request 提交缺陷报告、可复现示例、文档改进和代码贡献。报告问题时，请附上最小示例以及相关的 R 或浏览器环境。

## 📄 许可证

项目许可证见 [`LICENSE.md`](LICENSE.md)，适用的第三方声明见 [`inst/COPYRIGHTS`](inst/COPYRIGHTS)。

---

*TaiJiTree 仍在积极开发中，R 包与 TaiJiTree studio 的函数覆盖范围和支持的选项会持续演进。*
