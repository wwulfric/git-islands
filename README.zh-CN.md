# git-islands

[English](README.md) | 简体中文

![Commit 工具窗口、左右对照的 diff，以及带提交图、分支窗格和详情窗格的 Git log](docs/hero.png)

为 Emacs 提供 IntelliJ 风格的 Git 工具窗口：界面在 Emacs 中绘制，Git 操作由
[Magit](https://magit.vc) 驱动。

- **Commit 工具窗口**：改动文件按 changelist 和文件夹分组。文件的复选框就是
  index，勾选即暂存。下方是提交信息，带有 Amend、Commit 和 Commit and Push。
- **Git log**：带提交图的提交列表，可按分支、作者、日期、路径和文本过滤，
  旁边有分支窗格和详情窗格。点击列表顶部的 Unstaged、Staged、Untracked
  或 Conflicts 可查看对应文件，双击文件或按回车打开。部分暂存的文件会
  同时出现在 Unstaged 和 Staged，分别显示各自的改动。在列表中按 `g`
  可刷新本地改动和提交历史。用 Shift 和 Cmd-点击选中多个提交，可以
  cherry-pick、revert 或对比。
- **分支弹窗**：checkout、新建分支、update、push、merge 和 rebase。
- **Diff 与合并**：左右对照和统一视图两种 diff，每处改动都能在中缝的图标上
  单独暂存或撤销，用 F7 可以接着看列表里的下一个文件；冲突用三栏合并解决。
- **Annotate**：在边栏显示 blame，并与 log 联动。

只有在第一次打开工具窗口，或执行会改动仓库的命令时，才会加载 Magit。

## 不加载个人配置的效果

上方题图使用了个人 Emacs 配置。下图是在 `emacs -Q` 中仅加载 Git Islands
及其依赖的真实截图，保留默认字体、配色和工具栏。
[复现这个演示](docs/screenshots.md)。

![emacs -Q 下的 Git Islands：Commit 面板、左右对照 diff 和 Git log](docs/emacs-q.png)

## 依赖

- Emacs 29.1 或更高版本，需支持 SVG（用于绘制提交图、复选框和选中行）
- Magit 4.7 或更高版本
- [expui-icons](https://github.com/wwulfric/expui-icons) 0.2.2 或更高版本（包含所需的 14px 复选框资源）
- [tool-islands](https://github.com/wwulfric/tool-islands) 0.1.0 或更高版本，负责绘制工具窗口的行、标题栏和按钮；下文的外观和尺寸设置都属于它

## 安装

用 `package-vc`（Emacs 29）安装。expui-icons 和 tool-islands 不在任何软件源里，要先装它们：

```elisp
(package-vc-install "https://github.com/wwulfric/expui-icons")
(package-vc-install "https://github.com/wwulfric/tool-islands")
(package-vc-install "https://github.com/wwulfric/git-islands")
```

或者从本地 checkout 加载：

```elisp
(add-to-list 'load-path "/path/to/git-islands")
(require 'git-islands)
```

默认不绑定任何按键。可以单独绑定需要的命令，或把整个按键表挂在一个前缀下：

```elisp
(keymap-global-set "C-c g" git-islands-command-map)
;; 或者沿用 IntelliJ 的按键：
(keymap-global-set "s-0" #'git-islands-commit-toggle)
(keymap-global-set "s-9" #'git-islands-log-toggle)
(keymap-global-set "C-~" #'git-islands-branches-popup)
```

| 按键表中的键 | 命令 |
|---|---|
| `c` | `git-islands-commit-toggle`：Commit 工具窗口 |
| `k` | `git-islands-message-focus`：编写提交信息 |
| `l` | `git-islands-log-toggle`：Git log |
| `f` | `git-islands-log-file`：当前文件的历史 |
| `b` | `git-islands-branches-popup`：分支弹窗 |
| `a` | `git-islands-annotate`：annotate 当前文件 |
| `m` | `git-islands-conflicts`：解决合并冲突 |

## 融入你的配置

库提供可以直接使用的默认界面。Git 操作不依赖个人配置；编辑器集成通过下列变量完成，
样式通过库的 faces 设置，不改动全局主题、字体或 mode line。

### 从默认配置启动

安装依赖后，可以这样加载本地 checkout：

```elisp
(add-to-list 'load-path "/path/to/git-islands")
(require 'git-islands)
(keymap-global-set "C-c g" git-islands-command-map)
```

打开 Git 仓库中的文件，用 `C-c g c` 打开 Commit，或用 `C-c g l` 打开 Log。
`emacs -Q` 不会自动激活已安装的包：先执行 `(require 'package)` 和
`(package-initialize)`，或按[原生演示说明](docs/screenshots.md)显式指定依赖的加载路径。

### 宽度、行高与字体

将设置放在 `(require 'git-islands)` 之后。UI 和 diff 模块按需加载，
所以它们的设置应等相应模块定义 faces 后执行：

```elisp
(setq git-islands-side-window-width 44
      git-islands-message-window-height 8)
(with-eval-after-load 'tool-islands
  (setq tool-islands-row-height 1.5
        tool-islands-header-height 1.8)
  ;; 仅让工具窗格使用编辑器的默认字体。
  (custom-set-faces '(tool-islands-font ((t (:inherit default))))))
```

提交信息区初始总高度为 8 行（包括表头和 mode line），可手动调整；再次显示已打开的窗格不会重置高度。
将 `git-islands-message-window-height` 设为 `0.3` 可恢复此前的比例高度；设置对新窗口生效。

宽度以列为单位；行高以 frame 字符高度为单位，表头高度以字体单位计算。
默认 UI 字体继承 `variable-pitch`。标题用 `tool-islands-title`，
列表文字用 `tool-islands-text`。

### Log 窗格宽度

分支窗格默认占 frame 宽度的 15%（限制在 180–400 像素），详情窗格占 22%
（240–600 像素），为提交标题和作者留出更多空间。提交列表宽度达到 720 像素时
显示作者和日期，460–719 像素时只显示日期，更窄时两列都隐藏。窄 frame 下仍可能
隐藏作者；详情文字会随窗格宽度换行。

可拖动分隔线，或在打开 Log 前设置宽度。值的格式为 `(FRACTION MIN . MAX)`，
分别是 frame 宽度比例和像素上下限。已有自定义值的含义和优先级不变。
例如，以下设置可恢复之前的空间分配：

```elisp
(with-eval-after-load 'git-islands-log
  (setq git-islands-log-refs-width '(0.15 180 . 400)
        git-islands-log-details-width '(0.28 280 . 720)))
```

### Mode line

新工具缓冲区默认显示 `Git Log · project` 这样的简短标签，不显示内部 buffer 名和路径。
窄窗口省略仓库名，极窄窗口用省略号缩短标题；悬停标签可查看完整仓库目录。
这只影响 `default` 格式，自定义格式不变。
Commit 文件列表始终隐藏 mode line，与下方的提交信息区连成一体；提交信息区使用此设置。
Diff 源码缓冲区保留自身的 mode line。

```elisp
(setq git-islands-mode-line-format 'default) ; 库的简短默认格式。
;; 其他选择，按需选一个：
;; (setq git-islands-mode-line-format 'none) ; 隐藏。
;; (setq git-islands-mode-line-format nil)   ; 保留模式继承的格式。
;; (setq git-islands-mode-line-format '(" " mode-name)) ; 自定义格式。
```

已有的自定义格式（包括 `(:eval ...)`）原样使用，`nil` 保留以前的含义。
修改后，可在每个已打开的工具缓冲区中执行 `M-: (git-islands-set-mode-line)`，
也可以重新创建缓冲区。`nil` 不改变当前格式；要恢复模式继承的格式，需重新创建缓冲区。

### Diff 局部行号

左右两侧默认显示源文件的绝对行号；用于对齐的填充空行不会改变源文件行号或文件内容。
已有行号样式（包括相对行号和 visual 样式）保持不变；退出 Diff 时，工作文件缓冲区会恢复
由 Diff 临时修改的设置。设置作用于 buffer，因此另一个显示同一文件的窗口也会看到临时行号。
全局行号设置、字体和 faces 均不修改。

如果希望保持此前行为，只使用自己的行号设置，可在打开 Diff 前配置：

```elisp
(with-eval-after-load 'git-islands-diff
  (setq git-islands-diff-line-numbers nil))
```

行号外观使用 Emacs 标准的 `line-number` 和 `line-number-current-line` faces。

### Diff 视图

和 IntelliJ 一样，两栏之间的中缝放着每处改动的操作：左侧的箭头撤销这处改动，
右侧的复选框暂存它，已在 index 中时再点一次取消暂存。光标处也可以用
`C-c C-r` 和 `C-c C-s`。`C-c C-u` 切换到统一视图：旧行在上、新行在下，
边栏同时显示两侧的行号。选择会记在 `git-islands-diff-viewer` 里，之后的 diff 沿用：

```elisp
(with-eval-after-load 'git-islands-diff
  (setq git-islands-diff-viewer 'unified))
```

从 Commit 面板或提交详情打开的 diff，可以用 `C-c C-f`、`C-c C-b` 切到列表中的
下一个或上一个文件；在最后一处改动上再按一次 F7 也会跳到下一个文件。

按 `C-c C-k` 或图形界面的 Esc 退出，恢复原窗口布局。只读侧也可以按 `q`。
切换到其他缓冲区后仍可用 `M-x git-islands-diff-quit` 关闭当前 frame 的比较。
其他 frame 正显示同一个工作文件时，先在那边关闭该文件的窗口再打开可编辑比较。

暂存和取消暂存只处理能与 index 唯一对应的完整变更块。HEAD 改变、部分暂存重叠、
自定义内容转换或编码无法无损往返时，操作会停止。回滚修改工作文件的缓冲区，
不会主动保存，编辑器原有的自动保存设置仍然生效。`∅` 表示文件末尾没有换行。

历史版本使用混合换行或不同编码时仍可查看。若基准版本只能通过备用解码方式
显示，将禁用暂存和回滚。仅缺少 index 条目时，仍可按 HEAD 回滚。窗口太窄
无法并排显示时，保留统一视图，可在加宽后重试。

### 可选的行级变更预览

另行安装 diff-hl 和 posframe 后，可在图形界面为本地 Git 文件开启预览。

```elisp
(require 'git-islands)
(git-islands-hunk-mode 1)
(global-diff-hl-mode 1)
(global-diff-hl-show-hunk-mouse-mode 1)
```

单击色条后，编辑器高亮当前变更，在点击行旁显示工具栏和原文。纯新增时只显示工具栏。
浅橙色色条表示工作区中仅改动空白的行，操作范围仍是整个变更块。长行可向左借用侧栏
空间。用方向键、翻页键、滚轮或水平滚动条浏览原文，编辑器保持原位。

预览、并排和统一视图都会在整个变更块内跨行匹配。函数调用拆成多行时，原有参数
可以保持原色。蓝色表示替换，绿色表示新增，灰色表示删除。行内增删在另一侧用细竖线
标出对应位置。新旧文本都以换行结尾时，预览比较会忽略最后一个换行，复制和回滚保留原文。

在并排或统一视图中，点击齿轮或按 `C-c C-h` 打开设置。设置仅对当前比较生效，
在两种视图间切换时保留。侧栏小弹窗继续使用词级高亮。

| 高亮模式 | 效果 |
|---|---|
| Words（默认） | 跨行匹配单词，按 Git 变更块导航 |
| Split changes | 保留词级高亮，用 `F7` / `S-F7` 在当前窗格可见的子块之间跳转 |
| Characters | 标出标识符、数字和字符串内具体改动的字符 |
| Lines | 只显示行底色 |

默认显示所有空白变化。可以选择忽略行首行尾空白、忽略所有空格和 Tab，或再忽略空行。
过滤只影响高亮和导航，原文、行号和操作按钮仍然保留。
**暂存和回滚始终作用于整个 Git 变更块，包含被忽略的修改。**

侧栏的空白标记和展开页会在每个变更块内先匹配内容丰富的行，再匹配重复括号和空行。
刷新时由 Git 重新确定变更范围，优先处理当前和可见区域，复用新旧文本都未变化的比较结果。
计算超限时保留行底色。可在设置中选 **Refine current change**，单独重试当前变更块，
仍受大小和时间限制。比较在 Emacs 内完成，无需安装 JetBrains 产品。

完整文件的统一视图默认在未变化段的两端各保留三行，中间至少有五行时才折叠。
点击摘要展开，在段内按 `TAB` 切换折叠，`S-TAB` 全部展开，`C-c TAB` 全部折叠。
搜索可以展开命中位置。只要基准范围不变，刷新和切换视图会保留本次比较中的展开状态。
将 `git-islands-diff-context-lines` 设为 nil 可关闭折叠。局部对比和并排视图始终显示全部行。

并排视图在像素滚动时对齐视窗约三分之一处的代码，并根据折行和实际行高换算位置。
在 Go、Python、JavaScript、TypeScript、Java、C/C++、Rust 和部分 Lisp 文件中，
会尝试按唯一、顺序一致的单行调用对齐。例如 `read(x)` 改成 `read(y)` 并新增
`log(x)` 时，参数修改和新增调用分开显示。如果末尾换行或空行数量不同，比较器还会尝试
按顺序配对末尾连续调用同一函数的行。嵌套或跨行调用沿用普通跨行比较。

如果重绘中断，界面提示显示不完整，变更块操作会被禁用。按 `C-c C-k` 关闭比较后重新打开即可。

用 `p` / `n` 导航，`c` 复制原文，`q` 关闭。按 `e` 仅对比当前变更，保留原行号和
上下各一行。确认回滚后局部对比会自动关闭。
主编辑区达到 94 列时优先并排，按 `C-c C-u` 切换视图。参考层和定位不唯一时
只供查看。工作层可按 `r` 确认回滚，隐藏已暂存修改且未指定版本时可在预览中
按 `S` 暂存当前变更。终端和第三方预览沿用原有入口。

点击 **Commit this change** 或按 `C`，在迷你缓冲区输入提交消息，再确认文件和行号。
目标文件须已保存、已跟踪且没有暂存修改。Git Islands 通过 Magit 和临时索引只提交
当前变更块，保留其他文件的暂存内容。若钩子改写了提交内容，或其他进程同时暂存
该文件，提交可能已成功但真实索引尚未同步。请先用 `git diff --cached` 检查。

其他集成可用 `(git-islands-snapshot-capture (current-buffer) "HEAD")`
获取默认只读的快照，再传给 `git-islands-diff-show-snapshot`，用 `:line` 或
`:hunk` 定位。加上 `:range t` 可在定位唯一时只显示当前变更。
两个可选包位于 `DEPS` 下时，可执行 `make test-hunk` 验证接入。

### 选中行与 diff 配色

先加载主题，再应用这些片段。`custom-set-faces` 设置用户 face spec，优先于主题中的 face。
如果会切换主题，请同时提供深浅背景两种定义。以下示例不依赖任何个人 face 或函数：

```elisp
(with-eval-after-load 'tool-islands
  (custom-set-faces
   '(tool-islands-hl-line
     ((((background dark)) (:background "#30476A"))
      (t (:background "#DCE8FA"))))
   '(tool-islands-hl-line-inactive
     ((((background dark)) (:background "#383B40"))
      (t (:background "#ECEEF2"))))))

(with-eval-after-load 'git-islands-diff
  (custom-set-faces
   '(git-islands-diff-added
     ((((background dark)) (:background "#243D2B" :extend t))
      (t (:background "#E3F3E6" :extend t))))
   '(git-islands-diff-deleted
     ((((background dark)) (:background "#492D32" :extend t))
      (t (:background "#F8E4E7" :extend t))))))
```

文件状态颜色 `git-islands-modified`、`git-islands-added`、`git-islands-deleted`、
`git-islands-untracked`、`git-islands-conflict` 定义在 `git-islands-faces.el`。
Diff 配色单独定义在 `git-islands-diff.el`，还包括 `git-islands-diff-modified`、
`git-islands-diff-word`、`git-islands-diff-filler`，以及更浅的补齐空行色
`git-islands-diff-filler-added` 和 `git-islands-diff-filler-modified`。

默认外观继承编辑器字体和选中行 face，使用直角选中背景与文字操作按钮。
Commit 和 Log 不再显示刷新、隐藏图标，仍可使用 `g` 和 `q`；Log 的 `C`
仍用于清除筛选。

需要圆角选中行时，在 `tool-islands` 加载后设置 `tool-islands-hl-radius`
和 `tool-islands-hl-margin`，并让 `tool-islands-row-inset` 至少等于两者之和。
需要圆角按钮时，在 `tool-islands` 加载后将
`tool-islands-button-render-function` 设为 `tool-islands-button-rounded`，通过
`tool-islands-button-radius`（nil 表示胶囊）、`tool-islands-button-padding`
和按钮 face 调整外观。自定义渲染函数接收 `(label primary)` 并返回显示字符串，
库统一添加点击、悬停和提示行为。默认渲染函数为 `tool-islands-button-text`。
下面的示例演示如何显式启用装饰样式。

所有窗格的表头统一使用 `tool-islands-header` 设置背景与字体。
表头用一像素内嵌 `:box` 标记实际边缘，可修改颜色或设为 nil 隐藏。
高度按表头字体计算，并为图标和圆角按钮留出空间。
`tool-islands-header-padding` 控制内容上下的最小留白。`tool-islands-header-ascent` 默认 nil，
自动计算文字的垂直居中；已有配置中的百分比数值仍然有效。
需要与编辑器其他组件精确对齐时，可设置 `tool-islands-header-space-function`，
函数接收 WIDTH 并返回撑高空白的 display spec；nil 保留库的自动测量。
`tool-islands-font` 只应设置字体属性；让行内文字继承 `default` 会连同背景一起继承，
覆盖表头本身的背景。

布局变化后，提交信息正文至少保留四个字体行高，可通过
`git-islands-message-min-body-lines` 调整（0 表示关闭保底）。
Diff 中的长行按窗格宽度自动软换行，退出后恢复缓冲区原来的换行设置。
差异高亮与补齐空行同时保留缓冲区默认的行高和行距。
窄窗格中路径会缩短，悬停可查看全文；操作区优先保留必要导航。

[examples/style.el](examples/style.el) 将以上设置组合为可选的独立示例。
在主题之后执行 `(load "/path/to/git-islands/examples/style.el")` 即可加载。
它演示库本身的样式设置；题图还使用了编辑器全局的个人样式。

建议先设置样式，再打开窗格。已有文字 face 可能立即更新，但 SVG 图像、表头 face remapping
和行布局可能需要重建。保存提交信息后，kill 掉受影响的工具缓冲区再重新打开，确保所有设置生效；
仅隐藏再显示窗格会复用原缓冲区。当前版本不保证所有已打开窗格都能实时更新样式。

### 编辑器集成回调

| 变量 | 调用约定与默认行为 |
|---|---|
| `tool-islands-header-function` | 接收一个表头 mode line format，返回 mode line format；默认为 `identity`。重绘时在工具缓冲区中调用，选中的窗口未必是该缓冲区的窗口。应保持轻量且无副作用。 |
| `tool-islands-background-function` | 无参数，返回 Emacs 颜色字符串或 `nil`；绘制或初始化时在工具缓冲区中调用。默认 `nil` 使用 default face 的背景。修改后重新创建缓冲区以更新表头 remapping。 |
| `git-islands-with-anchor-function` | 接收两个无参数函数 `ANCHOR` 和 `READ`。`ANCHOR` 返回 frame 内像素坐标 `(X Y 0)`（无 Log 窗口时为 `nil`），定位时再求值。在发起过滤操作的上下文中同步调用 `READ`，返回其结果，保留退出和错误行为。默认只调用 `READ`。 |
| `git-islands-fallback-directory-function` | 无参数，在未找到仓库时于发起命令的缓冲区中调用，返回目录字符串或 `nil`。默认 `nil` 不提供后备目录。 |
| `git-islands-side-window-width` | 正整数列数，或返回列数的无参数函数；默认 40。打开和调整窗格时调用，不应假定当前是工具缓冲区。请在打开窗格前设置。 |
| `git-islands-side-window-hook` | 无参数 hook，在创建 Commit 缓冲区之后、显示窗口之前运行；当前仍是发起操作的缓冲区，忽略返回值。默认空，可用于隐藏另一侧栏以腾出空间。 |
| `tool-islands-line-end-inset` | 表头右侧保留的像素数，或绘制时返回像素数的无参数函数；默认 0，可配合编辑器的圆角边缘。 |

这些回调均为可选。例如，以下完整实现保留普通表头和 minibuffer 行为：

```elisp
(setq tool-islands-header-function (lambda (format) format)
      tool-islands-background-function (lambda () nil)
      git-islands-with-anchor-function
      (lambda (_anchor read) (funcall read)))
```

包装表头时应保留传入的格式及按钮属性；适配弹窗时应保留发起操作的 buffer/window 上下文。
回调在后续调用时读取，并不自动重建已有绘制内容。具体约定也可查看各变量的 docstring。

`git-islands-status-functions` 是独立的功能集成 hook，仓库状态变化时以仓库根目录为参数调用。
`git-islands-status` 返回最新状态快照，供文件树或状态栏使用。调整样式不需要这个 hook。

## 开发

```sh
make compile   # 字节编译，警告视为错误
make test      # 运行 ERT 测试
```

Makefile 在 `DEPS` 下查找依赖，每个依赖一个目录。默认在本 checkout 的同级目录中查找，
即作为子模块与 Magit、expui-icons、tool-islands 放在一起的情况。也可以指定其他位置，例如
`make test DEPS=~/.emacs.d/elpa`。

## 许可证

Apache License 2.0，见 [LICENSE](LICENSE)。
