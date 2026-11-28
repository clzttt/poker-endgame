# 残局扑克 Poker Endgame

一个用 Haskell 写的单局扑克残局。玩家 18 张对电脑 4 张，图形界面用鼠标操作。
电脑使用 **Negamax + Alpha-Beta 剪枝 + 置换表** 精确求解，每一步都按最优解应对。

- 图形库：[gloss](https://hackage.haskell.org/package/gloss)（GLUT 后端）。
  它的 Haskell 绑定是纯 Haskell 代码，编译期不需要任何 C 库。
  运行时只需要 `freeglut.dll`，CI 会自动把它打包进 zip。
- 本机不需要安装 GHC 或 Cabal。测试、编译和打包全部由 GitHub Actions（`windows-latest`）完成。

## 残局

按本规则，这一局在双方都走最优时**玩家必输**：电脑最优应对下，34 步（ply）内获胜。
这一结论经过两个独立求解器验证，单元测试里也固定了这个结果。

| | 手牌 |
|---|---|
| 玩家（18 张，先出） | ♠3 ♥4 ♦4 ♥5 ♣5 ♠6 ♦6 ♦7 ♥7 ♣9 ♠9 ♦Q ♠Q ♣Q ♣K ♦K ♠K ♠2 |
| 电脑（4 张） | ♠A ♥A ♣10 ♦10 |

## 规则

- 点数：3 < 4 < 5 < 6 < 7 < 8 < 9 < 10 < J < Q < K < A < 2，**不比花色**。
- 合法牌型：
  - 单牌
  - 对子
  - 三条（**不可带牌**）
  - 顺子（**≥5 张**连续点数，**2 不进顺子**，最大到 A）
  - 同花（**恰好 5 张**同花色，点数是否连续不限）
- 没有炸弹。
- 只能用同牌型压：
  - 顺子还必须张数相同，比最大一张；
  - 同花只能压同花，从大到小逐张比较点数；
  - 同花与顺子不互压。同花顺可以当顺子出，也可以当同花出。
    跟牌时自动采用能压住桌面的那种解读；按 HINT 后出牌，则严格采用提示的牌型。
- 可打可放：自由出牌时必须出牌；跟牌时可以压，也可以 Pass。
  一方 Pass 后，另一方获得新一轮自由出牌权。
- 手牌多的一方先出（张数相同时玩家先出）。先出完的一方获胜。

顺子的最少张数由 [src/Game/Rules.hs](src/Game/Rules.hs) 里的 `minStraightLen` 一处控制。

## 获取 Windows 可执行文件

1. 把本仓库推到 GitHub：
   ```bash
   git init && git add . && git commit -m "Poker endgame"
   git remote add origin git@github.com:<你>/poker-endgame.git
   git push -u origin main
   ```
2. 打开仓库的 **Actions → build-windows**。
   每次 push 都会自动运行，也可以点 *Run workflow* 手动触发。
   流水线依次执行：
   1. 单元测试
   2. 编译
   3. 打包 DLL
   4. `--self-test` 冒烟测试（求解残局并完整走一遍）
3. 在这次运行的 **Artifacts** 里下载 `poker-endgame-windows-x64`（zip）。
4. 在 Parallels Desktop 的 Windows 里解压整个 zip，双击 `poker-endgame.exe`。
   exe 必须和同目录的 `.dll` 放在一起。

zip 内容：

```
poker-endgame.exe     GUI 程序（-mwindows，不弹控制台）
freeglut.dll          GLUT 包运行时按这个名字加载
glut32.dll            同一个 DLL 的兼容名
libfreeglut.dll       MSYS2 原始文件名
lib*.dll              ntldd 自动收集的其余非系统依赖（如 libgcc / libwinpthread）
README.txt            中文使用说明
```

### 黑屏或闪退

gloss 只用 OpenGL 1.x，一般的显卡驱动都支持。
Parallels 里建议开启 *配置 → 硬件 → 图形 → 3D 加速*。
如果仍然不行：

1. 在同一次 Actions 运行中下载 `mesa-opengl-fallback`（Mesa 纯软件 OpenGL）。
2. 把里面的 `.dll` 全部复制到 exe 所在目录，覆盖同名文件。
3. 再次双击 exe。

### 操作

| 操作 | 鼠标 | 键盘 |
|---|---|---|
| 选中 / 取消选中手牌 | 左键点牌 | |
| 清空选择 | 右键 | |
| 出牌 | PLAY | Enter / 空格 |
| 不要 | PASS | P |
| 求解器提示（自动选好牌） | HINT | H |
| 重开残局 | RESTART | R |
| 退出 | 关闭窗口 | Esc |

界面文字是英文，因为 gloss 只内置 GLUT 的 ASCII 矢量字体。
花色 ♠♥♣♦ 是用多边形画出来的，不依赖字体文件。

## 项目结构

```
poker-endgame.cabal       library（纯逻辑）/ executable（gloss GUI）/ test-suite（hspec + QuickCheck）
cabal.project
app/Main.hs               入口；--self-test 用于 CI
app/GUI/App.hs            World 状态、鼠标/键盘事件、电脑回合
app/GUI/Draw.hs           绘制牌桌、牌面、按钮
src/Game/Types.hs         花色、点数、牌、牌型、游戏状态（Combo 只能经 Rules 构造）
src/Game/CardSet.hs       52-bit 牌位图、13×4-bit 点数计数
src/Game/Rules.hs         牌型识别（含同花）、canBeat、合法出牌枚举
src/Game/Engine.hs        开局先手、出牌/Pass、胜负
src/Game/AI.hs            Negamax + Alpha-Beta + 置换表
src/Game/Puzzle.hs        内置残局
src/GUI/Layout.hs         纯几何：布局与点击命中（可单元测试）
test/                     规则、引擎、AI、布局测试
packaging/                DLL 收集脚本、zip 内的 README.txt
.github/workflows/build-windows.yml
```

## AI 设计

### 局面抽象（`AHand`）

有了同花，花色会影响合法出牌，但只在还可能凑出同花的花色上才有影响。
手牌只会减少，所以某花色在手里不足 5 张时，它就永远凑不成同花（“死花色”）。
死花色的牌之间只剩点数有区别，可以互换。因此每手牌压缩为两部分：

- `ahLive`：活花色（手里 ≥5 张）的具体牌，52-bit `Word64` 位图
- `ahDead`：死花色的牌按点数计数，13×4 bit 打包进 `Word64`

搜索节点 = 行动方手牌 + 对手手牌 + 桌面牌型，以行动方视角表示，玩家与电脑共用同一份置换表。
走法直接在压缩表示上生成（`abstractMoves`）。
测试验证它与“先枚举具体出法再压缩”的结果完全一致，并在随机小局面上与不压缩的具体牌穷举结果一致。
根节点仍然枚举带花色的具体出法，所以电脑出的、HINT 给出的都是确切的牌。

### 分值

- 在 d 步后获胜：`1000 − d`；在 d 步后落败：`−(1000 − d)`。
  赢家会选最快的赢法，输家会选拖得最久的输法。
- 置换表中的分值一律按“距当前节点的剩余步数”存储，与节点在搜索树中的深度无关。
- 回溯到父节点时，分值取负，绝对值再减 1（`stepBack`）。
- 向子节点传递 α/β 窗口时做对应的逆变换（`unstep`）。
  因此同一局面从不同深度命中缓存，分值都一致。

### 置换表与根节点

- 置换表条目带 `Exact / Lower / Upper` 标记，搜索采用 fail-soft。
- 根节点逐个搜索走法并不断抬高 α，最优走法拿到的是精确值。

### 测试

用 QuickCheck 在随机小局面上对照无剪枝的暴力 minimax，覆盖三种情况：

- 全窗口
- 任意窗口
- 多次搜索共享同一张置换表

### 性能

开窗前会把整局求解一遍（约 37 万个置换表条目），之后每一步都是即时响应。

## 本地开发（可选，需要 GHC 9.6 + cabal）

```bash
cabal test                         # 运行全部单元测试
cabal run poker-endgame            # 启动 GUI
cabal run poker-endgame -- --self-test
```
