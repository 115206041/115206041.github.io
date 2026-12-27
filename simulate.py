"""任務 A：用擲骰子模擬中央極限定理

執行方式：python simulate.py（需要安裝 numpy 與 matplotlib）
產生檔案：dice_sim.csv、settings.txt、figures/clt_dice.png
"""
import csv
import platform
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from matplotlib import font_manager

# 1. 模擬設定
SEED = 20261227            # 亂數種子：固定後，每次執行的結果都相同
GROUPS = 1000              # 每個條件重複幾組
ROLLS = [1, 5, 30]         # 每組擲幾次（1 次是對照）
MU = 3.5                   # 公平骰子的母體平均數
SIGMA = (35 / 12) ** 0.5   # 公平骰子的母體標準差，約 1.708

HERE = Path(__file__).resolve().parent
(HERE / "figures").mkdir(exist_ok=True)

# 2. 擲骰子：一列是一組，一格是一次的點數（1 到 6），再算出每組的平均點數
rng = np.random.default_rng(SEED)
dice = {n: rng.integers(1, 7, size=(GROUPS, n)) for n in ROLLS}
means = {n: dice[n].mean(axis=1) for n in ROLLS}

# 3. 存下資料：每組的平均，以及用來算平均的每一次點數
with open(HERE / "dice_sim.csv", "w", newline="", encoding="utf-8") as f:
    writer = csv.writer(f)
    writer.writerow(["group"] + [f"mean_n{n}" for n in ROLLS]
                    + [f"n{n}_roll{i + 1}" for n in ROLLS for i in range(n)])
    for g in range(GROUPS):
        writer.writerow([g + 1] + [round(float(means[n][g]), 6) for n in ROLLS]
                        + [int(x) for n in ROLLS for x in dice[n][g]])

# 4. 印出摘要
print(f"公平骰子，每個條件 {GROUPS} 組，seed = {SEED}")
for n in ROLLS:
    m = means[n]
    near = int(((m >= 3) & (m <= 4)).sum())
    print(f"每組擲 {n} 次：平均 {m.mean():.3f}，標準差 {m.std(ddof=1):.3f}"
          f"（理論 {SIGMA / n ** 0.5:.3f}），最小 {m.min():.2f}，最大 {m.max():.2f}，"
          f"平均落在 3 到 4 點的有 {near} 組")

# 5. 畫直方圖：三張圖共用橫軸與縱軸，方便比較
installed = {f.name for f in font_manager.fontManager.ttflist}
for name in ["Microsoft JhengHei", "PingFang TC", "Heiti TC", "Noto Sans TC",
             "Noto Sans CJK TC", "Noto Sans CJK JP", "Arial Unicode MS"]:
    if name in installed:                      # 選一個電腦裡有的中文字型
        plt.rcParams["font.family"] = name
        break
else:
    print("找不到中文字型，圖上的中文可能會變成方框")

fig, axes = plt.subplots(3, 1, figsize=(8, 8.8), sharex=True, sharey=True)
x = np.linspace(0.5, 6.5, 601)
for ax, n in zip(axes, ROLLS):
    # 每組 1 次只有六種結果，每格寬 1 點；其餘每格寬 0.2 點（含左界、不含右界）
    width = 1 if n == 1 else 0.2
    edges = np.arange(5, 66, 10) / 10 if n == 1 else np.arange(9, 62, 2) / 10
    counts, _ = np.histogram(means[n], bins=edges)
    bars = ax.bar(edges[:-1] + width / 2, counts, width=width * 0.9, color="#1f6f7a", zorder=2)
    # 理論常態曲線：平均 3.5、標準差 σ/√n，換算成每格應有的組數
    se = SIGMA / n ** 0.5
    density = np.exp(-((x - MU) / se) ** 2 / 2) / (se * (2 * np.pi) ** 0.5)
    curve, = ax.plot(x, GROUPS * width * density, color="#191919", lw=1.6, zorder=3)
    center = ax.axvline(MU, color="#666666", lw=1.2, ls="--", zorder=1)

    ax.set_title(f"每組擲 {n} 次" + ("（對照）" if n == 1 else ""),
                 loc="left", fontsize=13, fontweight="bold")
    ax.set_title(f"平均 {means[n].mean():.3f}　標準差 {means[n].std(ddof=1):.3f}",
                 loc="right", fontsize=11, color="#666666")
    ax.set_ylabel("組數", color="#666666")
    ax.grid(axis="y", color="#e7e7e7", lw=0.8)
    ax.tick_params(colors="#666666", length=0, labelbottom=True)
    ax.spines[["top", "right", "left"]].set_visible(False)
    ax.spines["bottom"].set_color("#c2c2c2")
axes[0].set(xlim=(0.4, 6.6), ylim=(0, 300), xticks=range(1, 7), yticks=range(0, 301, 100))
axes[2].set_xlabel("每組的平均點數", color="#666666")
fig.suptitle("擲公平骰子 1,000 組：每組平均點數的分配",
             x=0.07, y=0.985, ha="left", fontsize=15, fontweight="bold")
fig.legend([bars, curve, center], ["模擬結果", "理論常態曲線", "母體平均 3.5"], loc="upper left",
           bbox_to_anchor=(0.06, 0.96), ncol=3, frameon=False, labelcolor="#666666")
fig.text(0.07, 0.012, "每格寬度：每組 1 次為 1 點，每組 5 次與 30 次為 0.2 點。",
         fontsize=9.5, color="#666666")
fig.tight_layout(rect=(0, 0.025, 1, 0.96), h_pad=1.6)
fig.savefig(HERE / "figures" / "clt_dice.png", dpi=200)

# 6. 存下模擬設定
(HERE / "settings.txt").write_text(f"""任務 A 模擬設定

母體：一顆公平骰子（點數 1 到 6，機率各 1/6；母體平均 {MU}，母體標準差 {SIGMA:.3f}）
每組擲幾次：1 次（對照）、5 次、30 次
重複組數：每個條件各 {GROUPS:,} 組
亂數種子：{SEED}
亂數產生器：NumPy default_rng（PCG64），依 1 次、5 次、30 次的順序抽樣
工具：Python {platform.python_version()}、NumPy {np.__version__}、Matplotlib {matplotlib.__version__}
標準差：{GROUPS:,} 個平均數的樣本標準差（分母為組數減 1）
直方圖組距：每組 1 次為 1 點；每組 5 次與 30 次為 0.2 點（含左界、不含右界）
理論常態曲線：平均 {MU}，標準差為母體標準差除以每組次數的平方根
""", encoding="utf-8")
print("已產生 dice_sim.csv、settings.txt、figures/clt_dice.png")
