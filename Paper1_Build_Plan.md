# 论文 1 构建计划：从现有 Rmd 到 `Notebook_Moral_Priority_APA.rmd`

> **核心原则**：不写 general method；每个实验写自己的方法（重点写与前面实验的差异）；HDDM 作为每个实验的结果部分汇报；先详细写，太长再移到补充材料。

---

## 一、文件命名

| 文件类型 | 命名 |
|---------|------|
| 论文 1 主 Rmd | `Notebook_Moral_Priority_APA.rmd` |
| 论文 1 补充 Rmd | `Suppl_Materials_Moral_Priority.rmd` |
| 论文 1 初始化脚本 | `Initial_paper1.r` |
| 通用方法子文档（如需要） | `general_method_paper1.rmd` |
| 输出 PDF | `Notebook_Moral_Priority_APA.pdf` |

内部对象命名沿用原项目风格：`df1a.v`、`sdt_val_m1`、`p_rt1` 等。

---

## 二、论文结构

```
1. Introduction（完全重写）
2. Study 1: Basic Effect and Lexical Controls
   2.1 Experiment 1a
       - Method（完整写法）
       - Results
         - Behavioral Results（d' + RT）
         - HDDM Results（v, a, t）
   2.2 Experiment 1b
       - Method（只写与 1a 的差异）
       - Results（Behavioral + HDDM）
   2.3 Experiment 1c
       - Method（只写与 1a 的差异）
       - Results（Behavioral + HDDM）
3. Study 2: Sequential Presentation
   3.1 Experiment 2
       - Method（只写与 1a 的差异）
       - Results（Behavioral + HDDM）
4. Study 3: Domain Specificity
   4.1 Experiment 5
       - Method（独立写法，差异较大）
       - Results（Behavioral + HDDM）
5. Study 4: Replication with Masking and Noise
   5.1 Experiment 6a
       - Method（只写与 1a/2 的差异）
       - Results（Behavioral + HDDM）
6. Cross-Experiment Bayesian Meta-Analysis
   6.1 d' Meta-analysis
   6.2 RT Meta-analysis
7. General Discussion（完全重写）
```

---

## 三、逐节详细说明

### 1. Introduction

**来源**：完全重写，不直接复制任何现有段落。

**核心内容**：
- 道德在社会认知中的核心地位
- 早期知觉研究的 negativity bias 争议（Anderson, Gantman）及可重复性问题（Stein）
- **明确理论定位**：本研究测量的是 **perceptual decision-making**（证据积累过程），而非 detection/awareness
- 使用 shape-label matching 范式（Sui et al., 2012），控制语义启动
- 提出假设：好道德在知觉决策中被优先加工（positive moral bias）
- 预告 HDDM 将用于定位效应发生的认知阶段（drift rate vs. threshold）
- 自我参照机制留给论文 2，本文不深入讨论

---

### 2. Study 1: Basic Effect and Lexical Controls

包含 Exp 1a, 1b, 1c。1a 的方法写完整，1b 和 1c 只写差异。

#### 2.1 Experiment 1a

**Method（完整写法）**

- **Participants**：从补充 Rmd `Suppl_Materials_Moral_Priority.rmd`（原 `Suppl_Materials_individual_Exp_simple.rmd`）的 Exp 1a Methods 提取。使用变量 `df1a.T.basic` 和 `df1a.v.basic` 生成被试信息。
- **Stimuli and Tasks**：三个几何图形（三角形、正方形、圆形）与三个道德标签（好人、坏人、普通人）配对。配对在被试间平衡。
- **Procedure**：
  - 学习阶段：口头/书面告知 shape-label 配对关系（如"圆形=坏人"）。
  - 练习阶段：匹配任务，达到 60% 准确率后进入正式实验。
  - 正式试次流程：500ms fixation → 100ms shape-label 同时呈现 → 1100ms 反应窗口 → 500ms 反馈（正确/错误/太慢）。
  - 试次数量：THU 样本 6 blocks × 60 trials = 60 trials/condition × 6 conditions；WZU 样本 6 blocks × 120 trials = 120 trials/condition。

**Results**

- **Behavioral Results**：
  - 复用补充 Rmd 代码：`Val_plot_NHST(df.rt = df1a.v.rt_m, df.d = df1a.v.dprime_l)`
  - 生成 d' 和 RT 图（Figure 2A）。
  - 文字：描述 Good vs. Neutral vs. Bad 在 d' 和 RT 上的模式。

- **HDDM Results**（新增）：
  - 读取 `explore_files/HDDM/df1a_hddm_params.csv`
  - 提取 drift rate (v)、threshold (a)、non-decision time (t) 按 Valence (Good/Neutral/Bad) 分组
  - 生成 halfeye/violin plot（Figure 2B）
  - 文字：若 v_Good > v_Neutral，说明优先化发生在证据积累阶段

#### 2.2 Experiment 1b

**Method（只写与 1a 的差异）**

- **目的**：排除词汇熟悉度混淆。
- **差异**：
  - 使用匹配熟悉度的中文词："善人"（好）、"常人"（中）、"恶人"（坏）。
  - 选自 8 个候选词的熟悉度评定（n=35）。
  - 其他程序与 1a 完全相同。

**Results**
- Behavioral：复用 `Val_plot_NHST(df.rt = df1b.v.rt_m, df.d = df1b.v.dprime_l)`
- HDDM：读取 `df1b_hddm_params.csv`

#### 2.3 Experiment 1c

**Method（只写与 1a 的差异）**

- **目的**：排除词汇效价本身的影响。
- **差异**：
  - 使用三个中性名字（张、王、李），每个名字配一段道德行为描述（好/中/坏）。
  - 学习阶段增加记忆任务：被试先阅读并记忆行为描述，通过识别测试（>95% 准确率）后，再学习名字-图形配对。
  - 匹配任务中判断的是"名字-图形"是否匹配。
  - 其他程序同 1a。

**Results**
- Behavioral：复用 `Val_plot_NHST(df.rt = df1c.v.rt_m, df.d = df1c.v.dprime_l)`
- HDDM：读取 `df1c_hddm_params.csv`

---

### 3. Study 2: Sequential Presentation

#### 3.1 Experiment 2

**Method（只写与 1a 的差异）**

- **目的**：测试同时呈现是否导致被试形成期望策略；若序列呈现仍有效应，说明非策略驱动。
- **差异**：
  - 序列呈现：label 先呈现 50ms → scrambled mask 200ms → shape 后呈现 50ms。
  - Shape 呈现在噪声背景上（由 3/4 灰 + 1/4 白 scrambled 而成），非纯灰背景。
  - 反应窗口和反馈同 1a。
  - 总试次同 1a。
- **被试**：24 人曾参加 1a（间隔 ≥6 周），其余为新被试。

**Results**
- Behavioral：复用 `Val_plot_NHST(df.rt = df2.v.rt_m, df.d = df2.v.dprime_l)`
- HDDM：读取 `df2_hddm_params.csv`

---

### 4. Study 3: Domain Specificity

#### 4.1 Experiment 5

**Method（独立写法，差异较大）**

- **目的**：测试效应是否特异于道德领域，还是一般积极效价。
- **设计**：4（领域：道德、情绪、人物吸引力、场景吸引力）× 3（效价：好/中/坏）× 2（匹配/不匹配）被试内设计。
- **差异**：
  - 每个领域使用不同图形组（3 个圆形 / 3 个矩形 / 3 个三角形 / 3 个四边形）。
  - 被试完成 4 个 session，顺序随机化。
  - 每个 session：6 blocks × 120 trials。
  - 道德领域的标签：好人/坏人/普通人；情绪：积极/中性/消极词；人物/场景：吸引力评定。

**Results**
- **Behavioral**：
  - 复用补充 Rmd Exp 5 的绘图代码（`p_df5_sum`，四领域 × 效价 的 d' 和 RT 对比）。
  - **关键图**：展示只有道德领域有效应，其他三个领域无系统效价效应。
- **HDDM**：
  - 读取 `df5_hddm_params.csv`。
  - 参数包含 domain 维度（Emotion, Morality, Person, Scene）。
  - 分析：在 Morality 领域内检验 Good vs. Neutral/Bad 的 v 差异；或展示四领域的 v 模式对比。

---

### 5. Study 4: Replication with Masking and Noise

#### 5.1 Experiment 6a

**Method（只写与 1a/2 的差异）**

- **目的**：进一步验证稳健性，增加加工难度。
- **差异**：
  - 序列呈现 + 后向掩蔽：label 50ms → scrambled mask 900ms → shape 50ms + 噪声背景。
  - 更多试次：9 blocks × 120 trials = 180 trials/condition。
  - 刺激视角参数略有不同（4.6º vs. 3.7º）。
  - 呈现软件：E-Prime 2.0；显示器：CRT 100Hz。
- **注明**：ERP 数据质量不佳，本文只报告行为数据。

**Results**
- Behavioral：复用 `Val_plot_NHST(df.rt = df6a.v.rt_m, df.d = df6a.v.dprime_l)`
- HDDM：读取 `df6a_hddm_params.csv`

---

### 6. Cross-Experiment Bayesian Meta-Analysis

**来源**：主 Rmd `Notebook_Pos_Self_Salience_APA.rmd` 第 224–666 行（"Prioritization of good character" 部分）。

**保留内容**：
- `prepare data for first meta` 数据准备代码（已包含 1a, 1b, 1c, 2, 5, 6a）
- `first meta sdt`：三层贝叶斯模型 `sdt_val_m1`（`glmmModels/sdt_val_DummyCode_3_level.rds`）
- `first meta rt`：三层对数正态模型 `RT_val_m1`（`glmmModels/RT_val_EffectCode_3_level.rds`）
- 绘图代码：`p_dprime1`, `p_dprime1_diff`, `p_rt1`, `p_rt1_diff`
- 文字结果描述（median, HDI, probability of direction）

**删除/移动内容**：
- Mismatch trials 的 RT 详细描述 → 移到 `Suppl_Materials_Moral_Priority.rmd`

---

### 7. General Discussion（完全重写）

**核心内容**：
- 总结四个 Study 的核心发现：好道德优先化具有稳健性（1a-c, 2, 6a）和特异性（5）。
- HDDM 将效应定位在 **drift rate（v）**，说明优先化发生在**证据积累阶段**，而非决策阈值（a）或感知运动时间（t）。
- 明确区分于早期知觉的 negativity bias：任务阶段不同（perceptual decision-making vs. detection/awareness）。
- 简要提及自我参照可能是深层机制（指向论文 2），但不展开。
- Limitations：未预注册、行为数据无法完全排除所有策略、样本均来自中国大学生、未来可用眼动/EEG进一步验证。
- 结论：道德信息在知觉决策中具有优先地位，且这种优先化是道德特异性的。

---

## 四、代码复用与来源清单

| 新论文位置 | 来源文件 | 来源位置 | 操作 |
|-----------|---------|---------|------|
| Setup / 包加载 | 主 Rmd | 第 63–75 行 | 精简，移除 qgraph 等论文 2 包 |
| Introduction | — | — | **完全重写** |
| Disclosures | 主 Rmd | 第 153–159 行 | 删除 3a–7b 实验 |
| loadingData | 主 Rmd | 第 162–218 行 | 删除 3a–7b 的加载和排除代码 |
| Exp 1a Method | 补充 Rmd | Exp 1a Methods | 提取改写 |
| Exp 1a Results | 补充 Rmd | `ex1a-dprime-rt` | 复用 `Val_plot_NHST()` |
| Exp 1b Method | 补充 Rmd | Exp 1b Methods | 提取差异部分 |
| Exp 1b Results | 补充 Rmd | `ex1b-dprime-rt` | 复用代码 |
| Exp 1c Method | 补充 Rmd | Exp 1c Methods | 提取差异部分 |
| Exp 1c Results | 补充 Rmd | `ex1c-dprime-rt` | 复用代码 |
| Exp 2 Method | 补充 Rmd | Exp 2 Methods | 提取差异部分 |
| Exp 2 Results | 补充 Rmd | `ex2-dprime-rt` | 复用代码 |
| Exp 5 Method | 补充 Rmd | Exp 5 Methods | 提取改写 |
| Exp 5 Results | 补充 Rmd | `ex5-dprime-rt` | 复用 `p_df5_sum` 代码 |
| Exp 6a Method | 补充 Rmd | Exp 6a Methods | 提取差异部分 |
| Exp 6a Results | 补充 Rmd | `ex6a-dprime-rt` | 复用代码 |
| 跨实验元分析 | 主 Rmd | 第 224–666 行 | **整体迁移**，基本不变 |
| HDDM（每个实验） | `explore_files/HDDM/` | `*_hddm_params.csv` | **全新代码**：读取 CSV → 提取 v/a/t → 画图 |
| Mismatch RT | 补充 Rmd | 开头 mismatch 部分 | 移到 `Suppl_Materials_Moral_Priority.rmd` |
| Discussion | — | — | **完全重写** |

---

## 五、HDDM 分析的具体实施（每个实验）

对于每个实验，HDDM Results 包含三个参数：

1. **Drift Rate (v)**
   - 按 Valence (Good/Neutral/Bad) 分组提取后验均值
   - 生成 halfeye plot（Figure 各实验 HDDM 子图）
   - 文字：报告 Good vs. Neutral 的 median difference、95% HDI、P(direction)
   - 核心假设：v_Good > v_Neutral → 证据积累加速

2. **Threshold (a)**
   - 同样按 Valence 分组
   - 通常预期无系统差异 → 说明不是反应策略改变

3. **Non-decision Time (t)**
   - 简要报告，通常预期无差异

**跨实验 HDDM 汇总**（可选，放在 Meta-Analysis 之后或作为单独图）：
- 森林图：每个实验的 v_Good−v_Neutral 差异

---

## 六、`Suppl_Materials_Moral_Priority.rmd` 内容

新建文件，包含：

1. **Mismatch Trials RT Analysis**：原补充 Rmd 开头的 mismatch RT 图（`p_rt1_nm`, `p_rt1_diff_NM`）
2. **Detailed Descriptive Statistics**：每个实验的试次数、准确率、描述性统计表
3. **Sensitivity Analysis (Multiverse)**：
   - RT cutoff: 150 / 200 / 250 ms
   - Accuracy cutoff: 55% / 60% / 65%
   - 报告核心效应（Good vs. Neutral d' difference）在不同标准下的稳健性
4. **NHST Results**：每个实验的重复测量 ANOVA + 简单效应
5. **Complete HDDM Parameter Tables**：每个实验的 subject-level v/a/t 后验统计表

---

## 七、实施步骤

### Step 1：创建骨架（30 分钟）
1. 复制 `Notebook_Pos_Self_Salience_APA.rmd` → `Notebook_Moral_Priority_APA.rmd`
2. 删除 Introduction、Discussion
3. 删除 loadingData 中 3a–7b 的代码
4. 删除 Results 中"Modulation effect"和"The link between oneself"全部代码
5. 保留 Cross-Experiment Meta-Analysis 代码
6. 修改 YAML（标题、关键词）

### Step 2：插入逐个实验的方法与结果（2–3 小时）
对每个实验（1a, 1b, 1c, 2, 5, 6a）：
- 从补充 Rmd 提取 Methods 文字 → 插入对应位置
- 复用 `Val_plot_NHST()` 代码 → 生成 Behavioral Results 图
- 新写 HDDM 代码 → 读取 `explore_files/HDDM/df{exp}_hddm_params.csv` → 生成 v/a/t 图

### Step 3：重写 Introduction 和 Discussion（2–3 小时）

### Step 4：制作流程图（1 小时）
- Figure 1：基本 trial sequence（fixation → stimulus → response → feedback）
- 可使用 PPT/Illustrator/Keynote 绘制，导出为 PDF/PNG

### Step 5：验证编译（30 分钟）
- `rmarkdown::render('Notebook_Moral_Priority_APA.rmd')`
- 检查是否有新的 dplyr/包兼容性问题

### Step 6：编写补充材料（1–2 小时）
- 新建 `Suppl_Materials_Moral_Priority.rmd`
- 移入 mismatch RT 分析
- 写 sensitivity analysis 代码
- 补充 NHST 结果

---

*本计划基于 `Notebook_Pos_Self_Salience_APA.rmd`、`Suppl_Materials_individual_Exp_simple.rmd`（已修复 `summarise_each`）、`explore_files/HDDM/` 数据，以及用户确认的命名规范和结构偏好制定。*
