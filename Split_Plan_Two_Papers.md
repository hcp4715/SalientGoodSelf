# 拆分计划：从一篇大论文到两篇独立论文

## 更新说明（基于用户确认）

- **ERP 数据**：质量不佳，两篇文章均**只使用行为数据**
- **Exp 7a/7b**：已在 *Hu (2020, Good Me Bad Me)* 发表，**不再使用**
- **发表策略**：两篇文章将**同步预印本（preprint）**，无时间依赖，可并行准备
- **Exp 6a**：行为数据确认可用，作为纯行为实验纳入论文 1
- **Exp 1a/1b/1c**：合并为论文 1 的 **Study 1**（三个子实验），避免审稿人质疑实验重复

---

## 一、拆分的核心逻辑

原稿试图同时回答两个问题，导致理论焦点分散、实验数量过多、故事线复杂：

1. **现象学问题**：道德信息是否在知觉匹配中被优先加工？如果是，是"好"还是"坏"？
2. **机制问题**：这种优先化的驱动力是什么？是普遍积极效价（valence account），还是自我参照（self-binding account）？

**拆分原则**：
- 每篇论文只聚焦**一个问题**，形成完整、独立的 story arc
- 每篇论文包含：理论框架 → 验证实验 → 控制/排除实验 → 计算建模 → 讨论
- 利用已完成的 HDDM 分析直接回应审稿人 "how exactly morality matters" 的质疑

---

## 二、论文 1：现象学——好道德在知觉决策中的优先化

### 建议标题
**Positive Moral Character Is Prioritized in Perceptual Decision-Making: Evidence from Multiverse Bayesian and Drift Diffusion Modeling**

或更简洁：
**The Positive Moral Bias in Perceptual Decision-Making**

### 核心研究问题
道德信息是否在知觉决策（perceptual decision-making）中被优先加工？这种优先化是道德特异性的吗？其计算认知机制是什么（证据积累 vs. 反应策略）？

### 理论定位（回应 PS 审稿人）
- **明确区分加工阶段**：本研究测量的是 **perceptual decision-making**（感觉输入与内部表征匹配后的证据积累过程），而非早期视觉检测（detection）或意识（awareness）。
- **区分于 IAT**：perceptual matching task 要求在线整合感觉输入与习得关联，其 RT 和 d' 反映的是证据积累效率；IAT 测量的是内隐态度的相对强度，两者在任务逻辑和认知过程上不同。
- **引入计算建模**：HDDM 区分 drift rate（v，证据积累速度）和 threshold（a，决策保守性），直接定位效应发生的加工阶段。

### 实验构成与故事线

| 新编号 | 原实验 | 角色 | 核心贡献 |
|--------|--------|------|----------|
| Study 1 | Exp 1a, 1b, 1c | 主效应 + 控制 | 基础范式 + 排除词汇熟悉度(1b)和效价混淆(1c) |
| Study 2 | Exp 2 | 排除 | 序列呈现（label → mask → shape），排除同时呈现导致的期望/策略效应 |
| Study 3 | Exp 5 | 特异性 | 四领域比较：道德 vs. 情绪 vs. 人物吸引力 vs. 场景吸引力，证明效应的道德特异性 |
| Study 4 | Exp 6a | 复制/拓展 | 行为数据：序列呈现+后向掩蔽+噪声背景，进一步验证稳健性 |

**故事线**：
1. **存在性**（Study 1）：好道德被优先，效应稳健，不受词汇混淆影响
2. **稳健性**（Study 2）：即使序列呈现消除同时性，效应仍在，说明不是简单的期望驱动
3. **特异性**（Study 3）：效应是道德特异性的，不能推广到一般积极效价
4. **计算机制**（Study 4 + HDDM）：效应体现在 drift rate（v）上，说明是证据积累阶段的质量差异，而非反应策略（a）或非决策时间（t）

### 统计分析
- **三层贝叶斯元分析**：对 1a, 1b, 1c, 2, 5（道德条件）, 6a 的 d' 和 RT 进行跨实验整合（类似原稿第一部分）
- **敏感性分析**：对 RT 剔除阈值（150/200/250 ms）和准确率阈值（55%/60%/65%）进行 multiverse 分析
- **HDDM**：
  - 对每个实验分别拟合 drift-diffusion model（stimulus-coding 或 trial-by-trial）
  - 核心对比：Good vs. Neutral 的 drift rate（v）差异
  - 若 v_Good > v_Neutral，说明优先化发生在证据积累阶段
  - 检查 threshold（a）和非决策时间（t）是否有系统差异

### 讨论要点
- 与早期知觉研究（Anderson, Gantman）的 negativity bias 区分：任务阶段不同（detection/awareness vs. decision-making）
- 好道德优先化可能反映社会期望或道德自我相关性的前兆（为论文 2 铺垫）
- 计算建模将效应定位在 evidence accumulation，回应审稿人 "how exactly"

---

## 三、论文 2：机制——自我参照是道德优先化的核心驱动力

### 建议标题
**Self-Referencing Prioritizes Good Moral Character: The Role of Self-Binding in Perceptual Decision-Making**

### 核心研究问题
好道德的优先化是源于普遍积极效价（对所有对象都如此），还是特异于自我参照？自我与道德的联结是显性的（任务相关）还是内隐的（任务无关）？

### 理论定位
- 建立在论文 1（或前人研究）的基础上：已知好道德在知觉匹配中有优先效应
- 检验两个竞争假设：
  - **Valence account**：积极效价普遍优先，无论指向自我还是他人
  - **Self-binding account**：优先化只发生在自我相关的好道德上
- 引入 **moral self-view / true self** 理论（Strohminger, De Freitas）作为解释框架
- **Hu (2020)** 已发表 Good Me Bad Me，可作为相关前期工作引用，但本论文聚焦于新的实验证据（3a-b, 4a-b, 6b）

### 实验构成与故事线

| 新编号 | 原实验 | 角色 | 核心贡献 |
|--------|--------|------|----------|
| Study 1a | Exp 3a | 显性交互 | 2×3×2 设计：self/other × good/neutral/bad × match/mismatch；高认知负荷版本 |
| Study 1b | Exp 3b | 复制 | 同 3a 设计，但 self 和 other 分 block 进行，降低认知负荷；确认交互稳健 |
| Study 2a | Exp 4a | 内隐（身份相关） | 只学 self-other 关联；道德词内嵌于 shape（任务无关）。若 good-self 仍优先，说明内隐绑定 |
| Study 2b | Exp 4b | 内隐（道德相关） | 只学道德-图形关联；self/other 内嵌于 shape（任务无关）。若 good+self 仍优先，说明双向内隐绑定 |
| Study 3 | Exp 6b | 复制/拓展 | 两天设计：day 1 学习+行为；day 2 行为；验证 3a-b 的模式 |

**故事线**：
1. **显性交互**（Study 1a-b）：self × valence 显著交互；好道德优势仅出现在 self 条件，排除 valence account
2. **内隐绑定（身份框架）**（Study 2a）：即使道德效价任务无关，good-self 仍有优势，说明 self-good 联结是自动的
3. **内隐绑定（道德框架）**（Study 2b）：即使自我任务无关，self+good 仍有优势，说明绑定是双向的
4. **计算机制**（Study 3 + HDDM）：self × valence 的交互体现在 drift rate（v）上，即自我参照改变了道德信息的证据积累速度

### 统计分析
- **三层贝叶斯元分析**：对 3a, 3b, 6b（day1/day2 可分开或合并）进行跨实验整合，聚焦 self × valence 交互
- **单独建模**：4a 和 4b 因设计不同（task-irrelevant manipulation），分别用贝叶斯 GLM，聚焦任务无关因素的调节效应
- **差异的差异（difference-of-differences）**：
  - (Good-Self − Neutral-Self) vs. (Good-Other − Neutral-Other) 在 d' 和 RT 上的差异
  - 这是检验 self-binding account 的最直接证据
- **HDDM**：
  - 3a, 3b, 6b：检验 self × valence 交互在 v 上的体现
  - 4a, 4b：检验 task-irrelevant 因素（道德词或身份词）是否调节 v
  - 若 task-irrelevant good 提高 self 条件的 v，说明内隐绑定发生在证据积累阶段

### 讨论要点
- 自我参照是道德优先化的**必要条件**而非充分条件：只有 good + self 才产生优先化
- 支持 **moral true self** 观点：道德善被视为自我的核心组成部分
- 内隐绑定证据：即使任务无关，self 和 good 的共现仍自动促进加工
- 与论文 1 的衔接：论文 1 发现的好道德优先化，其底层机制正是自我参照（可在 General Discussion 中明确连接）
- 与 Hu (2020) 的关系：本研究在 Good Me Bad Me 基础上，使用更系统的实验设计（显性+内隐操纵）和计算建模验证机制

---

## 四、两论文之间的协调与边界

### 1. 数据复用与自引
| 问题 | 解决方案 |
|------|----------|
| 论文 2 需要引用"好道德优先"的基础效应 | 论文 2 引言简要陈述"已有行为研究发现好道德在知觉匹配中有优势"，引用论文 1（预印本）或 Hu (2020)。无需重复报告论文 1 的实验数据。 |
| 两个论文都用 HDDM | 分析对象不同。论文 1 聚焦 valence main effect on v；论文 2 聚焦 self × valence interaction on v。 |
| 方法部分重叠（基本范式相同） | 每篇论文独立撰写方法，但可共享核心描述。论文 2 需额外增加自我参照操纵的说明。 |

### 2. 实验 5（特异性）的归属
- **明确归属论文 1**。论文 2 不需要引用实验 5 的详细结果，但在讨论中可提及"该效应不能归结为一般积极效价"（引用论文 1）。

### 3. ERP 数据
- 两篇文章均**不使用 ERP 数据**，只报告行为数据（d' 和 RT）及 HDDM
- 若未来 ERP 分析完善，可另文发表

### 4. Exp 7a/7b
- 已在 **Hu (2020, Good Me Bad Me)** 发表，两篇文章均**不再使用**
- 论文 2 可在引言或讨论中引用该文作为前期工作

---

## 五、为回应审稿人需做的共同工作

两篇论文都需要完成以下修改，以回应 PS 审稿人的核心关切：

### 1. 补充实验流程图（高优先级）
- 为基本 trial sequence 制作示意图（fixation → stimulus → response → feedback）
- 为自我参照任务制作示意图（shape 内嵌文字 vs. label 下方呈现）
- 放入正文 Figure 1，确保读者无需读 Sui et al. 就能理解任务

### 2. 敏感性分析 / Multiverse 分析（高优先级）
- RT 下限：150 ms, 200 ms, 250 ms
- 准确率下限：55%, 60%, 65%
- 报告核心效应在不同剔除标准下的稳健性
- 可用 `specr` 或自定义 R 代码实现

### 3. 明确理论术语
- **删除或重新定义** "negative moral bias effect" 这一术语
- 统一使用：
  - "positive moral bias in perceptual decision-making"（论文 1）
  - "self-referencing prioritization of good character"（论文 2）
- 在 Introduction 明确区分 detection / attention / awareness / recognition / decision-making

### 4. 补充频率派统计
- 在 Supplementary 中补充重复测量 ANOVA + 简单效应检验
- 作为主贝叶斯分析的对照，回应审稿人 "Could we also see an error-corrected hypothesis test?"

### 5. 透明性声明
- 明确声明实验未预注册
- 说明样本量确定方式（原稿中 3b 用了 G*Power，其他实验可补充类似说明）
- 所有剔除标准和分析代码公开（已在 OSF 上，需在手稿中强调）

---

## 六、实施路线图

### Phase 1：基础设施（2-3 周）
1. **整理 HDDM 结果**
   - 提取所有实验的 v, a, t 参数
   - 按论文 1 和论文 2 分组汇总
   - 制作参数对比表和森林图
2. **敏感性分析**
   - 对两个论文涉及的所有实验跑 multiverse 分析
   - 生成 robustness figure
3. **制作流程图**
   - 用 PPT/Illustrator 绘制 trial sequence（同时呈现 + 序列呈现 + 自我参照三种版本）

### Phase 2：并行推进两篇文章（4-8 周）
- 论文 1：重写 Introduction → 整合 HDDM（valence effect on drift rate）→ 敏感性分析 → 初稿
- 论文 2：重写 Introduction → 整合 HDDM（self × valence interaction on drift rate）→ 差异的差异分析 → 初稿
- 两篇文章可完全并行，由同一人主导可错开 1-2 周以避免疲劳

### Phase 3：同步预印本与投稿（第 8-10 周）
- 两篇文章完成后同步上传 **PsyArXiv** 或 **OSF Preprints**
- 预印本互相引用，正式投稿时注明 companion paper
- 正式投稿目标期刊：
  - 论文 1 → *Cognition* / *JEP: General*
  - 论文 2 → *SPPS* / *Cognition* / *JPSP*

---

## 七、投稿目标期刊建议

### 论文 1
| 期刊 | 匹配度 | 理由 |
|------|--------|------|
| **Cognition** | ★★★★★ | 重视计算建模和加工机制；接受多实验系列 |
| **JEP: General** | ★★★★★ | 适合行为+计算建模；对知觉决策有兴趣 |
| **Attention, Perception, & Psychophysics** | ★★★★☆ | 专注知觉与注意，但影响因子较低 |
| **Quarterly JEP** | ★★★★☆ | 适合系列实验，但偏认知心理学 |

### 论文 2
| 期刊 | 匹配度 | 理由 |
|------|--------|------|
| **Social Psychological and Personality Science** | ★★★★★ | 适合社会认知机制；接受较短格式 |
| **JPSP** | ★★★★☆ | 若机制故事强（自我+道德），这是顶刊；但竞争激烈 |
| **Cognition** | ★★★★★ | 若强调计算建模（HDDM），同样适合 |
| **European JSP** | ★★★★☆ | 对社会自我认知友好 |

---

## 八、风险与备选方案

| 风险 | 备选方案 |
|------|----------|
| 论文 1 审稿人认为 Study 1（1a-c）太相似 | 正文合并呈现，重点报告跨实验元分析；1b/1c 的详细描述和词频/行为描述评分放入 Supplementary |
| 论文 2 审稿人质疑无基础效应 | 论文 2 引言引用论文 1 预印本 / Hu (2020) 作为基础效应的证据；无需重复报告 |
| HDDM 结果不理想（如效应在 a 而非 v 上） | 调整理论框架：若效应在 threshold 上，强调"道德信息降低决策保守性"；若在 t 上，强调编码速度。诚实报告并与文献对比 |
| Exp 4a/4b 效应较弱 | 放入补充材料，正文聚焦 3a/3b/6b 的强交互；或用贝叶斯因子说明证据强度 |
| 两篇文章同时审稿时被质疑数据切割 | 预印本互相引用，明确每篇论文的研究问题和数据边界；这是合法的论文拆分（原稿太臃肿，拆分后每篇更聚焦） |

---

## 九、下一步具体行动建议

1. **立即开始**：整理 HDDM 参数表（`explore_files/HDDM/` 中的 `*_hddm_params.csv`）
2. **本周内**：确定两篇文章的 Introduction 框架
3. **两周内**：完成敏感性分析代码和流程图
4. **一个月内**：论文 1 初稿完成
5. **两个月内**：两篇文章同步预印本

---

*本计划基于原稿内容、PS 审稿意见、现有 HDDM/行为数据及用户确认（ERP 不用、7a/7b 已发表、同步预印本、6a 行为可用、1a-c 合并）制定。*
