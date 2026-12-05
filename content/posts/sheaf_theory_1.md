+++
title = "层论（一）：层与 Čech 上同调"
date = 2026-12-05

[extra]
math = true
tikzcd = true

[taxonomies]
categories = ["知识"]
tags = ["数学", "几何学"]
+++

本文最初为一些碎片学习的整合，之后部分内容被重新整理到其它文章中。这里单独讨论层论给出的视角，参考 [The Stacks project](https://stacks.math.columbia.edu/browse) 及借助 AI 完成。

<!-- more -->

## 层
首先，对拓扑空间 $X$，其上的一个 $\mathcal C$-值**预层** $\mathcal F$ 是一个从 $X$ 的开集格（按包含偏序）到 $\mathcal C$ 的反变函子。$\mathcal F(U)$ 的元素称为 $U$ 上的**截面**；$V \subseteq U$ 对应的态射 $\mathrm{res} _{U, V}: \mathcal F(U) \to \mathcal F(V)$ 称为从 $U$ 到 $V$ 的**限制映射**。

我们考虑如下例子（连续实值函数层），$\mathcal F$ 是 Abel 群值的（群运算是逐点相加），有限制映射给出的就是函数的限制。故常将 $\mathrm{res} _{U, V}(s)$ 简记为 $s|_V$.

$$\mathcal C^0(U) = \set{f: U \to \R | f \text{ continuous}}$$

一个预层 $\mathcal F$ 称为**层**（sheaf），如果对 $X$ 的任意开集 $U$ 及 $U$ 的开覆盖 $\set{U_i}$，满足局部确定性：

$$(\forall i: \mathrm{res} _ {U, U _i}(s) = \mathrm{res} _{U, U _i}(t)) \implies s = t$$

及粘合性：如果对一族截面 $s _i \in \mathcal F(U _i)$ 它们在重叠部分一致（即下式），则存在截面 $s \in \mathcal F(U)$ 使得对每个 $i$ 都有 $\mathrm{res} _{U, U _i}(s) = s _i$.

$$\mathrm{res} _{U _i, U _i \cap U _j}(s _i) = \mathrm{res} _{U _j, U _i \cap U _j}(s _j)$$

由局部确定性这还是唯一的。这两个条件也可以视作下图是等化子：

$$
\begin{tikzcd}
\mathcal F(U) \arrow[r, "\prod_i \mathrm{res} _{U, U _i}"] &
\prod _i \mathcal F(U _i)
\arrow[r, shift left, "\prod _{i, j} \mathrm{res} _{U _i, U _i \cap U _j}"]
\arrow[r, shift right, "\prod _{i, j} \mathrm{res} _{U _j, U _i \cap U _j}"'] &
\prod _{i, j} \mathcal F(U _i \cap U _j)
\end{tikzcd}
$$

{% <note> %}
这个定义允许空指标集给出空集的开覆盖，从而要求 $\mathcal F(\emptyset)$ 是终对象（对于集合值，是单点集），故对不交的开集 $U, V$ 有 $\mathcal F(U \times V) = \mathcal F(U) \times \mathcal F(V)$.
{% </note> %}

类似地有光滑函数层、全纯函数层。给集合 $A$ 赋离散拓扑，令 $\underline A(U)$ 是从 $U$ 到 $A$ 的局部常值函数（此处也即连续函数）集合，就得到**常值层**。

## 茎与层态射
仿照[函数芽](@/posts/smooth_manifolds_1.md)，令 $(U, s) \sim (V, t)$ 若在 $x$ 的某个邻域恒同，其等价类就是 $s$ 在 $x$ 的芽（germ），记为 $s_x$. 点 $x$ 处的**茎**（stalk）定义为如下余极限（过渡映射是截面的限制，此即所有邻域截面的芽组成的对象）：

$$\mathcal F_x = \mathrm{colim}_{U \ni x} \mathcal F(U)$$

这个定义使得存在如下典范的单射：

$$
\begin{aligned}
\mathcal F(U) &\longrightarrow \prod_{x \in U} \mathcal F_x \\\\
s &\longmapsto \prod_{x \in U} [(U, s)]
\end{aligned}
$$

两个预层之间的态射 $\varphi: \mathcal F \to \mathcal G$ 就是自然变换，即每个开集上都有与限制映射交换的映射 $\varphi _U: \mathcal F(U) \to \mathcal G(U)$，层态射会在每一点诱导 $\varphi _x: \mathcal F _x \to \mathcal G _x$.

由前面的典范单射知 $\varphi$ 是同构当且仅当每个 $\varphi_x$ 都是同构。Abel 群值层序列的正合性同理。因此，可定义下短正合列的含义是对每个 $x$ 取茎后都得到 Abel 群的短正合列：

$$0 \to \mathcal F \xrightarrow{\iota} \mathcal G \xrightarrow{\pi} \mathcal H \to 0$$

{% <example> %}
考虑 $\mathcal F(U) = C(U, \Z)$（其中 $\Z$ 取离散拓扑），$\mathcal G(U) = C(U, \R)$，$\mathcal H(U) = C(U, \R/\Z)$，$\iota$ 是将整数值函数嵌入成实数值函数，$\pi_U(g)(x) = g(x) + \Z$，则满足上述短正合列。
{% </example> %}

## 景
实际上前面层的定义用到的 $\operatorname{Open}(X)$ 可以替换为更一般的范畴。在 $\operatorname{Open}(X)$ 中 $U_i \cap U_j$ 即纤维积 $U_i \times_U U_j$.

设 $\mathcal C$ 是具有纤维积的小范畴。一个**景**（site）[^sites]是 $\mathcal C$ 与集合 $\mathrm{Cov}(\mathcal C)$，对每个对象 $U$ 指定若干态射族 $\set{U_i \to U}_{i \in I}$ 为覆盖族，并要求满足：
- 同构是覆盖，即单个同构 $V \to U$ 组成的族是 $U$ 的覆盖
- 覆盖可复合，即若 $\set{U_i \to U}$ 是覆盖，每个 $U_i$ 有覆盖 $\set{V _{ij} \to U  _i}$，则所有 $V _{ij} \to U$ 也组成覆盖
- 若 $\set{U_i \to U}$ 是覆盖，则对任意 $V \to U$，$\set{U_i \times_U V \to V}$ 也是覆盖

## Čech 上同调
### 局部提升的障碍
先考虑上面的 Abel 群层短正合列，并将 $\mathcal F$ 通过 $\iota$ 看作 $\mathcal G$ 的子层。取定 $h \in \mathcal H(X)$ 及开覆盖 $X = \bigcup_i U_i$，再取截面 $g_i \in \mathcal G(U_i)$ 使得 $\pi_{U_i}(g_i) = h|_{U_i}$，称为局部提升。

在 $U_i \cap U_j$ 上，$g_i$ 与 $g_j$ 映到同一截面，故它们的差属于 $\ker \pi$，由正合性可以唯一视作 $\mathcal F$ 的截面：

$$c _{ij} = g _j| _{U _i \cap U _j} - g _i| _{U _i \cap U _j} \in \mathcal F(U _i \cap U _j)$$

如果所有 $c_{ij}$ 都为零，局部提升就可以粘合成整体提升，但这不总是成立。又我们观察到 $U_i \cap U_j \cap U_k$ 上有相容关系 $c_{ij} + c_{jk} + c_{ki} = 0$.

取 $\mathcal F(U_i)$ 的截面 $b_i$，则 $g_i' = g_i + b_i$ 也是 $h$ 的局部提升。那么对于粘合成整体提升的障碍，我们有一种模糊的直观是：

$$\check H^1(\mathfrak U, \mathcal F) = \frac{\set{(c _{ij}) | c _{ij} + c _{jk} + c _{ki} = 0}}{\set{(b _j - b _i) | b _i \in \mathcal F(U _i)}}$$

### Čech 复形
固定拓扑空间 $X$ 上的 Abel 群层 $\mathcal F$ 以及开覆盖 $\mathfrak U = \set{U_i}_{i \in I}$，定义 $p$ 次 **Čech 余链群**：

$$\check C^p(\mathfrak U, \mathcal F) = \prod _{i _0, \dots, i _p \in I} \mathcal F(U _{i _0} \cap \cdots \cap U _{i _p})$$

定义**余边界算子** $\delta^p: \check C^p(\mathfrak U, \mathcal F) \to \check C^{p+1}(\mathfrak U, \mathcal F)$ 为（允许重复指标）：

$$(\delta^p c) _{i _0 \dots i _{p+1}} = \sum _{k=0}^{p+1} (-1)^k c _{i _0 \dots \widehat{i _k} \dots i _{p+1}}\big| _{U _{i _0} \cap \cdots \cap U _{i _{p+1}}}$$

其中低次的情形即：

$$
\begin{align*}
(\delta^0 s) _{ij} &= s _j| _{U _i \cap U _j} - s _i| _{U _i \cap U _j} \\\\
(\delta^1 c) _{ijk} &= c _{ij} + c _{jk} + c _{ki}
\end{align*}
$$

易见这些群构成一个余链复形，称为关于覆盖 $\mathfrak U$ 的 **Čech 复形**：

$$
\check C^0(\mathfrak U, \mathcal F)
\xrightarrow{\delta^0} \check C^1(\mathfrak U, \mathcal F)
\xrightarrow{\delta^1} \check C^2(\mathfrak U, \mathcal F)
\xrightarrow{\delta^2} \cdots
$$

有了这些，容易想见，关于覆盖 $\mathfrak U$、以 $\mathcal F$ 为系数的 $p$ 阶 **Čech 上同调群**是：

$$
\check H^p(\mathfrak U, \mathcal F)
= \frac{\ker(\delta^p: \check C^p \to \check C^{p+1})}
{\operatorname{im}(\delta^{p-1}: \check C^{p-1} \to \check C^p)}
$$

这里约定 $\check C^{-1} = 0$、$\delta^{-1} = 0$，从而 $\check H^0(\mathfrak U, \mathcal F) \cong \mathcal F(X)$.

{% <example> %}
取 $X = S^1$ 及常值层 $\underline{\Z}$，令 $q(t) = e^{2\pi\mathrm it}$，选取开覆盖 $\mathfrak U = \set{U_0, U_1}$，其中 $U_0 = S^1 \setminus \set{-1} = q((-1/2, 1/2))$，$U_1 = S^1 \setminus \set{1} = q((0, 1))$.

容易给出 $\check C^0(\mathfrak U, \underline{\Z}) \cong \Z^2$ 及 $\check C^1(\mathfrak U, \underline{\Z}) \cong \Z^6$，其中 $\underline{\Z}(U _0 \cap U _1) \cong \Z^2$，仔细讨论得到：

$$\check H^1(\mathfrak U, \underline{\Z}) \cong \frac{\Z^2}{\set{(k, k) | k \in \Z}} \cong \Z$$
{% </example> %}

### 覆盖的加细
为了让上同调群的定义与 $\mathfrak U$ 无关，需要比较不同覆盖。称 $\mathfrak V$ 是 $\mathfrak U$ 的**加细**，若 $\mathfrak V = \set{V _j} _{j \in J}$ 的每个成员都包含于某个 $U _i$

选择指标映射 $\rho: J \to I$，使 $V _j \subseteq U _{\rho(j)}$，便可以限制余链：

$$
(\rho^\ast c) _{j _0 \dots j _p}
= c _{\rho(j _0) \dots \rho(j _p)}\big| _{V _{j _0 \dots j _p}}
$$

这个映射与余边界算子交换，因而诱导 $\check H^p(\mathfrak U, \mathcal F) \to \check H^p(\mathfrak V, \mathcal F)$. 以加细为方向，上面的群构成一个有向系统；取其余极限，便定义了 $X$ 以 $\mathcal F$ 为系数的 **Čech 上同调**：

$$\check H^p(X, \mathcal F) = \mathrm{colim}_{\mathfrak U} \check H^p(\mathfrak U, \mathcal F)$$

---

[^sites]: 采用的定义来自 The Stacks Project Authors, “Sites,” in *The Stacks Project*, § 7.6, [Tag 00VG](https://stacks.math.columbia.edu/tag/00VG).
