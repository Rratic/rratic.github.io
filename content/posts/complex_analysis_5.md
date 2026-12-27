+++
title = "单复变（五）：调和函数与 Dirichlet 问题"
date = 2026-12-21
updated = 2026-12-27

[extra]
math = true

[taxonomies]
categories = ["数学"]
tags = ["分析学"]
+++

Dirichlet 问题研究的是，已知边界上的值，找到区域内部的[调和函数](@/posts/complex_analysis_1.md)的问题。容易想见这个问题在物理上的动机。

<!-- more -->

## 调和函数
### 平均值性质
{% <theorem> %}
若 $u: G \to \R$ 是调和函数，则它是实光滑的。
{% </theorem> %}

在任一点处，取小邻域，这个邻域单连通，可以在其中找调和共轭，对应的 $f = u + \mathrm iv$ 解析，故无穷次可导，故 $u$ 无穷次可导。

同理，如果 $G$ 包含某个闭圆盘 $\bar B(a; r)$，则有实版本的平均值定理：

$$u(a) = \frac 1 {2\pi} \int_0^{2\pi} u(a + re^{\mathrm i\theta}) \mathrm d\theta$$

我们称满足这个性质的 $u: G \to \R$ 满足 Mean Value Property (MVP) 条件。

{% <theorem title="最大值原理Ⅰ"> %}
若 $u: G \to \R$ 连续，满足 MVP，若 $a \in G$ 使得恒有 $u(a) \geq u(z)$，则 $u$ 是常值。
{% </theorem> %}

令 $A = \set{z \in G | u(z) = u(a)}$，由连续性，$A$ 在 $G$ 中闭。设 $z_0 \in A$ 及 $\bar B(z_0; r) \subseteq G$，若其中存在 $u(b) \neq u(a)$ 则 $u(b) < u(a)$，由连续性这使得其中非 $z_0$ 点均有 $u(b) < u(a)$，而这与 MVP 矛盾。故 $\bar B(z_0; r) \subseteq A$，$A$ 开。由 $G$ 连续性 $A = G$，原命题成立。

{% <theorem title="最大值原理Ⅱ"> %}
设 $u, v: G \to \R$ 有界连续，满足 MVP，如果对 $G$ 在 $\bar \Complex$ 边界的每一点 $a$ 都有下式成立，则恒有 $u < v$ 或恒有 $u = v$：

$$\limsup_{z \to a} u(z) \leq \liminf_{z \to a} v(z)$$
{% </theorem> %}

我们有下式。不妨 $v(z) = 0$，使用最大值原理Ⅰ即可：

$$\limsup_{z \to a} [u(z) - v(z)] \leq 0$$

其推论是，如果连续函数 $w: \bar G \to \R$ 满足 MVP 且在边界上为零，则在内部为零。因为若令 $u = w$ 及 $v = 0$，则恒有 $u < 0$ 或恒有 $u = 0$，反之亦然。故恒为零。

### 圆盘上的调和函数
{% <definition title="Poisson 核"> %}
对于 $0 \leq r < 1$ 与 $\theta \in \R$，定义 Poisson 核是：

$$
\begin{split} P_r(\theta)
&\coloneqq \sum_{n=-\infty}^\infty r^{|n|} e^{\mathrm in\theta} \\\\
&= \mathrm{Re}\left(\frac{1 + re^{\mathrm i\theta}}{1 - re^{\mathrm i\theta}}\right) \\\\
&= \frac{1 - r^2}{1 - 2r\cos \theta + r^2}
\end{split}
$$
{% </definition> %}

有 Poisson 核从 $-\pi$ 到 $\pi$ 的积分是 $2\pi$；恒大于零。

{% <theorem title="圆盘的 Dirichlet 问题"> %}
单位圆盘 $D$，连续函数 $f: \partial D \to \R$，存在唯一的连续函数 $u: \bar D \to \R$，满足在 $\partial D$ 上 $u(z) = f(z)$，而在 $D$ 内 $u$ 调和。
{% </theorem> %}

考虑下式，分析知满足条件。唯一性是因为，若 $v$ 也满足，则 $u - v$ 在边界上为零，由最大值原理Ⅱ的推论知恒为零。

$$
\begin{split} u(re^{\mathrm i\theta})
&= \frac 1 {2\pi} \int_{-\pi}^\pi \mathrm{Re}\left[\frac{1 + re^{\mathrm i(\theta - t)}}{1 - re^{\mathrm i(\theta - t)}}\right] f(e^{\mathrm it}) \mathrm dt \\\\
&= \mathrm{Re}\left(\frac 1 {2\pi} \int_{-\pi}^\pi f(e^{\mathrm it}) \left[\frac{e^{\mathrm it} + z}{e^{\mathrm it} - z}\right] \mathrm dt\right)
\end{split}
$$

{% <theorem title="MVP 的刻画"> %}
设 $u: G \to \R$ 连续，满足 MVP，则 $u$ 调和。
{% </theorem> %}

可以在每个小圆盘使用上一定理。

{% <theorem title="Harnack 不等式"> %}
设 $u: \bar B(a; R) \to \R$ 连续，在 $B(a; R)$ 调和，$u \geq 0$，则对 $0 \leq r < R$ 与 $\theta$ 有：

$$\frac{R - r}{R + r} u(a) \leq u(a + re^{\mathrm i\theta}) \leq \frac{R + r}{R - r} u(a)$$
{% </theorem> %}

定义 $\mathrm{Har}(G)$ 是 [$C(G, \Complex)$](@/posts/complex_analysis_4.md) 的那些调和函数构成的空间。

{% <theorem title="Harnack 定理"> %}
度量空间 $\mathrm{Har}(G)$ 是完备的；对 $\mathrm{Har}(G)$ 的序列 $u_1 \leq u_2 \leq \cdots$，则要么 $u_n$ 在 $G$ 的紧子集上一致收敛到 $\infty$，要么收敛到一个调和函数。
{% </theorem> %}

证明略。

### 上/下调和函数
{% <definition title="上/下调和函数"> %}
对 $\varphi: G \to \R$ 连续函数，称 $\varphi$ 是下调和/上调和函数，若对 $\bar B(a; r) \subseteq G$，

$$\varphi(a) \leq/\geq \frac 1 {2\pi} \int_0^{2\pi} \varphi(a + re^{\mathrm i\theta}) \mathrm d\theta$$
{% </definition> %}

类似前面证明可以得到最大值原理Ⅲ、Ⅳ，反过来也同理。

{% <theorem> %}
对 $\varphi: G \to \R$ 连续函数，$\varphi$ 下调和当且仅当，对任意子区域 $G_1$ 与 $G_1$ 上的调和函数 $u_1$，有 $\varphi - u_1$ 满足 MVP 性质。
{% </theorem> %}

证明略。

{% <definition title="Perron 族"> %}
区域 $G$，连续函数 $f: \partial_\infty G \to \R$，定义 Perron 族 $\mathscr P(f, G)$ 包含所有下调和函数 $\varphi: G \to \R$，满足对任意 $a \in \partial_\infty G$ 有：

$$\limsup_{z \to a} \varphi(z) \leq f(a)$$
{% </definition> %}

易见 $\mathscr P(f, G)$ 非空。可以证明 $u(z) = \sup \set{\varphi(z) | \varphi \in \mathscr P(f, G)}$ 定义了一个 $G$ 中的调和函数。为了解决 Dirichlet 问题，我们需要考虑在何种条件下 $\lim_{z \to a} u(z)$ 与 $f(a)$ 相等。

## Dirichlet 问题
{% <definition title="Dirichlet 区域"> %}
区域 $G$ 称为 Dirichlet 区域，如果对每个连续函数 $f: \partial_\infty G \to \R$，存在连续函数 $u: \bar G \to \R$，在边界上与 $f$ 恒等，在内部调和。
{% </definition> %}

$G$ 在 $a$ 处的“屏障函数”定义为一族函数 $\set{\psi_r | r > 0}$，其中：
1. $\psi$ 在 $G \cap B(a; r)$ 上上调和，且 $0 \leq \psi_r(z) \leq 1$
2. $\lim_{z \to a} \psi_r(z) = 0$
3. 对 $G$ 中 $|w - a| = r$，$\lim_{z \to w} \psi_r(z) = 1$

这刻画的是边界点的正则性，我们有：区域 $G$ 是 Dirichlet 区域当且仅当在 $\partial_\infty G$ 每一点存在“屏障函数”。但这个性质不好验证，故我们拓扑地给出：

{% <theorem> %}
$G$ 为 $\Complex$ 中区域，$a \in \partial_\infty G$ 满足 $\bar \Complex - G$ 中含有 $a$ 的分支不是单点 $\set{a}$，则 $G$ 在 $a$ 处有“屏障函数”。
{% </theorem> %}

其推论是，单连通区域是 Dirichlet 区域。

{% <question title="共形模"> %}
区域 $\mathrm{ann}(0; r_1, R_1)$ 与 $\mathrm{ann}(0; r_2, R_2)$ 存在共形映射当且仅当它们如下共形模相等：

$$\bmod A \coloneqq \frac 1 {2\pi} \log \frac R r$$
{% </question> %}

之前已经给出了[一种证明](@/posts/complex_analysis_4.md)，这里给出另一种证明。对于 $C^1$ 的 $u: G \to \R$，定义如下 Dirichlet 能量，易知这在共形映射下不变：

$$D_G(u) = \iint_G |\nabla u|^2 \mathrm dA$$

考察在 $|z| = r$ 上取 $0$，在 $|z| = R$ 上取 $1$ 的 Dirichlet 问题，有以下解：

$$u(z) = \frac{\log |z| - \log r}{\log R - \log r}$$

由最大值原理，它唯一，又，其 Dirichlet 能量 $2\pi / \log(R/r)$，故得证。

---

还可以这样证明：假设存在共形映射 $f: \mathrm{ann}(0; r, 1) \to \mathrm{ann}(0; s, 1)$，不妨设将内边界映到内边界，则 $\log |f(z)|$ 与 $\log |z|$ 调和，从而下式调和：

$$u(z) = \log |f(z)| - \frac{\log s}{\log r} \log |z|$$

这在 $z \to 1^-$ 与 $z \to r^+$ 为零，故由最大值原理恒为零。于是有：

$$\operatorname{Re} z \frac{f'(z)}{f(z)} = \frac{\partial}{\partial \log |z|} \log |f(z)| = k$$

故恒有 $f'(z)/f(z) = k/z$，积一圈知 $k$ 等于绕数，故是整数，由单射只能是一。
