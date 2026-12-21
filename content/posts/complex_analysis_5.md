+++
title = "单复变（五）：调和函数与 Dirichlet 问题"
date = 2026-12-21

[extra]
math = true

[taxonomies]
categories = ["数学"]
tags = ["分析学"]
+++

Dirichlet 问题研究的是，已知边界上的值，找到区域内部的[调和函数](@/posts/complex_analysis_1.md)的问题。容易想见这个问题在物理上的动机。

<!-- more -->

{% <theorem> %}
若 $u: G \to \R$ 是调和函数，则它是实光滑的。
{% </theorem> %}

在任一点处，取小邻域，这个邻域单连通，可以在其中找调和共轭，对应的 $f = u + \mathrm iv$ 解析，故无穷次可导，故 $u$ 无穷次可导。

同理，如果 $G$ 包含某个闭圆盘 $\bar B(a; r)$，则有实版本的平均值定理：

$$u(a) = \frac 1 {2\pi} \int_0^{2\pi} u(a + re^{\mathrm i\theta}) \mathrm d\theta$$

我们称满足这个性质的 $u: G \to \R$ 满足 Mean Value Property (MVP) 条件。

{% <theorem title="最大性原理Ⅰ"> %}
若 $u: G \to \R$ 连续，满足 MVP，若 $a \in G$ 使得恒有 $u(a) \geq u(z)$，则 $u$ 是常值。
{% </theorem> %}

令 $A = \set{z \in G | u(z) = u(a)}$，由连续性，$A$ 在 $G$ 中闭。设 $z_0 \in A$ 及 $\bar B(z_0; r) \subseteq G$，若其中存在 $u(b) \neq u(a)$ 则 $u(b) < u(a)$，由连续性这使得其中非 $z_0$ 点均有 $u(b) < u(a)$，而这与 MVP 矛盾。故 $\bar B(z_0; r) \subseteq A$，$A$ 开。由 $G$ 连续性 $A = G$，原命题成立。

{% <theorem title="最大性原理Ⅱ"> %}
设 $u, v: G \to \R$ 有界连续，满足 MVP，如果对 $G$ 在 $\bar \Complex$ 边界的每一点 $a$ 都有下式成立，则恒有 $u < v$ 或恒有 $u = v$：

$$\limsup_{z \to a} u(z) \leq \liminf_{z \to a} v(z)$$
{% </theorem> %}

我们有下式。不妨 $v(z) = 0$，使用最大性原理Ⅰ即可：

$$\limsup_{z \to a} [u(z) - v(z)] \leq 0$$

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

{% <theorem> %}
单位圆盘 $D$，连续函数 $f: \partial D \to \R$，存在唯一的连续函数 $u: \bar D \to \R$，满足在 $\partial D$ 上 $u(z) = f(z)$，而在 $D$ 内 $u$ 调和。
{% </theorem> %}

考虑下式，分析知满足条件。唯一性是因为，若 $v$ 也满足，则 $u - v$ 在边界上为零，故恒为零。

$$
\begin{split} u(re^{\mathrm i\theta})
&= \frac 1 {2\pi} \int_{-\pi}^\pi \mathrm{Re}\left[\frac{1 + re^{\mathrm i(\theta - t)}}{1 - re^{\mathrm i(\theta - t)}}\right] f(e^{\mathrm it}) \mathrm dt \\\\
&= \mathrm{Re}\left(\frac 1 {2\pi} \int_{-\pi}^\pi f(e^{\mathrm it}) \left[\frac{e^{\mathrm it} + z}{e^{\mathrm it} - z}\right] \mathrm dt\right)
\end{split}
$$

{% <theorem> %}
设 $u: G \to \R$ 连续，满足 MVP，则 $u$ 调和。
{% </theorem> %}

{% <theorem title="Harnack 不等式"> %}
设 $u: \bar B(a; R) \to \R$ 连续，在 $B(a; R)$ 调和，$u \geq 0$，则对 $0 \leq r < R$ 与 $\theta$ 有：

$$\frac{R - r}{R + r} u(a) \leq u(a + re^{\mathrm i\theta}) \leq \frac{R + r}{R - r} u(a)$$
{% </theorem> %}

定义 $\mathrm{Har}(G)$ 是 [$C(G, \Complex)$](@/posts/complex_analysis_4.md) 的那些调和函数构成的空间。

{% <theorem title="Harnack 定理"> %}
度量空间 $\mathrm{Har}(G)$ 是完备的；对 $\mathrm{Har}(G)$ 的序列 $u_1 \leq u_2 \leq \cdots$，则要么 $u_n$ 在 $G$ 的紧子集上一致收敛到 $\infty$，要么收敛到一个调和函数。
{% </theorem> %}

{% <definition> %}
对 $\varphi: G \to \R$ 连续函数，称 $\varphi$ 是下调和/上调和函数，若对 $\bar B(a; r) \subseteq G$，

$$\varphi(a) \leq/\geq \frac 1 {2\pi} \int_0^{2\pi} \varphi(a + re^{\mathrm i\theta}) \mathrm d\theta$$
{% </definition> %}

类似前面证明可以得到最大性原理Ⅲ、Ⅳ，反过来也同理。

{% <definition title="Dirichlet 区域"> %}
区域 $G$ 称为 Dirichlet 区域，如果对每个连续函数 $f: \partial_\infty G \to \R$，使得存在连续函数 $u: \bar G \to \R$，在边界上与 $f$ 恒等，在内部调和。
{% </definition> %}

$G$ 在 $a$ 处的“屏障函数”定义为一族函数 $\set{\psi_r | r > 0}$，其中：
1. $\psi$ 在 $G \cap B(a; r)$ 上上调和，且 $0 \leq \psi_r(z) \leq 1$
2. $\lim_{z \to a} \psi_r(z) = 0$
3. 对 $G$ 中 $|w - a| = r$，$\lim_{z \to w} \psi_r(z) = 1$

这刻画的是边界点的正则性，我们有：区域 $G$ 是 Dirichlet 区域当且仅当在 $\partial_\infty G$ 每一点存在“屏障函数”。

{% <theorem> %}
$G$ 为 $\Complex$ 中区域，$a \in \partial_\infty G$ 满足 $\bar \Complex - G$ 中含有 $a$ 的分支不是单点 $\set{a}$，则 $G$ 在 $a$ 处有“屏障函数”。
{% </theorem> %}

其推论是，单连通区域是 Dirichlet 区域。
