+++
title = "单复变（四）：解析延拓；共形映射"
draft = true

[extra]
math = true

[taxonomies]
categories = ["知识"]
tags = ["数学", "分析学"]
+++

## 解析延拓
我们考虑**解析延拓**，即对区域 $D$ 上的解析函数 $f$，将它延拓到某个区域 $\Omega \supset D$ 上。

对区域 $\Omega$，记 $\Omega_+ = \Omega \cap \set{z | \operatorname{Im} z > 0}$，$\Omega_0, \Omega_-$ 同理，$\Omega^\ast = \set{\bar z | z \in \Omega}$；记 $\Omega_D$ 是 $\Omega \cap D$，

{% <theorem title="Schwarz 反射原理"> %}
设区域 $\Omega = \Omega^\ast$，$f: \Omega_+ \cup \Omega_0 \to \Complex$ 连续，且在 $\Omega_+$ 解析，若 $f(\Omega_0) \subseteq \R$，则 $f$ 可被延拓至 $\Omega$.
{% </theorem> %}

令 $z \in \Omega_-$ 时 $F(z) = \overline{f(\bar z)}$，易见 $F$ 在 $\Omega_-$ 解析，在任一点 $x \in \Omega_0$ 连续。然后使用 Morera 定理即可。

{% <theorem> %}
设 $D = B(a, r)$，$D' = B(b, R)$，区域 $\Omega = \Omega_D^\ast$，设 $f: \Omega_D \cup \Omega_{\partial D} \to \Complex$ 连续，在 $\Omega_D$ 解析，且 $f(\Omega_{\partial D}) \subseteq \partial D'$，若 $b \notin f(\Omega_D)$，则 $f$ 可解析延拓到 $\Omega$，否则可亚纯延拓到 $\Omega$.
{% </theorem> %}

## 共形映射
我们的目标是 Riemann 映射定理，即在共形映射的意义下，$\bar \Complex$ 中单连通区域只有单位圆盘、复平面、扩充复平面三种等价类。

易见单叶解析函数把单连通区域映到单连通区域。

{% <question> %}
找到一个保角映射 $f: \mathrm{ann}(0; 0, 1) \to B(0; 1)$.
{% </question> %}

如果没有 $f'$ 处处非零的条件，取 $((2z + 1) / (z + 2))^2$ 即可。其中分式线性变换 $(2z + 1) / (z + 2)$ 将零点处的洞移到了 $1/2$.

对于本题可以采用的构造是：

$$f(z) = \frac{2z + 1}{z + 2} \exp \left(-\frac{3(1 + z)}{4(1 - z)}\right)$$

只有它的满射性非平凡。看成 $\Complex \setminus \set{1, -2}$ 的函数，则 $z = 1$ 是本性奇点，且函数在 $1$ 的充分小去心邻域非零，故由 Picard 大定理，每个非零复数都在任意这样的邻域内被取到无穷多次。且 $|f(z)| < 1$ 当且仅当 $|z| < 1$，故得证。

### 函数空间
{% <theorem title="引理"> %}
对 $\Complex$ 的区域 $G$，存在一族紧集 $\\{K_i\\}$，使得
1. $\bigcup_{i=1}^\infty K_i = G$
2. $K_n \subseteq \operatorname{int} K_{n+1}$
3. 若 $K \subseteq G$ 紧，则 $K$ 在某个 $K_n$ 中
4. $\hat \Complex \setminus K_n$ 每个连通分支都包含 $\hat \Complex \setminus G$ 某个连通分支
{% </theorem> %}

我们取下式即可，验证略去。

$$K_n = \set{z | |z| \leq n} \cap \set{z | d(z, C\setminus G) \geq \frac 1 n}$$

{% <definition> %}
对于 $f, g: G \to X$ 连续，$(X, d)$ 是完备度量空间，定义：

$$\rho_n(f, g) = \sup \set{d(f(z), g(z)) | z \in K_n}$$

$$\rho(f, g) = \sum_{n=1}^{+\infty} \left(\frac 1 z\right)^n \frac{\rho_n(f, g)}{\rho_n(f, g) + 1}$$
{% </definition> %}

这使得 $(C(G, X), \rho)$ 是完备度量空间，其拓扑与 $K_n$ 选取无关。

使用实分析知，一个序列 $\\{f_n\\}$ 收敛到 $f$ 当且仅当内闭一致收敛。定义 $C(G, X)$ 中集合 $\mathcal F$ 正规，如果对其中每个序列 $\\{f_n\\}$，存在子列内闭一致收敛，这当且仅当它预紧。

仿照[数分](@/posts/analysis_2_final.md)定义 $C(G, X)$ 中集合 $\mathcal F$ 在点 $z_0$ 处等度连续、定义在 $G$ 上等度连续。

由 Lebesgue 覆盖定理，在某点等度连续则在所有紧子集等度连续

Arzola-Ascoli 定理

### 杂项
{% <note title="Schwarz–Christoffel 公式"> %}
设 $f$ 是上半平面到多边形内部的共形映射，其中多边形各顶点 $w_1, \dots, w_n$，对应内角 $\beta_i$，且顶点的原像是有限实数 $x_1 < \cdots < x_n$，则 $f$ 必形如：

$$f(z) = C \int_{z_0}^z \prod_{i=1}^n (w - x_i)^{\beta_i/\pi - 1} \mathrm dw + C_1$$
{% </note> %}

例如对于正方形，取 $-1, 0, 1, \infty$，有：

$$f(z) = \mathrm i \int_0^z \frac{\mathrm dz}{\sqrt{w(w - 1)(w + 1)}}$$
