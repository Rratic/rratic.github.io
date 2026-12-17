+++
title = "单复变（四）：解析延拓与共形映射"
date = 2026-12-17

[extra]
math = true

[taxonomies]
categories = ["数学"]
tags = ["分析学"]
+++

## 解析延拓
我们考虑**解析延拓**，即对区域 $D$ 上的解析函数 $f$，将它延拓到某个区域 $\Omega \supset D$ 上。

### 沿着道路的延拓
为了方便表述，定义解析元素 $(f, D)$ 是区域 $D$ 与解析函数 $f: D \to \Complex$ 构成的对。用 $[f]_a$ 表示 $f$ 在 $a$ 处的[芽](@/posts/sheaf_theory_1.md)，对于 $(f, D), (g, B)$，$[f]_a = [g]_a$ 即存在 $a$ 的一个邻域，其中 $f, g$ 恒等。

{% <definition title="沿着道路的解析延拓"> %}
路径 $\gamma: [0, 1] \to \Complex$，若对每一 $t \in [0, 1]$ 有解析元素 $(f_t, D_t)$ 满足 $\gamma(t) \in D_t$，且对任意 $t$ 存在 $\delta > 0$ 使得 $|s - t| < \delta$ 时 $\gamma(s) \in D_t$ 且 $[f _s] _{\gamma(s)} = [f _t] _{\gamma(s)}$，则称 $f_1$ 是 $f_0$ 沿着 $\gamma$ 的解析延拓。
{% </definition> %}

易见，若 $\gamma$ 是 $a$ 到 $b$ 的道路，$f_0$ 与 $g_0$ 在 $a$ 某个邻域恒等，则其沿着 $\gamma$ 解析延拓得到的 $f_1$ 与 $g_1$ 在 $b$ 某个邻域恒等。

{% <theorem title="单值化定理"> %}
设解析元素 $(f, D)$，区域 $G \supset D$，若 $f$ 以 $D$ 中点为起点沿着任意 $G$ 中路径存在解析延拓，则对以 $a \in D, b \in G$ 为端点定端同伦的 $\gamma_1, \gamma_2$，$f$ 分别沿两条路径解析延拓的结果在 $b$ 的芽相同。
{% </theorem> %}

设 $f_0$ 沿着 $\gamma$ 延拓，$R(t)$ 是 $f_t$ 在 $\gamma(t)$ 处幂级数展开的收敛半径，则 $R(t)$ 要么恒为无穷，要么作为 $[0, 1] \to (0, +\infty)$ 函数是连续的。一方面如果在某一点 $R(t) = \infty$，则 $f_t$ 可延拓成整函数，得证；另一方面讨论收敛圆即可得连续。

对沿从 $a$ 到 $b$ 道路的解析延拓 $(f_t, D_t)$，存在 $\varepsilon > 0$ 使得对从 $a$ 到 $b$、满足 $|\gamma(t) - \sigma(t)| < \varepsilon$ 的道路 $\sigma$，沿 $\sigma$ 的解析延拓 $(g_t, B_t)$ 有 $[f_1] _b = [g_1] _b$. 不妨设 $D_t$ 是半径 $R(t)$ 的圆，取 $\varepsilon < \inf R(t) / 2$，令 $T = \set{t \in [0, 1] | f_t(z) = g_t(z), z \in B_t \cap D_t}$，则有 $t$ 既开又闭且非空。

对原命题，将同伦写出，讨论易完成证明。其推论是，这个条件下若 $G$ 是单连通区域则可以延拓到 $G$.

### 反射原理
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

易见单叶解析函数把单连通区域映到单连通区域。我们这里再说明一下解析同胚是双全纯映射，这是因为，设 $f$ 的逆是 $g$，由于 $f'(z) \neq 0$，有 $g$ 连续并且我们可以作：

$$
\begin{split} g'(w_0)
&= \lim_{w \to w_0} \frac{g(w) - g(w_0)}{w - w_0} \\\\
&= \lim_{z \to z_0} \frac{z - z_0}{f(z) - f(z_0)} \\\\
&= \frac 1 {f'(z_0)}
\end{split}
$$

### 函数空间
我们首先要考虑的是 $C(G, X)$，其中 $G$ 是 $\Complex$ 的区域，$(X, d)$ 是完备度量空间。

{% <theorem title="引理"> %}
存在一族紧集 $\\{K_i\\}$，使得：
1. $\bigcup_{i=1}^\infty K_i = G$
2. $K_n \subseteq \operatorname{int} K_{n+1}$
3. 若 $K \subseteq G$ 紧，则 $K$ 在某个 $K_n$ 中
4. $\hat \Complex \setminus K_n$ 每个连通分支都包含 $\hat \Complex \setminus G$ 某个连通分支
{% </theorem> %}

我们取下式即可，验证略去。

$$K_n = \set{z | |z| \leq n} \cap \set{z | d(z, C\setminus G) \geq \frac 1 n}$$

{% <theorem title="$C(G, X)$ 空间"> %}
如下度量使得 $(C(G, X), \rho)$ 是完备度量空间，其拓扑与 $K_n$ 选取无关。

$$\rho_n(f, g) = \sup \set{d(f(z), g(z)) | z \in K_n}$$

$$\rho(f, g) = \sum_{n=1}^{+\infty} \left(\frac 1 2\right)^n \frac{\rho_n(f, g)}{1 + \rho_n(f, g)}$$
{% </theorem> %}

这个度量的含义是，对 $\varepsilon > 0$，存在 $\delta > 0$ 与 $G$ 的紧子集 $K$，使得 $\sup \set{d(f(z), g(z)) | z \in K} < \delta$ 可推出 $\rho(f, g) < \varepsilon$，反之亦然。故序列 $\\{f_n\\}$ 收敛到 $f$ 当且仅当其内闭一致收敛。

{% <definition title="正规"> %}
定义 $\mathscr F \subseteq C(G, X)$ 正规，如果对其中每个序列 $\\{f_n\\}$，存在子列收敛到某个 $f \in C(G, X)$.
{% </definition> %}

易见 $\mathscr F$ 正规当且仅当它的闭包是紧的。

{% <definition title="等度连续"> %}
定义 $\mathscr F \subseteq C(G, X)$ 在点 $z$ 处等度连续，若对任意 $\varepsilon > 0$ 存在 $\delta > 0$ 使得对任意 $|z - z'| < \delta$ 及 $f \in \mathscr F$，有 $|f(z) - f(z')| < \varepsilon$. 在 $E \subseteq G$ 上等度连续即在 $E$ 中取点 $z, z'$ 对应结论。
{% </definition> %}

易见，若 $\mathscr F$ 在每点等度连续，则它在所有紧子集上等度连续。

{% <theorem title="Arzola-Ascoli 定理"> %}
$\mathscr F \subseteq C(G, X)$ 正规当且仅当对任意 $z \in G$，$\set{f(z) | f \in \mathscr F}$ 在 $X$ 中有紧闭包，且在每一点等度连续。
{% </theorem> %}

证明略。

### 解析函数空间
现在我们特别考虑解析函数。令人欣喜的是我们有：

{% <theorem> %}
$\\{f_n\\}$ 是解析函数，在 $C(G, \Complex)$ 中收敛到 $f$，则 $f$ 也解析，且 $f_n^{(k)} \to f^{(k)}$.
{% </theorem> %}

使用 Morera 定理可知 $f$ 解析。对下式使用 Cauchy 估计即有 $f_n^{(k)}$ 的收敛结果：

$$f_n^{(k)}(z) - f^{(k)}(z) = \frac{k!}{2\pi\mathrm i} \int_\gamma \frac{f_n(w) - f(w)}{(w - z)^{k+1}} \mathrm dz$$

如果我们记区域 $G$ 上解析函数构成的空间为 $H(G)$，沿用 $C(G, \Complex)$ 的度量，则它也是完备的。

{% <theorem title="Hurwitz 定理"> %}
设 $H(G)$ 中 $\{f_n\} \to f$，设 $f$ 不恒为零，某个闭圆盘 $\overline{B(a, R)} \subset G$，$f$ 在其边界非零，则存在 $N$，对 $n > N$，$f$ 与 $f_n$ 在圆盘内部零点数相等。
{% </theorem> %}

设 $\delta = \inf \set{\vert f(z) \vert | \vert z - a \vert = R} > 0$，则存在 $N$ 使得对应 $f_n$ 在边界上绝对值大于 $\delta/2$，从而 $|f(z) - f_n(z)| \leq |f(z)| + |f_n(z)|$，使用 Rouché 定理得证。

其推论是，如果 $f_n$ 在 $G$ 上从不消没，则 $f$ 恒为零或者从不消没。

{% <definition title="局部有界"> %}
集合 $\mathscr F \subseteq H(G)$ 称为局部有界的，如果对每个点 $a$ 存在常数 $M$ 与 $r > 0$，对 $f \in \mathscr F$ 与 $|z - a| < r$ 有 $|f(z)| \leq M$.
{% </definition> %}

{% <theorem title="Montel 定理"> %}
设 $H(G)$ 中函数族 $\mathscr F$ 是正规的当且仅当它是局部有界的。
{% </theorem> %}

正规推局部有界反证易得；局部有界推正规使用 Arzola-Ascoli 定理。

### Riemann 映射定理
{% <theorem> %}
设 $G$ 是单连通区域且不是全平面，则存在解析同胚 $f: G \to \mathrm{ann}(0; 1)$，且在差一个 Möbius 变换意义下唯一。
{% </theorem> %}

唯一性易见。对于存在性，设 $\mathscr F$ 是满足 $f(a) = 0$ 且 $f'(a) \in \R^+$ 且单且 $|f(z)| < 1$ 的函数构成的集合，易见它非空，故由 Montel 定理知正规。取前述一列含 $a$ 的紧集使得 $\bigcup_{n=1}^\infty K_n = G$，则 $\\{f(K_n)\\}$ 是一列单位圆盘的紧子集。

我们将要考虑 $f'(a)$ 最大的函数。本定理唯一用到的单连通区域的性质是恒不为零的函数有平方根。

通过琐碎的分析知 $\bar{\mathscr F} = \mathscr F \cup \set{\mathbf 0}$，接着考虑连续函数 $\Phi(f) = f'(a)$，由于 $\bar{\mathscr F}$ 是紧的，可以找到这样的 $f$ 且在 $\mathscr F$ 中。

假设它取不到 $w \in \mathrm{ann}(0; 1)$，则由单连通，存在：

$$h^2(z) = \frac{f(z) - w}{1 - \bar w f(z)}$$

那么有满足 $g(a) = 0$，$|g(z)| < 1$ 且单的解析函数：

$$g(z) = \frac{|h'(a)|}{h'(a)} \frac{h(z) - h(a)}{1 - \overline{h(a)} h(z)}$$

$$
\begin{split} g'(a)
&= \frac{|h'(a)|}{1 - |h(a)|^2} \\\\
&= f'(a) \left(\frac{1 + |w|}{2\sqrt{|w|}}\right) \\\\
&> f'(a)
\end{split}
$$

这与 $f$ 的选取矛盾，故 $f$ 取遍整个单位圆盘。

### 解析同胚的构造
{% <question> %}
找到一个共形映射 $f: \mathrm{ann}(0; 1) \cap \set{\operatorname{Re} z > 0} \to \mathrm{ann}(0; 1)$.
{% </question> %}

最终会将边界映到边界。考虑使用 Möbius 变换，因为它保持圆（含无穷大圆）。希望将 $\mathrm i$ 与 $-\mathrm i$ 映到 $0, \infty$，考虑 $(z - \mathrm i) / (z + \mathrm i)$，这会映到第三象限的四分之一平面，然后就很好处理了。

{% <question> %}
找到一个保角映射 $f: \mathrm{ann}(0; 0, 1) \to \mathrm{ann}(0; 1)$.
{% </question> %}

如果没有 $f'$ 处处非零的要求，取分式线性变换 $(2z + 1) / (z + 2)$ 将 $0$ 处的洞移到 $1/2$，然后平方即可。

对于本题可以采用的构造是：

$$f(z) = \frac{2z + 1}{z + 2} \exp \left(-\frac{3(1 + z)}{4(1 - z)}\right)$$

只有它的满射性非平凡。看成 $\Complex \setminus \set{1, -2}$ 的函数，则 $z = 1$ 是本性奇点，且函数在 $1$ 的充分小去心邻域非零，故由 Picard 大定理，每个非零复数都在任意这样的邻域内被取到无穷多次。且 $|f(z)| < 1$ 当且仅当 $|z| < 1$，故得证。

{% <note title="Schwarz–Christoffel 公式"> %}
设 $f$ 是上半平面到多边形内部的共形映射，其中多边形各顶点 $w_1, \dots, w_n$，对应内角 $\beta_i$，且顶点的原像是有限实数 $x_1 < \cdots < x_n$，则 $f$ 必形如：

$$f(z) = C \int_{z_0}^z \prod_{i=1}^n (w - x_i)^{\beta_i/\pi - 1} \mathrm dw + C_1$$
{% </note> %}

例如对于正方形，取 $-1, 0, 1, \infty$，有：

$$f(z) = \mathrm i \int_0^z \frac{\mathrm dz}{\sqrt{w(w - 1)(w + 1)}}$$
