+++
title = "域论（二）：Galois 理论"
date = 2026-12-24

[extra]
math = true
tikzcd = true

[taxonomies]
categories = ["数学"]
tags = ["代数学"]
+++

## Galois 理论
### Galois 理论基本定理
称代数扩张 $K/F$ 为 **Galois 扩张**，若它可分且正规。此时定义所有 $K \to K$ 的保持 $F$ 的自同构构成的群为 Galois 群：

$$\mathrm{Gal}(K/F) \coloneqq \mathrm{Aut}_F(K)$$

{% <theorem> %}
对有限 Galois 扩张 $K/F$，有 $\\#\mathrm{Gal}(K/F) = [K : F]$.
{% </theorem> %}

{% <example> %}
$\\#\mathrm{Gal}(\mathbb Q(\sqrt 2, \sqrt 3) / \mathbb Q) = 4$，具体来说它是 $\set{\mathrm{id}, \sigma, \tau, \sigma\tau}$，其中 $\sigma(\sqrt 2) = -\sqrt 2$，$\tau(\sqrt 3) = -\sqrt 3$.
{% </example> %}

从此例子可以发现，若 $H$ 是以同构作用在 $K$ 上的群，则以下 $K^H$ 是子域：

$$K^H \coloneqq \set{x \in K | \sigma(x) = x, \ \sigma \in H}$$

{% <theorem title="Galois 理论"> %}
对有限 Galois 扩张 $K/F$ 及 $G = \mathrm{Gal}(K/F)$，
1. 存在一一对应

$$
\begin{tikzcd}[row sep=tiny]
\set{\text{subgroups } H \leq G} \arrow[r, leftrightarrow] &
\set{\text{intermediate fields } E \text{ of } K/F} \\\\
H \arrow[r, mapsto] & K^H \\\\
\mathrm{Gal}(K/E) & E \arrow[l, mapsto]
\end{tikzcd}
$$

2. 它反包含关系 $H_1 \leq H_2 \iff K^{H_1} \supseteq K^{H_2}$
3. $\\#H = [K : K^H]$，$[G : H] = [K^H : F]$
4. 若 $H \leftrightarrow E$，则 $gHg^{-1} \leftrightarrow g(E)$
5. $H \leq G$ 是正规子群当且仅当 $K^H/F$ 是正规扩张，此时 $\mathrm{Gal}(K^H/F) \cong G/H$
6. 若 $H_1, H_2 \leftrightarrow E_1, E_2$，则 $H_1 \cap H_2 \leftrightarrow E_1E_2$，$\braket{H_1, H_2} \leftrightarrow E_1 \cap E_2$
{% </theorem> %}

这里只证最困难的第一部分。先证 $H = \mathrm{Gal}(K/K^H)$，一方面有 $H \subseteq \mathrm{Gal}(K/K^H)$，只需证 $\\#H \geq \\#\mathrm{Gal}(K/K^H) = [K:K^H]$.

使用本原元定理，设 $K = K^H(\alpha)$，我们考虑 $f(x) = \prod_{h \in H} (x - h(\alpha))$，比较它和极小多项式的次数即可。

再证 $K^{\mathrm{Gal}(K/E)} = E$，则有 $E \subseteq K^{\mathrm{Gal}(K/E)}$，再由 $[K:E] = \\#\mathrm{Gal}(K/E) = [K:K^{\mathrm{Gal}(K/E)}]$ 得证。

{% <note> %}
设 $K/F$ 有限可分扩张，考虑其 Galois 闭包 $L$，则 $K/F$ 的性质可以用对应的 $H \leq G$ 研究。
{% </note> %}

### 分圆域
{% <example> %}
$$
\begin{tikzcd}[column sep=scriptsize, row sep=tiny]
&& \mathbb Q(\sqrt[3]{2}, \zeta_3) \\\\
\mathbb Q(\sqrt[3]{2}) \arrow[urr, dash] \arrow[ddrr, dash] &
\mathbb Q(\sqrt[3]{2} \zeta_3) \arrow[ur, dash] \arrow[ddr, dash] &
\mathbb Q(\sqrt[3]{2} \zeta_3^2) \arrow[u, dash] \arrow[dd, dash] \\\\
&&& \mathbb Q(\zeta_3) \arrow[uul, dash] \arrow[dl, dash] \\\\
&& \mathbb Q
\end{tikzcd}
$$

$$
\begin{tikzcd}[column sep=scriptsize, row sep=tiny]
&& \set{1} \\\\
\braket{(12)} \arrow[urr, dash] \arrow[ddrr, dash] &
\braket{(13)} \arrow[ur, dash] \arrow[ddr, dash] &
\braket{(23)} \arrow[u, dash] \arrow[dd, dash] \\\\
&&& \braket{(123)} \arrow[uul, dash] \arrow[dl, dash] \\\\
&& S_3
\end{tikzcd}
$$

类似地，Galois 群为 $D_8$ 的例子是 $\mathbb Q(\sqrt[4]{2}, \mathrm i)/\mathbb Q$.
{% </example> %}

对于有限域来说，$\mathrm{Gal}(\mathbb F_{q^n}/\mathbb F_q) \cong \Z_n$，其中的生成元是 $a \mapsto a^q$.

{% <theorem> %}
$$\mathrm{Gal}(\mathbb Q(\zeta_n)/\mathbb Q) = \Z_n^\times$$
{% </theorem> %}

$$\Phi_n(x) \coloneqq \prod_{a \in \Z_n^\times} (x - \zeta_n^a) = \frac{x^n - 1}{\prod_{d \mid n,\ d \neq n} \Phi_d(x)}$$

之后证明 $\mathbb Q[x]/(\Phi_n(x)) \cong \mathbb Q(\zeta_n)$；上式来自于如下推导：

$$
\begin{split} x^n - 1
&= \prod_{b \in \Z/n\Z} (x - \zeta_n^b) \\\\
&= \prod_{d \mid n} \prod_{i \in (\Z_{n/d})^\times} (x - \zeta_n^{di}) \\\\
&= \prod_{d \mid n} \prod_{i \in (\Z_{n/d})^\times} (x - \zeta_{n/d}^i) \\\\
&= \prod_{d \mid n} \Phi_{n/d}(x) \\\\
&= \prod_{d \mid n} \Phi_d(x)
\end{split}
$$

现在来证明 $\zeta$ 在 $\mathbb Q$ 上最小多项式就是 $\Phi_n(x)$，设最小多项式 $f(x)$，对 $p \nmid n$，设 $\zeta^p$ 的最小多项式 $g(x)$，则 $f(x) \mid g(x^p)$，故有 $\Z[x]$ 中 $f(x^p) = g(x)h(x)$，我们模 $p$ 约化，在 $\mathbb F_p[x]$ 中有 $\bar g(x) \bar h(x) = \bar f(x^p) = (\bar f(x))^p$，故 $\bar g(x)$ 与 $\bar h(x)$ 有公因式。与此同时 $\bar g(x) \bar h(x) \mid x^n - 1$，而 $(x^n - 1, nx^{n-1}) = (1)$，故 $h(x) = 1$，结论成立。

{% <theorem> %}
对任意有限 Abel 群 $G$，存在有穷 Galois 扩张 $K/\mathbb Q$ 的 Galois 群是 $G$.
{% </theorem> %}

设 $G = (\Z/n_1\Z) \times \cdots \times (\Z/n_r\Z)$，对每个 $n_r$ 使用 Dirichlet 大定理找到一个 $p_i \equiv 1 \pmod{n_i}$，则 $G$ 是 $\Z_{p_1}^\times \times \cdots \times \Z_{p_r}^\times$ 的商群。

设这个商的核是 $H$，我们所求即 $K$：

$$
\begin{tikzcd}
\mathbb Q(\zeta_{p_1 \cdots p_r}) \arrow[dr, dash, "H"] \\\\
&K = \mathbb Q(\zeta_{p_1 \cdots p_r})^H \arrow[dl, dash, "G"'] \\\\
\mathbb Q \arrow[uu, dash]
\arrow[uu, bend left, dash, "\prod_i \Z_{p_i}^\times"]
\end{tikzcd}
$$

Galois 反问题即是否对任意有限群都成立，目前已证明了对有限单群是成立的。

{% <example title="3 次 Galois 扩张"> %}
令 $\zeta = \zeta_7$，则有下图，故 $\theta \coloneqq \zeta + \zeta^{-1}$ 为选取：

$$
\begin{tikzcd}[column sep=small]
\Z_7^\times \arrow[r, phantom, "\cong"] &
\Z_6 \arrow[r, "\phi"] & \Z_3 \\\\
\set{1, -1} \arrow[from=u, phantom, "\supset" sloped] \arrow[r, leftrightarrow] &
\ker \phi = \set{0, 3} \arrow[from=u, phantom, "\supset" sloped]
\end{tikzcd}
$$

$\theta$ 的极小多项式是 $x^3 + x^2 - 2x - 1$.
{% </example> %}

{% <definition title="Abel 扩张"> %}
扩张 $K/F$ 称为 Abel 的，如果 $K/F$ Galois 且 Galois 群交换。
{% </definition> %}

Kronecker–Weber 定理说，所有 $\mathbb Q$ 的有穷 Abel 扩张被包含在某个 $\mathbb Q(\zeta_n)$ 中。例如说，$\sqrt 5$ 是二次扩张，是 Abel 的，可以写成 $e^{2\pi\mathrm i/5} - e^{4\pi\mathrm i/5} - e^{6\pi\mathrm i/5} + e^{8\pi\mathrm i/5}$. 对 $\mathbb Q$ 以外数域的讨论即 Hilbert 第十二问题。

### 域的复合的 Galois 理论
$$
\begin{tikzcd}
&KE \arrow[dl, dash] \arrow[dr, dash] \\\\
K \arrow[dr, dash, dashed] \arrow[ddr, dash] &&
E \arrow[dl, dash, dashed] \arrow[ddl, dash] \\\\
&K \cap E \arrow[d, dash, dashed] \\\\ &F
\end{tikzcd}
$$

观察上图，使用 Galois 理论我们有以下自然的同态是同构：

$$
\begin{aligned}
\Psi: \mathrm{Gal}(KE/E) &\longrightarrow \mathrm{Gal}(K/K \cap E) \\\\
	\sigma &\longmapsto \sigma|_K
\end{aligned}
$$

故而，我们有 $[KE : K \cap E] = [K : K \cap E] \cdot [E : K \cap E]$，但一般来说只有 $\leq$，问题在于只有 $H_1H_2 \subseteq \braket{H_1, H_2}$.

{% <theorem> %}
如果 $K/F$ 与 $E/F$ 是 Galois 的，则 $KE/F$ 与 $K \cap E/F$ 是 Galois 的，且：

$$\mathrm{Gal}(KE/F) = \set{(g_1, g_2) \in \mathrm{Gal}(K/F) \times \mathrm{Gal}(E/F) | g _1| _{K \cap E} = g _2| _{K \cap E}}$$
{% </theorem> %}

证明略。作为其应用，有 $\mathrm{Gal}(\mathbb Q(\sqrt 2, \sqrt 3, \sqrt 5, \sqrt 7)/\mathbb Q) = (\Z/2\Z)^4$.

## 多项式的 Galois 理论
### 背景
对于一、二次方程来说，求根公式较为简单。

Gerolamo Cardano 在 1545 年出版的著作 *Ars Magna* 中第一次给出三次方程的完整通解。考虑换元将原方程化为 $x^3 + px + q = 0$，令 $x = u + v$，此时只需同时满足以下方程组。如此转化成了二次方程。

$$
\begin{cases}
	u^3 + v^3 = -q \cr
	3uv = -p
\end{cases}
$$

此后，其学生 Lodovico Ferrari 提出了四次方程的解法。先换元将原方程化为 $x^4 + px^2 + qx + r = 0$，再化为 $(x^2 + p + u)^2 = (p + 2u) x^2 - qx + (p^2 - r + u^2 + 2pu)$，辅助变量 $u$ 使得右边为完全平方式。$\Delta = 0$ 是一个三次方程。

之后 Niels Abel 严格证明了五次方程不存在通用根式解，Évariste Galois 彻底解决了任意次方程的可解性问题。

### 循环扩张
定义一个扩张 $K/F$ 是**循环扩张**，若 $K/F$ 是 Galois 扩张，且 Galois 群是循环群。如果 $\operatorname{char} F \nmid n$ 且 $F$ 包含所有 $n$ 次单位根，则对 $a \in F^\times$，有 $K = F(\sqrt[n]{a}) = F/(x^n - a)$ 是循环扩张。

{% <theorem title="Kummer 理论"> %}
如果 $\operatorname{char} F \nmid n$ 且 $F$ 包含所有 $n$ 次单位根，则任给循环扩张 $K/F$，它都形如 $F(\sqrt[n]{a})$.
{% </theorem> %}

设 $\mathrm{Gal}(K/F) = \braket{\sigma}$，则 $1, \sigma, \dots, \sigma^{n-1}: K \to K$ 是线性无关的。因为若线性相关，设最小的线性关系 $a_1\sigma_1 + \cdots + a_r\sigma_r = 0$，有：

$$a_1\sigma_1(x) + \cdots + a_r\sigma_r(x) = 0 \tag{1}$$

取 $\sigma_1(x_0) \neq \sigma_2(x_0)$，则有下式，考虑 $\sigma_1(x_0)(1) - (2)$ 得到更小线性关系：

$$a_1\sigma_1(x_0)\sigma_1(x) + \cdots + a_r\sigma_r(x_0)\sigma_r(x) = 0 \tag{2}$$

故存在 $\alpha \in K$ 使得下式成立，称为 Lagrange 预解式：

$$b \coloneqq \alpha + \xi_n\sigma(\alpha) + \cdots + \xi_n^{n-1}\sigma^{n-1}(\alpha) \neq 0$$

于是 $\sigma(b) = \xi_n^{-1} b$，从而 $\sigma(b^n) = b^n$，故 $b^n \in F$，得证。

### 根式可解性
对域 $F$ 与可分的多项式 $f(x) \in F[x]$，定义 $f$ 的 Galois 群是指 $f(x)$ 的分裂域的 Galois 群。为了方便起见，这里只考虑特征零的域。

{% <definition title="根式可解性"> %}
$F$ 上的代数元 $\alpha$ 称为根式可解的，如果 $\alpha \in K$，其中 $K/F$ 有穷且形如：

$$F = K_0 \subset \cdots \subset K_s = K, \quad K_{i+1} = K_i(\sqrt[n_i]{a_i}) \tag{*}$$
{% </definition> %}

这个定义就对应着 $\alpha$ 能够被写成根号嵌套的形式。又，此时 $\alpha$ 被包含在某个 Galois 扩张 $L/F$ 中，因为可以取 $L$ 是 $K/F$ 的 Galois 闭包，对 $\sigma \in \mathrm{Gal}(L/F)$，有 $\sigma(K_0) \subset \cdots \subset(K_s)$ 也满足 $(\ast)$；两个满足 $(\ast)$ 的扩张的复合也满足 $(\ast)$，故 $L$ 作为所有 $\sigma(K)$ 的复合满足条件。

{% <theorem> %}
一个（不可约）多项式 $f(x)$ 根式可解当且仅当它的 Galois 群是可解群。
{% </theorem> %}

“$\Longrightarrow$”是因为可以取出 $L/F$ Galois 扩张，设 $L = K_r$，$F' = F(\xi_{n_1}, \dots, \xi_{n_r})$，有：

$$
\begin{tikzcd}[row sep=small]
& F'L \arrow[dl, dash] \arrow[d, dash] \\\\
K_r = L \arrow[d, dash] & \vdots \arrow[d, dash] \\\\
\vdots \arrow[d, dash] & F'K_1 \arrow[d, dash] \arrow[dl, dash] \\\\
K_1 \arrow[d, dash] & F' \arrow[dl, dash] \\\\
K_0 = F
\end{tikzcd}
\begin{tikzcd}[row sep=small]
& F'L \arrow[d, dash] \arrow[dd, "H_1", dash, bend left] \\\\
& \vdots \arrow[d, dash] \\\\
& F'K_1 \arrow[d, dash] \\\\
& F' \arrow[dl, dash] \arrow[uuu, "H_0", dash, bend left] \\\\
K_0 = F \arrow[uuuur, "G", dash, bend left]
\end{tikzcd}
$$

“$\Longleftarrow$”部分即反过来进行，并使用 Kummer 理论。证明略去。

### 计算 Galois 群
设 $f(x) \in F[x]$ 分裂域 $K$，有不同的根 $\set{\alpha_1, \dots, \alpha_n}$，则有 $\mathrm{Gal}(K/F) \leq S_n$，但具体计算没有什么较好的通用方法（数论课程可能提供一些方法）。

实际上，如果考虑 $F(x_1, \dots, x_n)$，设对称多项式 $t_1 = x_1 + \cdots + x_n$，$t_2 = \sum_{i < j} x_ix_j$，$t_n = x_1 \cdots x_n$，则有 $F(x_1, \dots, x_n) / F(t_1, \dots, t_n)$ 的 Galois 群就是 $S_n$.

{% <note> %}
存在 Hilbert 不可约定理：设 $P(y, t_1, \dots, t_n) \in \mathbb Q(t_1, \dots, t_n)[y]$ 不可约，则存在无穷多个 $n$-元组，使得 $P(y, a_1, \dots, a_n)$ 不可约。
{% </note> %}

其推论是，存在无穷多 $n$ 次多项式 $f(x) \in \mathbb Q[x]$，使得 Galois 群是 $S_n$，此外 Selmer 与 Nart-Vila 指出 $x^n - x - 1$ 就是满足 Galois 群是 $S_n$ 的例子。回忆 $A_5$ 是单群，$S_5$ 不可解，故有 Abel-Ruffini 定理：五次方程不存在通用根式解。

{% <note> %}
对首一多项式 $f \in F[x]$，可以定义其判别式 $\mathrm{disc}(f)$ 是：

$$\Delta \coloneqq \prod_{i < j} (\alpha_i - \alpha_j)^2$$

在三次时它是 $-4p^3 - 27q^2$；易见它为零即有重根。如果 $\Delta = D^2$，其中 $D \in F$，则 Galois 群中没有奇置换，也就是说是 $A_n$ 的子群。
{% </note> %}

{% <note> %}
存在 Dedekind 定理：若 $f(x) \in \Z[x]$ 首一不可约，其 Galois 群 $G \leq S_n$，取素数 $p$，若可在 $\mathbb F_p[x]$ 中分解 $\bar f(x) = f_1(x) \cdots f_r(x)$ 且没有重根，设 $\deg f_i = d_i$，则 $G$ 中存在一个元素的不相交循环分解长度 $(d_1, \dots, d_r)$.
{% </note> %}

这给出了 $\bmod p$ 约化技巧，如考虑多项式 $x^4 + 3x^2 - 3x - 2$，在 $\mathbb{F}_3[x]$ 下有 $\bar{f} = x^4 - 2 = (x^2 + x + 2)(x^2 + 2x + 2)$，故 Galois 群含 $(2)(2)$ 型置换，即有阶为 $2$ 的元素；在 $\mathbb{F}_2[x]$ 下 $\bar{f} = x (x^3 + x + 1)$，故有阶为 $3$ 的元素；在 $\mathbb{F}_7[x]$ 下 $\bar{f}$ 在 $\mathbb{F}_7$ 上不可约，故有阶为 $4$ 的元素，故 Galois 群是 $S_4$.
