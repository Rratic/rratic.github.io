+++
title = "域论（一）：正规扩张与可分扩张"
date = 2026-12-10

[extra]
math = true
tikzcd = true

[taxonomies]
categories = ["数学"]
tags = ["代数学"]
+++

## 基本概念
### 特征
域 $F$ 的**特征** $\operatorname{char} F$ 是使得 $n \cdot 1 = 0$ 成立的最小正整数 $n$，如果不存在，则称特征是 $0$. 对于前一情形来说，易见特征一定是素数，有子域 $\mathbb F_p$；对于后一情形，有子域 $\mathbb{Q}$.

不那么平凡但重要的例子如下：

{% <example title="p-进数域"> %}
对 $q = p^n a / b$，其中 $a, b$ 与 $p$ 互素，定义 $p$-进绝对值 $|q|_p = p^{-n}$. $\mathbb{Q}$ 由 $p$-进绝对值完备化为 $\mathbb{Q}_p$，它是特征零的。
{% </example> %}

{% <example title="形式 Laurent 级数域"> %}
对域 $F$，形式 Laurent 级数域 $F(\\!(x)\\!)$ 是全体 $\sum_{n=k}^\infty a_nx^n, k \in \Z, a_n \in F$ 构成的域。其特征与 $F$ 相同。
{% </example> %}

### 域扩张
对域 $E$，子域 $F\subseteq E$，称前者是后者的扩域，$E/F$ 是**域扩张**。对 $F \subseteq E \subseteq K$，常将它画成：

$$
\begin{tikzcd}
K \arrow[d, dash] \\\\ E \arrow[d, dash] \\\\ F
\end{tikzcd}
$$

对 $E/F$，有 $E$ 是 $F$ 上的线性空间，记域扩张的次数 $[E:F] = \dim_F E$ 为维数（允许 $\infty$）。通过取一组基 $\alpha_i\beta_j$ 可以说明 $[E:F] = [E:K][K:F]$.

$$
\begin{tikzcd}
\mathbb Q(\sqrt[6]{2}) \arrow[d, dash] \arrow[d, dash, bend left, "? = 3"] \arrow[dd, dash, bend right=45, "6"'] \\\\
\mathbb Q(\sqrt{2}) \arrow[d, dash] \arrow[d, dash, bend left, "2"] \\\\
\mathbb Q
\end{tikzcd}
$$

考虑域扩张的构造。容易想见对域同态 $\phi: F \to E$ 单，有 $E$ 是 $\phi(F)$ 的扩张。对 $p(x) \in F[x]$ 是 $n$ 次不可约多项式，$(p(x))$ 是 $F[x]$ 的素理想，从而是极大理想，故 $K \coloneqq F[x]/(p(x))$ 是域，给出 $F$ 的扩张，如果让 $\theta \coloneqq x \bmod (p(x))$，那么：

$$K = \set{a_0 + a_1 \theta + \cdots + a_{n-1} \theta^{n-1} | a_0, \dots, a_{n-1} \in F}$$

对于 $K/F$，若 $K = F(\alpha)$，称这是单扩张。若 $K = F(\alpha_1, \dots, \alpha_n)$，称为**有限生成扩张**。对于 $\alpha$ 有两种情况，若 $1, \alpha, \alpha^2, \cdots$ 线性无关，称 $\alpha$ 是 $F$ 上的超越元，反之称为代数元，存在 $\alpha$ 关于 $F$ 的极小多项式。

我们说 $K/F$ 是**代数扩张**，如果所有的 $\alpha \in K$ 都是代数元。定义 $F$ 在 $K$ 中的代数闭包是：

$$\bar F = \set{\alpha \in K | \alpha \text{ is algebraic over } F}$$

{% <theorem> %}
对 $K/E/F$ 有 $[E(\alpha):E] \leq [F(\alpha):F]$.
{% </theorem> %}

在 $E[x]$ 中，有 $m_{\alpha, E}(x) \mid m_{\alpha, F}(x)$，故 $\deg m_{\alpha, E} \leq \deg m_{\alpha, F}$，得证。

{% <theorem> %}
对 $K/F$，若中间域 $K_1, K_2$ 是 $F$ 的有穷扩张，则 $[K_1K_2:F] \leq [K_1:F] \cdot [K_2:F]$，其中复合 $K_1K_2$ 定义为包含它们的最小域。
{% </theorem> %}

设 $K_1 = F(\alpha_1, \dots, \alpha_n)$，恒有 $K_2(\alpha_1, \dots, \alpha_{k-1})(\alpha_k)/F(\alpha_1, \dots, \alpha_{k-1})(\alpha_k)$，对相邻两式用上一定理然后乘起来即可。

{% <theorem> %}
$K/F$ 是有穷扩张当且仅当它是有限生成扩张且是代数扩张。
{% </theorem> %}

左推右平凡。对于右推左，考虑 $F(\alpha_1, \dots, \alpha_n) = F(\alpha_1) \cdots F(\alpha_n)$ 即可。

其推论是对于有穷扩张，$[F(\alpha):F] \mid [K:F]$，故对素数次扩张，不在 $F$ 中的 $\alpha$ 必使得 $K = F(\alpha)$.

{% <theorem> %}
$L/K, K/F$ 是代数扩张，则 $L/F$ 是代数扩张。
{% </theorem> %}

对 $\alpha \in L$，设 $m_{\alpha, K}(x) = x^n + a_{n-1}x^{n-1} + \cdots + a_0$，而 $F(a_0, \dots, a_{n-1})(\alpha)/F$ 是有穷的，得证。

## 正规扩张
### 分裂域
{% <definition title="分裂域"> %}
给定域 $F$ 与度 $n$ 的多项式 $f(x) \in F[x]$，域扩张 $K/F$ 称为 $f(x)$ 在 $F$ 上的**分裂域**，若：
1. $f$ 在 $K[x]$ 上完全分裂，即可以写为一次式之积
2. $K = F(\alpha_1, \dots, \alpha_n)$，其中 $x - \alpha_i$ 是那些一次式
{% </definition> %}

易见，如果 $E$ 是 $K/F$ 的中间域，则 $K$ 也是 $f(x)$ 在 $E$ 上的分裂域。

{% <theorem> %}
给定域 $F$ 与度 $n$ 的多项式 $f(x) \in F[x]$，分裂域 $K$ 存在，且 $[K:F] \leq n!$.
{% </theorem> %}

对 $n$ 归纳。设 $p(x)$ 是 $f(x)$ 的不可约因子，则 $L \coloneqq F[x]/(p(x))$ 是一个分裂域，在其中 $p(x)$ 有零点，也就是说 $f(x)$ 可以拆出一个一次的因子，设 $f(x) = (x - \theta) g(x)$，从而 $[K:F] = [K:L][L:F] \leq (\deg g)! \cdot \deg p \leq n!$.

---

对于同构 $\eta: F \cong F'$ 及 $p(x) \in F[x]$ 不可约，有 $\eta$ 诱导的 $p'(x) \in F'[x]$ 不可约，且同构 $F[x]/(p(x)) \cong F'[x]/(p'(x))$ 是典范的。

考虑这个平凡的结论的应用。取 $\mathbb Q(\sqrt 2)$ 的自同构 $\eta(a + b\sqrt 2) = a - b\sqrt 2$，于是有同构 $\mathbb Q(\sqrt 2)[x]/(x^2 - 5 - \sqrt 2) \cong \mathbb Q(\sqrt 2)[x]/(x^2 - 5 + \sqrt 2)$，故，$\mathbb Q(\sqrt{5 + \sqrt 2}) \cong \mathbb Q(\sqrt{5 - \sqrt 2})$.

{% <theorem title="分裂域的唯一性"> %}
设同构 $\eta: F \cong F'$，$f(x) \in F[x]$ 及 $\eta$ 诱导的 $f'(x) \in F'[x]$，若 $E$ 是 $f(x)$ 在 $F$ 上的分裂域，$E'$ 是 $f(x)$ 在 $F'$ 上的分裂域，则存在同构 $\sigma: E \cong E'$ 使得 $\sigma|_E = \eta$.
{% </theorem> %}

考虑在证明分裂域存在时构造出的 $K$，我们将要说明存在以下图表：

$$
\begin{tikzcd}
E \arrow[d, phantom, "\supset" sloped] &
K \arrow[d, phantom, "\supset" sloped]
\arrow[l, phantom, "\cong"] \arrow[r, phantom, "\cong"] &
E' \arrow[d, phantom, "\supset" sloped] \\\\
F \arrow[r, equal] & F \arrow[r, "\eta"] & F'
\end{tikzcd}
$$

不妨只考虑右侧同构的存在性。在归纳的每一步，我们考虑：

$$
\begin{tikzcd}
L = F[x]/(p(x)) \arrow[r, dashed, "??"] & E' \\\\
F \arrow[u, dash] \arrow[ur, hook, "\eta"]
\end{tikzcd}
$$

$\eta(p(x)) = p'(x)$ 在 $E'$ 中有一个零点，设为 $\alpha$，于是 $x + (p(x)) \mapsto \alpha$ 给出了 $??$ 同态。按照归纳最终得到 $K \to E'$ 同构。

{% <theorem> %}
考虑如下域扩张情形，若 $E, E'$ 都是某个 $f(x)$ 的分裂域，则 $E = E'$.

$$
\begin{tikzcd}[row sep=small]
&K \arrow[dl, dash] \arrow[dr, dash] \\\\ E && E' \\\\ &F \arrow[ul, dash] \arrow[ur, dash]
\end{tikzcd}
$$
{% </theorem> %}

在 $K$ 中分裂知对应的集合 $\set{\alpha_1, \dots, \alpha_n}$ 相等。其推论是，考虑扩张 $K/E/F$，若 $E$ 是某个 $f(x)$ 的分裂域，对 $K$ 的自同构 $\sigma$ 满足 $\sigma|_F$ 是恒同，有 $\sigma(E) = E$.

### 正规扩张
{% <definition title="正规扩张"> %}
代数扩张 $K/F$ 称为**正规**的，如果任意不可约多项式 $f(x) \in F[x]$ 在 $K$ 中有零点，则在 $K$ 上完全分裂。
{% </definition> %}

{% <theorem> %}
一个有穷扩张 $K/F$ 是正规的当且仅当它是某个 $f(x) \in F[x]$ 的分裂域。
{% </theorem> %}

对有穷且正规的扩张，考虑 $K = F(\alpha_1, \dots, \alpha_n)$，取 $f(x) = m_{\alpha_1}(x) \cdots m_{\alpha_r}(x)$ 即可。

若 $K$ 是 $f(x)$ 的分裂域，对于不可约的 $p(x) \in F[x]$ 在 $K$ 中有零点 $\alpha$，令 $L$ 是 $p(x)$ 在 $K$ 上的分裂域。设 $p(x)$ 在 $L$ 中另一个零点 $\beta$，则存在同态 $\eta: F(\alpha) \cong F(\beta), \alpha \mapsto \beta$，这可以拓展到 $\sigma: L \cong L$，故 $\sigma(K) = K$，有 $\beta \in K$，由 $\beta$ 任意性，所有零点都在 $K$ 中。

其推论是，对有穷正规扩张 $K/F$，若有中间域 $E$，则 $K/E$ 也正规。实际上这里可以不需要有穷。

{% <definition title="正规闭包"> %}
对代数扩张 $K/F$，一个 $K$ 在 $F$ 上的**正规闭包**是正规扩张 $L/K$，满足它作为正规扩张是极小的（若中间域 $L'$ 使得 $L'/K$ 正规扩张，则 $L = L'$）。
{% </definition> %}

{% <theorem> %}
对有穷扩张 $K/F$，正规闭包存在且在某些同构意义下唯一。
{% </theorem> %}

假设 $K = F(\alpha_1, \dots, \alpha_r)$，令：

$$f(x) \coloneqq \prod_{i=1}^r m_{\alpha_i, F}(x) \in F[x]$$

$f(x)$ 在 $K$ 上分裂域即所求正规闭包。唯一性同之前定理的论述即得。

{% <example> %}
$x^n - 1$ 的分裂域是 $\mathbb Q(\zeta_n)$，称为 $n$ 次分圆域。实际上有 $[\mathbb Q(\zeta_n):\mathbb Q] = \varphi(n)$.
{% </example> %}

{% <example> %}
$x^p - t$ 在 $\mathbb F_p(t)$ 上的分裂域是 $\mathbb F_p(t^{1/p})$，此时分解是 $x^p - t = (x - t^{1/p})^p$.
{% </example> %}

### 完美域
对于特征 $p$ 的域，有 Frobenius 自同态：

$$\sigma(x) = x^p, \text{ since } (x + y)^p = x^p + y^p$$

称 $F$ 是**完美域**，如果它是特征零的，或者这个 $\sigma$ 是同构。易见有限域是完美域。$\mathbb F_p(t, t^{1/p}, t^{1/p^2}, \dots)$ 也是完美的，称为 $\mathbb F_p(t)$ 的完美化。

{% <theorem> %}
完美域的代数扩张仍是完美的。
{% </theorem> %}

设 $K/F$ 代数扩张，$F$ 是特征 $p$ 的完美域，只需证对任意 $\alpha$ 有 $E = F(\alpha)$ 是完美域。

$$
\begin{tikzcd}[row sep=small]
&E \\\\ \sigma(E) & F \\\\ \sigma(F)
\arrow[from=2-1, to=1-2, dash] \arrow[from=1-2, to=2-2, dash]
\arrow[from=2-1, to=3-1, dash] \arrow[from=3-1, to=2-2, dash]
\end{tikzcd}
$$

由于有 $[E:F] = [\sigma(E):\sigma(F)]$，有 $[E:\sigma(E)] = [F:\sigma(F)] = 1$，知成立。

## 可分扩张
### 可分多项式
对于多项式 $f(x) = a_0 + a_1x + \cdots + a_nx^n$，可以定义其形式导数是：

$$D(f)(x) \coloneqq a_1 + 2a_2 + \cdots + na_nx^{n-1}$$

{% <theorem> %}
多项式 $f(x) \in F[x]$，次数 $\geq 1$，在其分裂域 $K$ 中没有重根当且仅当：

$$(f(x), D(f)(x)) = (1)$$
{% </theorem> %}

其推论是，若 $f(x) \in F[x]$ 不可约，则 $f(x)$ 在其分裂域 $K$ 中有重根当且仅当 $D(f)(x) = 0$，这是因为 $D(f)(x)$ 的次数比 $f(x)$ 低。此时称 $f$ 是**不可分**的，反之称 $f$ 是**可分**的。

对于特征零的域，易见所有不可约多项式都是可分的。而特征 $p$ 的域中，不可分的不可约多项式总是形如 $g(x^p)$，其中 $g$ 不可约，这只会在不完美的域中出现。可以迭代下去直到 $f(x) = g(x^{p^e})$，其中 $g$ 不可约且可分，此时 $f(x)$ 在分裂域中有 $\deg g$ 个不同零点。

### 可分扩张
对于 $K$ 是 $F$ 的代数扩张，称 $\alpha \in K$ 可分/不可分，如果其极小多项式可分/不可分。称 $K/F$ 是可分的，如果每个元素 $\alpha \in K$ 可分。

对于 $K/E/F$，若 $\alpha$ 在 $F$ 上可分，则在 $E$ 上可分，这是因为 $m_{\alpha, E}(x) \mid m_{\alpha, F}(x)$.

{% <theorem> %}
1. 若 $\alpha$ 在 $F$ 上可分，则 $F(\alpha)/F$ 是可分扩张
2. 可分扩张有传递性
{% </theorem> %}

对 $K/F$ 有穷扩张，考虑 $M$ 是 $F$ 的正规扩张，包含 $K$，考虑所有同态 $\phi: K \to M$ 使 $F$ 不动，记这个集合为 $\mathrm{Hom}_F(K, M)$.

$$
\begin{tikzcd}
K \arrow[r, dashed] \arrow[d, dash] & M \arrow[dl, dash] \\\\ F
\end{tikzcd}
$$

考察 $\phi(\alpha)$ 可见，对 $K = F(\alpha)$，其中 $m_{\alpha, F}(x) = g(x^{p^e})$，$g$ 不可约且可分，有以下不等式，当且仅当 $\alpha$ 可分时取等：

$$\\# \mathrm{Hom}_F(F(\alpha), M) = \deg g(x) \leq [F(\alpha):F]$$

迭代使用，可以给出三个条件等价：一、$K = F(\alpha_1, \dots, \alpha_n)$，其中每个 $\alpha_i$ 可分；二、等式 $\\# \mathrm{Hom}_F(K, M) = [K:F]$ 成立；三、$K/F$ 可分。

$$
\begin{tikzcd}[row sep=small]
K \arrow[d, dash] \\\\ \vdots \arrow[d, dash] & M \\\\
F(\alpha_1, \alpha_2) \arrow[d, dash] \arrow[ur, dashed] \\\\
F(\alpha_1) \arrow[d, dash] \arrow[uur, dashed] \\\\ F \arrow[uuur, hook]
\end{tikzcd}
$$

这样就证明了定理的第一部分。对于第二部分，设：

$$
m_{\alpha, E}(x) = x^n + a_{n-1}x^{n-1} + \cdots + a_0 \\\\
E' = F(\alpha_0, \dots, \alpha_n) \\\\
K' = E'(\alpha)
$$

$K'/E'$ 是有穷可分扩张，于是我们归约到了有穷的塔，有 $\\# \mathrm{Hom}_F(K, M) = [K:F]$.

---

我们可以定义如下可分闭包，这是最大的在 $F$ 上可分的中间域：

$$K^s \coloneqq \set{\alpha \in K | \alpha \text{ is separable over } F}$$

### 本原元定理
{% <theorem title="本原元定理"> %}
若 $K = F(\alpha, \beta)$，其中 $\alpha, \beta$ 在 $F$ 上代数，$\beta$ 在 $F$ 上可分，则存在 $\gamma \in K$ 使得 $K = F(\gamma)$.
{% </theorem> %}

证明的想法是，大部分 $\theta = \alpha + c\beta$ 能够生成 $K$，我们希望去避免那些不好的 $c$.

这里只考虑无限域。设 $\alpha, \beta$ 的极小多项式 $f(x), g(x)$，$E$ 是 $f(x)g(x)$ 的分裂域，互异的根分别是 $\alpha_1, \dots, \alpha_r$ 与 $\beta_1, \dots, \beta_s$，选取 $c$ 使得 $\alpha_1 + c\beta_1 \neq \alpha_k + c\beta_j$ 在 $j \neq 1$ 恒成立，令 $\theta \coloneqq \alpha_1 + c\beta_1$，那么有：

$$(f(\theta - cx), g(x)) = (x - \beta_1)$$

### 有限域
{% <theorem title="有限域分类定理"> %}
对有限域 $F$，其特征是非零素数 $p$，$\\# F = p^n$，其中 $n = [F:\mathbb F_p]$，且它是 $x^{p^n} - x$ 的分裂域，故在同构意义下唯一。
{% </theorem> %}

对于 $\\# F = p^n$，有 $F^\times$ 是 $p^{n-1}$ 阶有限循环群，且元素均满足 $a^{p^n-1} = 1$，故 $F$ 的元素恰好是 $x^{p^n} - x$ 的 $p^n$ 个零点。反过来说，$\mathbb F_p[x]$ 上 $(x^{p^n} - x, D(x^{p^n} - x)) = (1)$，又，所有的零点确实构成域。

{% <theorem> %}
$\mathbb F_{p^m}$ 能视作 $\mathbb F_{p^n}$ 的子域当且仅当 $m \mid n$.
{% </theorem> %}

若 $\mathbb F_{p^m}$ 是 $\mathbb F_{p^n}$ 的子域，则 $\mathbb F_{p^n}$ 是 $\mathbb F_{p^m}$ 上的线性空间，故有 $m \mid n$；另一方面，

$$x^{p^n} - x = (x^{p^m} - x) \cdot \frac{x^{p^n-1} - 1}{x^{p^m-1} - 1}$$

{% <theorem> %}
域 $\mathbb F_{p^n}$ 等于某个 $\mathbb F_p(\alpha)$，其中 $\deg m_{\alpha, \mathbb F_p}(x) = n$，故有限域的有穷扩张是单扩张。
{% </theorem> %}

任取一个合适的 $\alpha$，就有 $\deg m_{\alpha, \mathbb F_p}(x) = n$：

$$\alpha \in \mathbb F_{p^n} \setminus \bigcup_{m \mid n, m \neq n} \mathbb F_{p^m}$$
