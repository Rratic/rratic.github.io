+++
title = "数学分析Ⅱ期末复习笔记"
date = 2026-06-14
updated = 2026-12-06

[extra]
math = true

[taxonomies]
categories = ["知识", "课程"]
tags = ["数学", "分析学"]
+++

本文用于准备数学分析Ⅱ的期末考试。这半学期的内容是函数项级数（一致收敛）、幂级数与多元函数微分学。

<!-- more -->

## 函数项级数
### 定义
对一函数列，若某一点处极限存在称**收敛点**，收敛点的全体称为**收敛域**。对收敛域上每一指定点收敛的方式称为**逐点收敛**。

{% <definition title="一致收敛"> %}
对 $I \subseteq \R$ 上的函数 $f(x), f_n(x)$, 若对任意 $\varepsilon > 0$ 存在 $N$ 使得：

$$|f_n(x) - f(x)| < \varepsilon, \forall n > N, x \in I$$

则称 $\\{f_n(x)\\}$ 在 $I$ 上一致收敛于 $f(x)$, 记作 $f_n(x) \rightrightarrows f(x), x \in I$.
{% </definition> %}

如果在区间 $I$ 中任意闭区间上一致收敛，则称**内闭一致收敛**；如果在 $x_0$ 的一个邻域内一致收敛，则称**局部一致收敛**。

一致 Cauchy 准则略去。容易得到 Weierstrass/M-判别法：若 $|u_n(x)| \leq M_n$ 且 $\sum M_n$ 收敛则一致收敛。

{% <theorem title="Abel 判别法"> %}
设函数项级数 $\sum_{n=1}^{+\infty} u_n(x)$ 在 $E \subseteq \R$ 上一致收敛，函数列 $\\{v_n(x)\\}$ 对于每个取定的 $x \in E$ 关于 $n$ 单调且在 $E$ 上一致有界，则 $\sum_{n=1}^{+\infty} u_n(x)v_n(x)$ 在 $E$ 上一致收敛。
{% </theorem> %}

{% <theorem title="Dirichlet 判别法"> %}
设函数项级数 $\sum_{n=1}^{+\infty} u_n(x)$ 的部分和函数列在 $E \subseteq \R$ 上一致有界，函数列 $\\{v_n(x)\\}$ 对于每个取定的 $x \in E$ 关于 $n$ 单调且在 $E$ 上一致收敛到 $0$，则 $\sum_{n=1}^{+\infty} u_n(x)v_n(x)$ 在 $E$ 上一致收敛。
{% </theorem> %}

### 性质
{% <theorem title="连续性"> %}
函数列 $\\{f_n(x)\\}$ 在 $E \subseteq \R$ 上一致收敛到 $f(x)$，若 $f_n(x)$ 在 $x_0 \in E$ 处连续，则 $f(x)$ 也在 $x_0 \in E$ 处连续。
{% </theorem> %}

分析即可。也可以写成：

$$\lim_{\substack{x \to x_0 \cr x \in E}} \lim_{n \to +\infty} f_n(x) = \lim_{n \to +\infty} \lim_{\substack{x \to x_0 \cr x \in E}} f_n(x)$$

在 $f_n(x) \leq f_{n+1}(x)$ 的条件下，Dini 定理说，若 $f_n(x)$ 在 $[a, b]$ 上连续且逐点收敛到 $f(x)$，则 $f(x)$ 在 $[a, b]$ 上连续的充要条件是在 $[a, b]$ 上一致收敛。

{% <definition title="等度连续"> %}
在 $[a, b]$ 上函数列 $\\{f_n(x)\\}$ 满足对任意 $\varepsilon > 0$ 存在 $\delta > 0$ 使得 $|x_1 - x_2| < \delta$ 时 $|f_n(x_1) - f_n(x_2)| < \varepsilon$，则称在 $[a, b]$ 上等度连续。
{% </definition> %}

在 $[a, b]$ 上，等度连续与逐点收敛给出 $f(x)$ 连续。

{% <theorem title="Arzelà–Ascoli 引理"> %}
在 $[a, b]$ 上函数列 $\\{f_n(x)\\}$ 等度连续，且一致有界，则存在一致收敛子列。
{% </theorem> %}

取 $[a, b]$ 的可数稠密子集 $Q = \set{x_1, x_2, \dots}$.

取 $\\{f_n(x)\\}$ 子列 $\\{f_n^1(x)\\}$ 使得在 $x_1$ 处收敛；再取其子列 $\\{f_n^2(x)\\}$ 使得在 $x_2$ 处收敛……同理我们得到一个在 $Q$ 上收敛的子列 $\\{g_n\\} = \\{f_n^n\\}$.

对 $\varepsilon > 0$ 取 $\delta(\varepsilon / 3)$ 满足等度连续定义式。由于 $\bigcup_{x \in Q} B(x, \delta)$ 开覆盖，存在有限子覆盖，设中心是 $y_1, \dots, y_k$，则存在 $N$ 使得 $n, m > N$ 时：

$$|g_n(y_i) - g_m(y_i)| < \frac \varepsilon 3$$

再由三角不等式得下式。使用一致 Cauchy 准则知 $\\{g_n\\}$ 确为所求。

$$|g_n(x) - g_m(x)| < \varepsilon$$

{% <question title="习题课 W9 1"> %}
构造 $\R$ 上等度连续的函数列 $\\{f_n(x)\\}$ 逐点收敛于 $f(x)$ 但不一致收敛。
{% </question> %}

$$f_n(x) = \sin \left(\frac{x}{n}\right)$$

{% <theorem title="可积性/逐项积分定理"> %}
函数列 $\\{f_n(x)\\}$ 在 $[a, b]$ 上一致收敛到 $f(x)$，若 $f_n(x)$ 在 $[a, b]$ 上均 Riemann 可积，则 $f(x)$ 也在 $[a, b]$ 上 Riemann 可积，且：

$$\lim_{n \to +\infty} \int_a^b f_n(x) \mathrm dx = \int_a^b f(x) \mathrm dx$$
{% </theorem> %}

先用 Darboux 上下和说明 $f(x)$ 可积，然后用：

$$
\begin{split} \left|\int_a^b f_n(x) \mathrm dx - \int_a^b f(x) \mathrm dx\right|
&\leq \int_a^b |f_n(x) - f(x)| \mathrm dx \\\\
&\leq (b - a) \sup_{x \in [a, b]} |f_n(x) - f(x)| \\\\
&= o(1)
\end{split}
$$

{% <theorem title="Arzelà 有界收敛定理"> %}
在 $[a, b]$ 上，设 $f_n(x)$ 逐点收敛到 $f(x)$，且 $f_n(x)$ 与 $f(x)$ 均可积，若 $f_n(x)$ 一致有界，则：

$$\lim_{n \to +\infty} \int_a^b f_n(x) \mathrm{d}x = \int_a^b f(x) \mathrm{d}x$$
{% </theorem> %}

证明略。这个定理要远强于逐项积分定理。

{% <question title="2020 P5"> %}
$$\int_0^1 \frac{\ln x}{1 - x} \mathrm dx = -\sum_{n=1}^{+\infty} \frac 1 {n^2}$$
{% </question> %}

令 $t = 1 - x$，对每个 $r < 1$，在 $[0, r]$ 上使用 $-\ln(1 - t) / t$ 的幂级数并逐项积分，最后由后文 Abel 定理取极限：

$$
\begin{split} \int_0^1\frac{\ln x}{1-x} \mathrm dx
&= -\lim_{r \to 1^-} \int_0^r \left(1 + \frac t 2 + \frac{t^2} 3 + \cdots\right) \mathrm dt \\\\
&= -\lim_{r \to 1^-} \sum_{n=1}^\infty \frac{r^n}{n^2} \\\\
&= -\sum_{n=1}^\infty \frac 1 {n^2}
\end{split}
$$

{% <question title="2022 P2"> %}
举例说明存在函数序列满足 $f_n(x) \in \mathcal R[0, 1]$，逐点收敛于$f$，而 $f(x) \notin \mathcal R[0, 1]$.
{% </question> %}

将 $[0, 1]$ 中的有理数用正整数编号，取下式即可：

$$
f_n(x) = \begin{cases}
	1 & x = q_k, k \leq n \\\\
	0 & \text{otherwise}
\end{cases}
$$

{% <theorem title="可微性/逐项求导定理"> %}
在 $[a, b]$ 上，设 $f_n(x)$ 可微且 $\\{f_n'(x)\\}$ 一致收敛到某 $g(x)$，且某点 $c$ 处 $\\{f_n(c)\\}$ 收敛，则 $f_n(x)$ 必一致收敛于某可微函数 $f(x)$ 且：

$$\lim_{n \to +\infty} f_n'(x) = f'(x)$$
{% </theorem> %}

由逐项积分定理得到下式，然后使用微积分基本定理。

$$f(x) - f(a) = \lim_{n \to \infty} \int_a^x f_n'(t)\mathrm dt = \int_a^x g(t) \mathrm dt$$

{% <question title="习题 12.3:20"> %}
设 $f(x) = \sum_{n=1}^{+\infty} \\{10^n x\\} / 10^n$，其中 $\\{t\\}$ 表示离最近的整数的距离，证明 $f(x)$ 处处连续、不可微。
{% </question> %}

对 $k \geq 10$，若 $(10^{k-1}x_0, 10^{k-1}x_0 + 1/10)$ 中没有半整数，则 $10^k(f(x_0 + 10^{-k}) - f(x_0))$ 与 $k$ 奇偶性不同；而 $(10^{k-1}x_0 - 1/10, 10^{k-1}x_0)$ 中没有半整数情形亦然。因此取充分大不同奇偶性的 $k$ 即可。

## 幂级数
### 收敛半径
幂级数是指形如下式的函数项级数，其中规定 $x^0 = 1$，常默认 $x_0 = 0$：

$$\sum_{n=0}^{+\infty} a_n (x - x_0)^n$$

{% <theorem title="Cauchy-Hadamard 定理"> %}
对幂级数 $\sum_{n=0}^{+\infty} a_n x^n$ 记：

$$\rho = \varlimsup_{n \to +\infty} |a_n|^{\frac{1}{n}}$$

及 $R = 1 / \rho$ 有：
1. $R = +\infty$ 时，幂级数在 $(-\infty, +\infty)$ 中绝对收敛
2. $R = 0$ 时，幂级数仅在 $0$ 处收敛
3. $0 < R < +\infty$ 时幂级数在 $(-R, R)$ 中绝对收敛，在 $[-R, R]$ 之外发散
{% </theorem> %}

称 $R$ 是**收敛半径**，非零时称 $(-R, R)$ 为收敛区间（不一定同于收敛域）。

{% <theorem title="Abel 第二定理"> %}
对幂级数 $\sum_{n=0}^{+\infty} a_n x^n$ 收敛半径 $0 < R < +\infty$，则：
1. 幂级数在收敛区间内闭绝对一致收敛
2. 若在 $R$ 处收敛，则在 $(-R, R]$ 内闭一致收敛
3. 若在 $-R$ 处收敛，则在 $[-R, R)$ 内闭一致收敛
{% </theorem> %}

{% <question title="2023 P4"> %}
使用幂级数计算级数的值：

$$\sum_{n=0}^{\infty} \left(\frac 1 {4n + 1} + \frac 1 {4n + 3} - \frac 1 {2n + 2}\right)$$
{% </question> %}

先由逐项积分得到下式。在 $1$ 处由 Leibniz 判别法收敛，再由 Abel 定理知取到 $\ln 2$：

$$\sum_{k=1}^\infty \frac{(-1)^{k+1}} k x^k = \int_0^x \frac{\mathrm dt}{1 + t} = \ln(1 + x) \quad(|x| < 1)$$

原级数与交错和有如下精确关系：

$$\sum_{n=0}^{N-1} \left(\frac 1 {4n+1} + \frac 1 {4n+3} - \frac 1 {2n+2}\right) = S_{4N} + \frac 1 2 S_{2N} \longrightarrow \frac 3 2 \ln 2$$

### Taylor 展开式
{% <definition title="幂级数展开"> %}
称函数 $f(x)$ 在 $x_0$ 附近可以展开成幂级数，是指某个邻域内有：

$$f(x) = \sum_{n=0}^{+\infty} a_n (x - x_0)^n$$
{% </definition> %}

若在区间 $I$ 上每点附近都能展开成幂级数，则称它是 $I$ 上的实解析函数。$I$ 上实解析函数全体记作 $C^\omega(I)$.

{% <definition title="Taylor 级数"> %}
设 $f(x)$ 在 $x_0$ 处有任意阶导数，则 $f(x)$ 在 $x_0$ 处的 Taylor 级数：

$$f(x) \sim \sum_{n=0}^{+\infty} \frac{f^{(n)}(x_0)}{n!} (x - x_0)^n$$
{% </definition> %}

如果它在 $x_0$ 的某个邻域收敛于 $f$，则称为 **Taylor 展开式**。

{% <question title="Sophomore's Dream"> %}
$$\int_0^1 x^{-x} \mathrm{d}x = \sum_{n=1}^\infty n^{-n}$$
{% </question> %}

$$x^{-x} = e^{-x \ln x} = \sum_{n=0}^\infty \frac{(-1)^n x^n \ln^n x}{n!}$$

在 $[0, 1]$ 绝对一致收敛，故：

$$
\int_0^1 x^{-x} \mathrm{d}x =
\sum_{n=0}^\infty \int_0^1 \frac{(-1)^n x^n \ln^n x}{n!} \mathrm{d}x =
\sum_{n=0}^\infty \frac{1}{(n+1)^{n+1}}
$$

### 幂级数的代数运算
对两个收敛半径 $R$ 的幂级数，有其 Cauchy 乘积在 $(-R, R)$ 收敛。

Cauchy 乘积收敛半径可能更大。考察：

$$f(x) = \frac{1 - x}{1 - 2x} = 1 + \sum_{n=1}^{+\infty} 2^{n-1}x^n$$

$$g(x) = \frac{1 - 2x}{1 - x} = 1 - \sum_{n=1}^{+\infty} x^n$$

{% <theorem title="小 o Tauber 定理"> %}
设 $\lim_{x \to 1^-} \sum_{n=1}^{+\infty} a_n x^n = A$，且 $a_n = o(1/n)$，则 $\sum_{n=1}^{+\infty} a_n = A$.
{% </theorem> %}

分析差即可。

### 连续函数多项式逼近
{% <theorem title="Weierstrauss 第一逼近定理"> %}
如果 $f(x) \in C[a, b]$，则 $f(x)$ 于 $[a, b]$ 可被多项式一致逼近。
{% </theorem> %}

一种证法是，考察 $n$ 阶 Bernstein 多项式（设 $[0, 1]$ 上）：

$$B_n(f, x) = \sum_{k=0}^n f\left(\frac{k}{n}\right) \binom{n}{k} x^k (1-x)^{n-k}$$

---

另一种证法：对 $x \in [-1, 1]$，让 $u_0(x) = 0$ 与 $u_{n+1}(x) = u_n(x) + \frac{1}{2}(x^2 - u_n^2(x))$，使用 Dini 定理知一致收敛到 $|x|$.

类似地可以构造函数一致收敛到 $\lambda|x-c|$，从而可以一致收敛到分段线性函数。

## 多元函数
### 基本概念
点集拓扑与 $\R^n$ 的拓扑性质略去。关于内积的理论参考[高等代数Ⅱ期末复习笔记](@/posts/linear_algebra_2_final.md)。

$n - 1$ 个 $n$ 元向量的外积是：

$$
\begin{vmatrix}
	\varepsilon_1 & \cdots & \varepsilon_n \cr
	v_1^1 & \cdots & v_n^1 \cr
	\vdots & & \vdots \cr
	v_1^{n-1} & \cdots & v_n^{n-1}
\end{vmatrix}
$$

{% <question title="习题课 W11 11 Vitali 覆盖"> %}
设指标集 $\Lambda$，对 $\lambda \in \Lambda$ 有 $\R^n$ 中的闭球 $B_\lambda = \overline{B(x_\lambda, r_\lambda)}$. 设 $r_\lambda > 0$ 且 $\sup r_\lambda < +\infty$，证明存在可数子集 $\Lambda_0$ 满足：
1. 其中的 $B_i, B_j$ 两两不交
2. $\bigcup_{\lambda \in \Lambda} B_\lambda \subseteq \bigcup_{\lambda \in \Lambda_0} \overline{B(x_\lambda, 5r_\lambda)}$
{% </question> %}

记 $R = \sup r_\lambda$，令第 $j$ 层是：

$$\tilde{\Lambda_j} = \set{\lambda \in \Lambda | R2^{-j} < r_\lambda \leq R2^{-j+1}}$$

在第 $j$ 层先剔除所有与此前已选球相交的球，再在剩余球中取一个极大的两两不交子族 $\Lambda_j$. 每个这样的子族至多可数，因为各球内部可各取一个不同的有理点。如此得到的 $\bigcup_{j\geq1}\Lambda_j$ 即为所求。

### 极限
{% <definition title="重极限"> %}
对于 $f: E \to \R, E \subseteq \R^n$，如果 $p_0$ 是 $E$ 的一个聚点，且对任意 $\varepsilon > 0$ 存在 $\delta > 0$ 使得对任意 $p \in \mathring B(p_0, \delta) \cap E$ 有 $|f(p) - A| < \varepsilon$，则称 $A$ 是 $f$ 在 $p \to p_0$ 的**极限/重极限**，记为：

$$\lim_{p \to p_0} f(p) \coloneqq A$$
{% </definition> %}

若 $f$ 是向量值函数，则就是对每个分量求极限。

而像 $\lim_{y \to y_0} \lim_{x \to x_0} f(x, y)$ 这样的则是**累次极限**。

多元函数在 $p_0$ 处连续，就定义成 $\lim_{p \to p_0} f(p) = f(p_0)$. 注意这里需要 $p_0$ 是聚点，我们不认为定义域孤立点处函数连续。

{% <question title="2020 P3 压缩映射原理一种形式"> %}
对映射 $f: \R^n \to \R^n$ 存在 $\theta \in (0, 1)$ 与 $k \in N$ 使得：

$$|f^{(k)}(x) - f^{(k)}(y)| \leq \theta |x - y|$$

证明 $f$ 有唯一的不动点。
{% </question> %}

易知 $f^{(k)}$ 的不动点必唯一，故 $f$ 的不动点唯一。又，取序列 $x, f^{(k)}(x), f^{(2k)}(x), \dots$ 的极限知存在不动点。

### 微分
以二元函数 $f(x, y)$ 为例。

{% <definition title="偏导数"> %}
关于 $x$ 的偏导数是：

$$\left.\frac{\partial f}{\partial x}\right| _ {(x_0, y_0)} \coloneqq \lim_{\Delta x \to 0} \frac{f(x_0 + \Delta x, y_0) - f(x_0, y_0)}{\Delta x}$$

这也记作：

$$\frac{\partial f(x_0, y_0)}{\partial x} \text{ or } f_x(x_0, y_0)$$
{% </definition> %}

$f(x) \in C^1(E)$ 是指在 $E$ 上各个偏导数都连续。$f(x) \in C^k(E)$ 是指其在 $E$ 上任意的 $k$ 阶偏导数都存在且连续，实际上 $k$ 阶偏导数还会与求偏导次序无关。

{% <definition title="全微分"> %}
类似一元函数微分，全微分即全增量关于自变量增量的线性部分。
{% </definition> %}

若可微，则各个偏导数存在，有：

$$\mathrm{d}f(x_0, y_0) = \frac{\partial f(x_0, y_0)}{\partial x} \mathrm{d}x + \frac{\partial f(x_0, y_0)}{\partial y} \mathrm{d}y$$

$f(x) \in C^1(E)$ 可以说明在 $E$ 上可微。

{% <question title="2020 P5"> %}
设 $B = \set{(x, y, z) | x^2 + y^2 + z^2 < 1}$ 上 $f(x, y, z), \frac{\partial f}{\partial x}, \frac{\partial f}{\partial y} \in C(B)$，且 $\frac{\partial f}{\partial z}$ 在 $B$ 上存在，证明 $u = f(x, y, z)$ 在 $B$ 上可微。
{% </question> %}

考察：

$$
\begin{aligned}
\Delta f =& \bigl[f(x_0+\Delta x, y_0+\Delta y, z_0+\Delta z) - f(x_0, y_0+\Delta y, z_0+\Delta z)\bigr] & (1) \cr
&+ \bigl[f(x_0, y_0+\Delta y, z_0+\Delta z) - f(x_0, y_0, z_0+\Delta z)\bigr] & (2) \cr
&+ \bigl[f(x_0, y_0, z_0+\Delta z) - f(x_0, y_0, z_0)\bigr] & (3)
\end{aligned}
$$

前两项使用微分中值定理及偏导连续性处理，最后一项使用定义即可。

{% <definition title="方向导数"> %}
对 $\lVert l \rVert = 1$ 定义方向导数：

$$\frac{\partial f(x_0, y_0)}{\partial l} \coloneqq \lim_{\rho \to 0^+} \frac{f(p_0 + \rho l) - f(p_0)}{\rho}$$
{% </definition> %}

作为一个例子，考虑以下函数。其在 $(0, 0)$ 处偏导数存在，但非坐标轴方向的方向导数均不存在。

$$
f(x, y) = \begin{cases}
	xy / (x^2 + y^2) & (x, y) \neq (0, 0) \cr
	0 & (x, y) = (0, 0)
\end{cases}
$$

{% <definition title="梯度"> %}
若函数在 $(x_0, y_0)$ 可微，则记此处函数梯度：

$$\operatorname{grad} f(x_0, y_0) \text{ or } \nabla f(x_0, y_0) \coloneqq \left.\left(\frac{\partial f}{\partial x}, \frac{\partial f}{\partial y}\right)\right|_{(x_0, y_0)}$$
{% </definition> %}

方向导数与梯度满足 $\partial f / \partial l = \nabla f \cdot l$.

{% <theorem title="Young 定理"> %}
设开集 $E \subseteq \R^2$，若 $f: E \to \R$ 在 $(x_0, y_0)$ 附近 $f_x$ 与 $f_y$ 存在且在该点可微，那么：

$$f_{xy}(x_0, y_0) = f_{yx}(x_0, y_0)$$
{% </theorem> %}

{% <question title="2020 P4 (1)"> %}
设 $u = \frac{x - y}{x + y + 1}$，计算 $\frac{\partial^8 u}{\partial x^5 \partial y^3}$.
{% </question> %}

令 $s = x - y$ 及 $t = x + y + 1$，有：

$$
\begin{split} \frac{\partial^8 u}{\partial x^5 \partial y^3}
&= (\partial_t + \partial_s)^5 (\partial_t - \partial_s)^3 \left(\frac s t\right) \\\\
&= (\partial_t^8 + 2\partial_t^7\partial_s) \left(\frac s t\right) \\\\
&= \frac{8!s - 2 \cdot 7!t}{t^9}
\end{split}
$$

{% <theorem title="Schwarz 定理"> %}
设开集 $E \subseteq \R^2$，$f: E \to \R$ 在 $(x_0,y_0)$ 附近 $f_x$ 与 $f_y$ 存在；$f_{xy}$ 存在且在该点连续，则 $f_{yx}$ 也在该点存在且：

$$f_{xy}(x_0, y_0) = f_{yx}(x_0, y_0)$$
{% </theorem> %}

{% <definition title="Fréchet 导数"> %}
若存在线性映射 $A$，使得 $\lVert h \rVert \to 0$ 时 $f(x_0 + h) - f(x_0) = Ah + r(h)$，其中 $\lVert r(h) \rVert = o(\lVert h \rVert)$ 成立，则称 $A$ 为 $f$ 在 $x_0$ 处的 Fréchet 导数。
{% </definition> %}

{% <definition title="Jacobi 矩阵"> %}
$$
J f = \begin{pmatrix}
	\frac{\partial f_1}{\partial x_1} & \cdots & \frac{\partial f_1}{\partial x_n} \cr
	\vdots & \ddots & \vdots \cr
	\frac{\partial f_m}{\partial x_1} & \cdots & \frac{\partial f_m}{\partial x_n}
\end{pmatrix}
$$
{% </definition> %}

在 $x_0$ 处可微时有：

$$\mathrm df(x_0) = J f(x_0) \mathrm dx$$

对 $h = g \circ f$ 满足 $f$ 在 $x_0$ 处可微，$g$ 在 $f(x_0)$ 处可微，则 $h$ 在 $x_0$ 处可微，且：

$$J h(x_0) = J g(f(x_0)) \cdot J f(x_0)$$

{% <theorem title="多元函数微分中值定理"> %}
设 $D \subseteq \R^n$ 为凸域，函数 $f: D \to \R$ 在 $D$ 中处处可微，则任给 $x, y \in D$ 存在 $\lambda \in (0, 1)$ 使得：

$$f(x) - f(y) = \nabla f(\lambda x + (1 - \lambda) y) \cdot (x - y)$$
{% </theorem> %}

应用一元函数微分中值定理即可。

{% <theorem title="拟微分中值定理"> %}
设 $D \subseteq \R^n$ 为凸域，函数 $f: D \to \R$ 在 $D$ 中处处可微，则任给 $x, y \in D$ 存在 $\xi \in D$ 使得：

$$\lVert f(x) - f(y) \rVert \leq \lVert Jf(\xi) \rVert \cdot \lVert x - y \rVert$$
{% </theorem> %}

取一组基，使用 Cauchy-Schwarz 不等式。

{% <theorem title="Taylor 公式"> %}
设 $D \subseteq \R^n$ 为凸域，$f \in C^{m+1}(D)$，$a \in D$，则任给 $x \in D$ 存在 $\theta \in (0, 1)$ 使得下式成立（其中 $\alpha$ 是多重指标，$|\alpha|$ 即各指标之和）：

$$
f(x) = \sum_{k=0}^m \sum_{|\alpha|=k} \frac{D^\alpha f(a)}{\alpha!}(x - a)^\alpha +
\sum_{|\alpha|=m+1} \frac{D^\alpha f(a + \theta(x - a))}{\alpha!}(x - a)^\alpha
$$
{% </theorem> %}

对 $\varphi(t) = f(a + t(x - a))$ 使用一元函数 Taylor 公式。

{% <definition title="Hesse 矩阵"> %}
我们定义 $f$ 的 Hesse 矩阵：

$$\nabla^2 f \coloneqq \left(\frac{\partial^2 f}{\partial x_j \partial x_i}\right)_{n \times n}$$

定义 Laplace 算子 $\Delta = \operatorname{tr} \nabla^2$.
{% </definition> %}

关于极值点、鞍点定义略去。当 $f$ 在 $x_0$ 处取到极小/大值，且在一个邻域内可微、一阶偏导可微，则其 Hesse 矩阵半正/负定。若在邻域内有二阶连续偏导数，且 $\nabla f(x_0) = 0$，则 Hesse 矩阵在邻域内均半正/负定是 $x_0$ 为极小/大值点的充分条件（用 Taylor 公式）。

### 隐函数存在定理
{% <theorem title="隐函数存在定理（一元）"> %}
设 $u = F(x, y)$ 在 $B((x_0, y_0), \delta)$ 内满足 $F(x_0, y_0) = 0$；$F(x, y)$ 与 $F_y(x, y)$ 连续；$F_y(x_0, y_0) \neq 0$，则存在 $\delta_0 \in (0, \delta)$ 使得存在定义在 $(x_0 - \delta_0, x_0 + \delta_0)$ 上唯一的连续函数 $y = f(x)$ 满足 $y_0 = f(x_0)$ 及 $F(x, f(x)) = 0$.
{% </theorem> %}

先取半径 $\delta_1$ 使得 $F_y(x, y)$ 同号，再取 $\delta_0$ 使得 $F_y$ 分别在 $(x_0 - \delta_0, x_0 + \delta_0) \times \set{y_0 - \delta_1}$ 与 $(x_0 - \delta_0, x_0 + \delta_0) \times \set{y_0 + \delta_1}$ 上同号。在构成的矩形每一条竖线上有唯一的 $y(x)$ 使得 $F(x, y(x)) = 0$.

或者使用压缩映射原理。对函数定义距离是区间上差的最大值。取 $k$ 使得 $\Phi(x, y) = y - kF(x, y)$ 是关于 $y$ 的压缩。

当还有 $F_x$ 连续时，

$$f'(x) = -\left.\frac{F_x(x, y)}{F_y(x, y)}\right|_{y = f(x)}$$

多元情形的定理同理，在 $F$ 在对应区域 $C^1$ 时 $f(\mathbf{x})$ 可微。

这使得 $x^2 + y^2 + z^2 = a^2 \implies x\mathrm dx + y\mathrm dy + z\mathrm dz = 0$ 之类的事情是合理的。

{% <theorem title="隐映射定理"> %}
设 $W \subseteq \R^n \times \R^m$ 为开集及其中 $(\mathbf{x}_0, \mathbf{y}_0)$，设 $C^1$ 的 $F(\mathbf{x}, \mathbf{y}) = (F_1(\mathbf{x}, \mathbf{y}), \dots, F_m(\mathbf{x}, \mathbf{y}))$；若满足 $F(\mathbf{x}_0, \mathbf{y}_0) = 0$ 且 $\det J_y F(\mathbf{x}_0, \mathbf{y}_0) \neq 0$，其中：

$$J_y F(\mathbf{x}, \mathbf{y}) = \left(\frac{\partial F_i}{\partial y_j}(\mathbf{x}, \mathbf{y})\right)_{m\times m}$$

则存在 $\mathbf{x}_0$ 的开邻域 $V$ 及 $C^1$ 映射 $\psi: V \to \R^m$ 使得 $\mathbf{y}_0 = \psi(\mathbf{x}_0), F(\mathbf{x}, \psi(\mathbf{x})) = 0$，且：

$$J\psi(\mathbf{x}) = -(J_y F(\mathbf{x}, \psi(\mathbf{x})))^{-1} J_x F(\mathbf{x}, \psi(\mathbf{x}))$$
{% </theorem> %}

对 $m$ 归纳，使用隐函数存在定理即可。

{% <theorem title="逆映射定理"> %}
设 $D \subseteq \R^n$ 为开集，$f: D \to \R^n$ 是 $C^k (k \geq 1)$ 的；若 $\det Jf(\mathbf{x}_0) \neq 0$，则存在 $\mathbf{x}_0$ 的开邻域 $U$ 及 $\mathbf{y}_0$ 的开邻域 $V$，使得 $f|_U: U \to V$ 可逆，且其逆映射 $h$ 也是 $C^k$ 的，且：

$$Jh(y) = (Jf(h(y)))^{-1}$$
{% </theorem> %}

用压缩映射。

### Lagrange 乘数法
对曲线 $\Sigma: \varphi(x, y) = 0$，我们希望求其上 $f(x, y)$ 的极值。

在某一点附近找隐函数，则极值的必要条件是 $\frac{\partial f}{\partial x} + \frac{\partial f}{\partial y} y'(x_0) = 0$. 即：

$$\operatorname{grad} f(x_0, y_0) = -\lambda \operatorname{grad} \varphi(x_0, y_0)$$

{% <theorem title="Lagrange 乘数法"> %}
设 $U \subseteq \R^n$ 开集，$f: U \to \R$ 可微，$\Phi: U \to \R^m (n > m)$ 是 $C^k$ 的，记 $\Sigma = \ker \Phi$. 若 $x_0$ 是 $f$ 限制在 $\Sigma$ 上的极值点，且 $\mathrm{rank}(J\Phi(x_0)) = m$，则存在 $\lambda \in \R^m$ 使得：

$$\nabla f(x_0) - \lambda \cdot J\Phi(x_0) = \mathbf{0}$$
{% </theorem> %}

使用时，我们求 $f(x) - \sum_{j=1}^m \lambda_j \varphi_j(x)$ 的驻点。

### 几何上的应用
{% <question title="2020 P7"> %}
曲面 $F\left(\frac{x - a}{z - c}, \frac{y - b}{z - c}\right) = 1$ 的全体切平面具有公共点。
{% </question> %}

令 $G(x, y, z) = F\left(\frac{x - a}{z - c}, \frac{y - b}{z - c}\right) - 1$. 在 $(x_0, y_0, z_0)$ 处切平面：

$$G_x(x_0, y_0, z_0)(x - x_0) + \cdots + G_z(x_0, y_0, z_0)(z - z_0) = 0$$
​
验证 $(a, b, c)$ 是公共点即可。
