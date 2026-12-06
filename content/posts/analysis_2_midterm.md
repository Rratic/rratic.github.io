+++
title = "数学分析Ⅱ期中复习笔记"
date = 2026-04-12
updated = 2026-12-06

[extra]
math = true

[taxonomies]
categories = ["知识", "课程"]
tags = ["数学", "分析学"]
+++

本文用于准备数学分析Ⅱ的期中考试。这半学期的内容是定积分（Riemann 积分），广义积分（无穷积分与瑕积分）与数项级数（更多的敛散性判断与计算）。

<!-- more -->

## 定积分
### 概念与可积性
约定 $[a, b]$ 的分割 $\Delta$ 是指一列点 $a = x_0 < x_1 < \cdots < x_n = b$，用符号 $\Delta x_i$ 表示 $x_i - x_{i-1}$，符号 $\lVert\Delta\rVert$ 表示所有 $\Delta x_i$ 的最大值。

{% <definition title="定积分"> %}
对任意分割和取点 $\xi_i \in [x_{i-1}, x_i]$ 极限存在时，定义：

$$\int_a^b f(x) \mathrm dx \coloneqq \lim_{\lVert\Delta\rVert \to 0} \sum_{i=1}^n f(\xi_i) \Delta x_i$$
{% </definition> %}

此时称 $f$ 在 $[a, b]$ 上 Riemann 可积 $f \in \mathcal R[a, b]$.

{% <theorem title="Newton-Leibniz 定理"> %}
对 $f \in R[a, b]$ 若存在 $F'(x) = f(x)$ 则：

$$\int_a^b f(x) \mathrm{d}x = F(x) \Big |_a^b$$
{% </theorem> %}

使用 Lagrange 中值定理写为 $F(x_i) - F(x_{i-1}) = f(\xi_i) \Delta x_i$，求和即可。

{% <theorem title="可积的条件"> %}
令 $\omega_i$ 是 $f(x)$ 在 $[x_{i-1}, x_i]$ 的上确界减去下确界，则有 $f \in \mathcal R[a, b]$ 当且仅当：

$$\lim_{\lVert\Delta\rVert \to 0} \sum_{i=1}^n \omega_i \Delta x_i < \varepsilon$$
{% </theorem> %}

通过关于分割的加细的分析。关于 Darboux 上下和，上下积分的内容省略。

{% <theorem title="Riemann 定理"> %}
设 $f$ 在 $[a, b]$ 上有界，则 $f \in \mathcal R[a, b]$ 当且仅当对任意 $\varepsilon, \eta > 0$ 存在某个分割使得：

$$\sum _ {\omega_i \geq \eta} \Delta x_i < \varepsilon$$
{% </theorem> %}

通过琐碎的分析。

{% <theorem title="Lebesgue 定理"> %}
设 $f$ 在 $[a, b]$ 上有界，则 $f \in \mathcal R[a, b]$ 当且仅当其间断点集零测（开覆盖总长可任意小）。
{% </theorem> %}

基于 Riemann 定理通过琐碎的分析。

{% <definition title="有界变差函数"> %}
对 $[a, b]$ 的一个分割 $\Delta$ 称 $\sigma(f, \Delta) = \sum_{i=0}^{n-1} |f(x_{i+1}) - f(x_i)|$ 为变差，定义下式为全变差，其有界时称 $f$ 是 $[a, b]$ 上的有界变差函数：

$$\bigvee_a^b f(x) = \sup_\Delta \sigma(f, \Delta)$$
{% </definition> %}

Lipschitz 连续函数是有界变差的。

### 性质与计算
定积分的保序性、线性性、区间可加性易见。

{% <question title="习题课 W2 2"> %}
设 $f \in C[0, 1]$ 且 $\int_0^1 f(x) \mathrm dx = 1$, 证明：

$$\int_0^1 (1 + x^2) f^2(x) \mathrm dx \geq \frac 4 \pi$$
{% </question> %}

使用积分的 Cauchy 不等式，将之乘以：

$$\int_0^1 \frac 1 {1 + x^2} \mathrm dx$$

{% <question title="习题课 W2 3"> %}
设 $f \in C^1[0, 1]$ 且 $f(0) = 0, f(1) = 1$, 证明：

$$\int_0^1 |f(x) - f'(x)| \mathrm dx \geq \frac 1 e$$
{% </question> %}

令 $F(x) = e^{-x} f(x)$, 有原式大于等于：

$$\int_0^1 F'(x) \mathrm dx = F(1) - F(0)$$

{% <definition title="变上限函数"> %}
定义变上限函数是：

$$F(x) \coloneqq \int_a^x f(t) \mathrm dt$$
{% </definition> %}

$F$ 连续，且在 $f$ 的所有连续点处可导并成立 $F'(x) = f(x)$，因为可以考虑：

$$F(x) - F(x_0) = f(x_0) (x - x_0) + \int_{x_0}^x [f(t) - f(x_0)] \mathrm dt$$

这个结果与 Newton-Leibniz 定理合称微积分基本定理。

{% <theorem title="换元积分"> %}
$x = \varphi(t)$ 是 $[a, b]$ 上连续可微的分段单调函数，满足 $\varphi(t) \in [A, B]$ 且 $f \in C[A, B]$，则：

$$\int_{\varphi(a)}^{\varphi(b)} f(x) \mathrm dx = \int_a^b f(\varphi(t)) \varphi'(t) \mathrm dt$$
{% </theorem> %}

使用 Newton-Leibniz 定理证明。

{% <question title="2024 P3"> %}
计算定积分：

$$\int_0^1 \frac{\ln(1+x)}{1+x^2} \mathrm{d}x$$
{% </question> %}

考虑凑 $\ln$ 上的求和，作 $x = (1 - t) / (1 + t)$ 恰有：

$$\int_{\sqrt 2 - 1}^1 \frac{\ln(1 + x)}{1 + x^2} \mathrm dx = \int_0^{\sqrt 2 - 1} \frac{\ln \frac 2 {1+t}}{1 + t^2} \mathrm dt$$

或者令 $t = \arctan x$，同理。

{% <theorem title="分部积分法"> %}
设 $u, v \in D[a, b]$ 且 $u', v' \in \mathcal R[a, b]$, 则：

$$\int_a^b u(x) \mathrm dv(x) = u(x)v(x) \Big|_a^b - \int_a^b v(x) \mathrm du(x)$$
{% </theorem> %}

使用 Newton-Leibniz 定理证明。这可以推出积分的 Young 不等式。进而有 Hölder 不等式，进而有：

{% <question title="习题课 W2 13 Minkowski 不等式"> %}
设 $f, g \in \mathcal R[a, b]$，且恒非负，则对 $p \geq 1$ 有：

$$\left(\int_a^b (f + g)^p(x) \mathrm dx\right)^{\frac 1 p} \leq \left(\int_a^b f^p(x) \mathrm dx\right)^{\frac 1 p} + \left(\int_a^b g^p(x) \mathrm dx\right)^{\frac 1 p}$$
{% </question> %}

$$
\begin{split} \int_a^b (f+g)^p(x) \mathrm dx
&= \int_a^b (f+g)^{p-1}(x) f(x) \mathrm dx + \int_a^b (f+g)^{p-1}(x) g(x) \mathrm dx \\\\
&\leq \left(\int_a^b (f+g)^p(x) \mathrm dx\right)^{\frac{p-1} p} \left(\int_a^b f^p(x) \mathrm dx\right)^{\frac 1 p} \\\\
&\phantom{=} + \left(\int_a^b (f+g)^p(x) \mathrm dx\right)^{\frac{p-1} p} \left(\int_a^b g^p(x) \mathrm dx\right)^{\frac 1 p}
\end{split}
$$

{% <theorem title="Wallis 公式"> %}
$$\frac \pi 2 = \prod_{n=1}^\infty \left(\frac{2n}{2n-1} \cdot \frac{2n}{2n+1}\right)$$
{% </theorem> %}

通过计算 $I_n = \int_0^{\pi/2} \sin^n x \mathrm dx$ 奇数与偶数项的递推公式并夹逼。

{% <note> %}
当我们说 $\int_0^1 \sin \frac 1 x \mathrm dx$ 时，实际上是指 $\int_0^1 f(x) \mathrm dx$, 其中：

$$
f(x) = \begin{cases}
	\sin \frac 1 x & x \neq 0 \cr
	0 & x = 0
\end{cases}
$$
{% </note> %}

{% <theorem title="积分中值定理"> %}
设有 $f, g \in \mathcal R[a, b]$，且 $g$ 在 $[a, b]$ 不变号，则存在 $\mu \in [\inf f, \sup f]$ 使得：

$$\int_a^b f(x) g(x) \mathrm dx = \mu \int_a^b g(x) \mathrm dx$$
{% </theorem> %}

其推论积分第一中值定理从略。

{% <question title="习题课 W3 1"> %}
设 $f \in C^1[0, 1]$, 证明存在 $\xi \in [0, 1]$ 使得：

$$\int_0^1 f(x) \mathrm dx = f(0) + \frac 1 2 f'(\xi)$$
{% </question> %}

$$
\begin{split} \int_0^1 f(x) \mathrm dx
&= \int_0^1 f(x) \mathrm d(x-1) \\\\
&= (x-1)f(x) \Big|_0^1 - \int_0^1 (x-1)f'(x) \mathrm dx \\\\
&= f(0) - f'(\xi) \int_0^1 (x-1) \mathrm dx
\end{split}
$$

{% <question title="习题课 W3 4 (1)"> %}
$$\lim_{n \to +\infty} \int_{n^2}^{n^2+n} \frac{e^{-1/x}}{\sqrt x} \mathrm dx = 1$$
{% </question> %}

重点在于想到可以用中值定理。

{% <question title="讲义例 7.5.1"> %}
设 $f \in C[0, 1]$，证明：

$$\lim_{n \to +\infty} \int_0^1 \frac{nf(x)}{1 + n^2x^2} \mathrm dx = \frac \pi 2 f(0)$$
{% </question> %}

取 $\delta$ 使得 $|f(x) - f(0)| < \varepsilon / \pi$，考虑：

$$\left|\int_0^1 \frac{n[f(x) - f(0)]}{1 + n^2x^2} \mathrm dx\right| \leq \left|\int_0^\delta \cdots \mathrm dx\right| + \left|\int_\delta^1 \cdots \mathrm dx\right|$$

{% <theorem title="积分第二中值定理"> %}
设 $g \in \mathcal R[a, b]$ 及 $f$ 在 $[a, b]$ 非负递减，则存在 $\xi \in [a, b]$ 使得：

$$\int_a^b f(x)g(x) \mathrm dx = f(a) \int_a^\xi g(x) \mathrm dx$$
{% </theorem> %}

更一般的形式是，只要求单调，则存在 $\xi$ 使得：

$$\int_a^b f(x)g(x) \mathrm dx = f(a) \int_a^\xi g(x) \mathrm dx + f(b) \int_\xi^b g(x) \mathrm dx$$

{% <theorem title="广义分部积分公式"> %}
设 $f, g \in \mathcal R[a, b]$, 记 $F(x) = \int_a^x f(t) \mathrm dt$，$G(x) = \int_a^x g(t) \mathrm dt$, 则：

$$\int_a^b F(x)g(x) \mathrm dx = F(x)G(x) \Big|_a^b - \int_a^b G(x)f(x) \mathrm dx$$
{% </theorem> %}

用 Abel 变换。

关于积分余项此处从略。

{% <theorem title="Riemann-Lebesgue 引理"> %}
设单调函数 $f \in \mathcal R[a, b]$, 周期 $T$ 的周期函数 $g \in R[0, T]$ 满足 $\int_0^T g(x) \mathrm dx = 0$, 则：

$$\lim_{p \to +\infty} \int_a^b f(x)g(px) \mathrm dx = 0$$
{% </theorem> %}

一种证法是使用积分第二中值定理。或者，取分割（设区间上下界 $M_i, m_i$）使得 $\sum (M_i - m_i) \Delta x_i < \varepsilon / (2\sup |g|)$, 则：

$$
\begin{split} \left|\int_a^b f(x) g(px) \mathrm dx\right|
&= \left|\sum \int_{x_{i-1}}^{x_i} f(x) g(px) \mathrm dx\right| \\\\
&\leq \left|\sum \int_{x_{i-1}}^{x_i} [f(x) - m_i] g(px) \mathrm dx\right| + \left|\sum \int_{x_{i-1}}^{x_i} m_i g(px) \mathrm dx\right|
\end{split}
$$

其中后一项通过下式控制：

$$\left|\int_{x_{i-1}}^{x_i} g(px) \mathrm dx\right| = \left|\frac 1 p \int_{px_{i-1}}^{px_i} g(t) \mathrm dt\right| \leq \frac{T\sup |g|} p$$

{% <note> %}
关于定积分在几何学中的应用，诉诸直观即可知常见的长度、面积、体积如何计算。关于参数曲线、参数曲面可见[几何Ⅱ笔记](@/posts/geometry_2_midterm.md)。
{% </note> %}

## 广义积分
### 无穷积分
无穷积分是用极限定义的，需注意只有对任意 $c$ 收敛且值相同时才有：

$$\int_{-\infty}^{+\infty} f(x) \mathrm{d}x = \int_{-\infty}^c f(x) \mathrm{d}x + \int_c^{+\infty} f(x) \mathrm{d}x$$

而 $\lim_{a \to +\infty} \int_{-a}^a f(x) \mathrm{d}x$ 是另一种东西（Cauchy 主值积分）。

Cauchy 准则、比较判别法及其极限形式、推广的 Newton-Leibniz 公式略去。推广的 Newton-Leibniz 公式对应给出推广的分部积分法、换元法。

{% <question title="2024 P4"> %}
$f(x)$ 以 $T$ 为周期，且可积，证明：

$$\lim_{n \to +\infty} n\int_n^{+\infty} \frac{f(x)}{x^2} \mathrm dx = \frac 1 T \int_0^T f(x) \mathrm dx$$
{% </question> %}

记右式为 $A$，则由周期性有：

$$n\int_n^{+\infty} \frac{f(x)}{x^2} \mathrm dx = A \cdot nT \sum_{k=0}^{+\infty} \frac 1 {(n + kT)^2} + O(1/n)$$

对递减函数 $(n + Tt)^{-2}$ 使用积分比较，可得下式；由夹逼定理，所求极限即为 $A$：

$$1\leq nT \sum_{k=0}^{+\infty} \frac 1 {(n + kT)^2}\leq 1 + \frac T n$$

{% <definition title="绝对收敛"> %}
若带绝对值的下式收敛，则称原积分**绝对收敛**，收敛但不绝对收敛称**条件收敛**。

$$\int_a^{+\infty} |f(x)| \mathrm dx$$
{% </definition> %}

{% <theorem title="Dirichlet 判别法"> %}
若 $f$ 的有限积分有界，且 $g$ 单调趋于 $0$, 则下式收敛：

$$\int_a^{+\infty} f(x)g(x) \mathrm{d}x$$
{% </theorem> %}

{% <theorem title="Abel 判别法"> %}
若 $\int_a^{+\infty} f(x) \mathrm{d}x$ 收敛，且 $g$ 单调有界, 则下式收敛：

$$\int_a^{+\infty} f(x)g(x) \mathrm{d}x$$
{% </theorem> %}

这可以给出一个推论：若 $g$ 单调趋于 $0$, 则 $f(x)$ 与 $f(x)(1+g(x))$ 无穷积分的收敛性相同。这是因为：两边都可用 Abel 判别法。

{% <question title="2022 P4"> %}
讨论积分的收敛性和绝对收敛性：

$$\int_1^{+\infty} \frac{\sin x}{x^\alpha + \sin x} \mathrm{d}x$$
{% </question> %}

不妨 $\alpha > 0$, 先考察绝对收敛性，此时可用极限形式比较判别法，考察 $|\sin x| / x^\alpha$，分析易见 $\alpha > 1$ 时绝对收敛。

$$\frac{\sin x}{x^\alpha + \sin x} = \frac{\sin x}{x^\alpha} - \frac{\sin^2 x}{x^\alpha (x^\alpha + \sin x)}$$

第一项由 Dirichlet 判别法知收敛，第二项用极限形式比较判别法知 $\alpha > 1/2$ 时收敛。

{% <question title="习题课 W4 5"> %}
讨论积分的收敛性和绝对收敛性：

$$\int_1^{+\infty} \sin \left(\frac{\sin x}{x}\right) \mathrm{d}x$$

$$\int_1^{+\infty} \sin x^2 \mathrm{d}x$$
{% </question> %}

对前一式，作 Taylor 展开得下式，其中减号后面部分绝对收敛：

$$\sin \left(\frac{\sin x} x\right) = \frac{\sin x} x - \frac{\cos (\xi(x))} 6 \left(\frac{\sin x}{x}\right)^3$$

对后一式，作换元得：

$$\int_1^{+\infty} \frac{\sin t}{2\sqrt t} \mathrm dt$$

{% <note title="瑕积分"> %}
类似地可以定义瑕积分。设 $f(x)$ 在 $(a, b]$ 有定义，对 $c \in (a, b)$ 有 $f \in \mathcal R[c, b]$，但在 $a$ 附近无界（无法补充定义），若以下极限存在且有限，则称瑕积分收敛：

$$\int_a^b f(x) \mathrm dx = \lim_{c \to a_+} \int_c^b f(x) \mathrm dx$$

可以同无穷积分作讨论。有多个瑕点时需要分段考察。
{% </note> %}

### 计算示例
{% <question title="书例 10.3.2"> %}
计算积分：

$$I = \int_0^{+\infty} \frac{1}{1+x^4} \mathrm{d}x$$
{% </question> %}

$$I \stackrel {x = 1/t} = \int_0^{+\infty} \frac{t^2}{1 + t^4} \mathrm dt$$

$$2I = \int_0^{+\infty} \frac{1+x^2}{1+x^4} \mathrm dx = \int_0^{+\infty} \frac{(x-1/x)'}{(x-1/x)^2+2} \mathrm dx = \frac 1 {\sqrt 2} \arctan \frac u {\sqrt 2} \Big|_{-\infty}^{+\infty}$$

{% <question title="书例 10.3.5"> %}
计算 Euler-Poisson 积分：

$$I = \int_0^{+\infty} e^{-x^2} \mathrm{d}x$$
{% </question> %}

对下式各项乘以 $\sqrt n$，中间一项换元后恰为 $I$；两侧由 Wallis 相关积分的递推公式与渐近关系都趋于 $\sqrt\pi/2$，从而由夹逼定理得到结果。

$$\int_0^1 (1-x^2)^n \mathrm dx \leq \int_0^{+\infty} e^{-nx^2} \mathrm dx \leq \int_0^{+\infty} \frac 1 {(1+x^2)^n} \mathrm dx$$

{% <question title="书例 10.3.6"> %}
计算积分：

$$I = \int_0^{+\infty} \frac{\sin^2 x}{x^2} \mathrm{d}x$$
{% </question> %}

$$\int_0^{\pi/2} \frac{\sin (2n+1)x}{\sin x} \mathrm dx = \int_0^{\pi/2} (1 + 2\cos 2x + \cdots + 2\cos 2nx) \mathrm dx = \frac \pi 2$$

通过分部积分知：

$$\int_0^{+\infty} \frac{\sin x} x \mathrm dx = \int_0^{+\infty} \frac{\sin^2 x}{x^2} \mathrm dx$$

我们考察前者，其等于：

$$
\begin{split} \lim_{n \to +\infty, n \text{ odd}} \int_0^{n\pi/2} \frac{\sin x} x \mathrm dx
&= \lim_{n \to +\infty, n \text{ odd}} \int_0^{\pi/2} \frac{\sin nx} x \mathrm dx \\\\
&= \lim_{n \to +\infty, n \text{ odd}} \int_0^{\pi/2} \frac{\sin nx}{\sin x} \mathrm dx \\\\
&\phantom{=} + \lim_{n \to +\infty, n \text{ odd}} \int_0^{\pi/2} \sin nx \left(\frac 1 x - \frac 1 {\sin x}\right) \mathrm dx \\\\
&= \frac \pi 2 + 0
\end{split}
$$

{% <question title="书例 10.3.8"> %}
函数 $f$ 满足对 $0 < a < b$ 均有 $\int_a^b f(x) / x \mathrm dx$ 存在，且 $\lim_{x \to 0^+} f(x) = L$，$\lim_{x \to +\infty} f(x) = M$，求 Frullani 积分：

$$I = \int_0^{+\infty} \frac{f(\alpha x) - f(\beta x)}{x} \mathrm dx \quad (\alpha, \beta > 0)$$
{% </question> %}

$$
\begin{split} \int_a^b \frac{f(\alpha x) - f(\beta x)} x \mathrm dx
&= \int_{a\alpha}^{b\alpha} \frac{f(y)} y \mathrm dy - \int_{a\beta}^{b\beta} \frac{f(y)} y \mathrm dy \\\\
&= \int_{b\beta}^{b\alpha} \frac{f(y)} y \mathrm dy - \int_{a\beta}^{a\alpha} \frac{f(y)} y \mathrm dy
\end{split}
$$

使用积分第一中值定理，然后求极限。

## 数项级数
### 正项级数
默认此节中定理都加上正项级数要求。

{% <theorem title="结论"> %}
若 $\\{a_n\\}$ 递减，且 $\sum a_n$ 收敛，则 $\lim na_n = 0$.
{% </theorem> %}

用 Cauchy 准则即可。

比较判别法、比值判别法、根式判别法从略。

{% <theorem title="Raabe 判别法"> %}
1. 若 $\varliminf n(\frac{a_n}{a_{n+1}}-1) > 1$ 则 $\sum a_n$ 收敛
2. 若 $\varlimsup n(\frac{a_n}{a_{n+1}}-1) < 1$ 则 $\sum a_n$ 发散
{% </theorem> %}

采用 $1 / n^p$ 为对标级数，使用比较判别法。若希望更精细，对标级数也可选取 $1 / (n\ln^p n)$, $1 / (n\ln n (\ln \ln n)^p)$ 等。

{% <theorem title="积分判别法"> %}
$f$ 在 $[1, +\infty)$ 上单调下降趋于 $0$ 且 $a_n = f(n)$, 则 $\sum_{n=1}^{+\infty} a_n$ 与 $\int_1^{+\infty} f(x) \mathrm{d}x$ 敛散性相同。
{% </theorem> %}

{% <theorem title="Abel-Dini 定理"> %}
1. $\sum a_n$ 收敛，则 $\sum a_n/T_n^{1+\alpha}$ 收敛的充要条件是 $\alpha < 0$，其中 $T_n$ 是指余式和 $a_n + a_{n+1} + \cdots$
2. $\sum a_n$ 发散，则 $\sum a_n/S_n^{1+\alpha}$ 收敛的充要条件是 $\alpha > 0$，其中 $S_n$ 是部分和
{% </theorem> %}

对于第二点，一侧用积分判别法，一侧用 Cauchy 准则。

### 任意项级数
Leibniz 判别法从略。Dirichlet 与 Abel 判别法类似无穷积分的结论。Abel 判别法推论也成立。

可以把相同符号的相邻项括在一起。

{% <question> %}
讨论交错级数的收敛性和绝对收敛性：

$$\sum_{n=2}^{+\infty} \frac{(-1)^n}{n^p (\ln n)^q}$$
{% </question> %}

$$
\begin{cases}
p<0 & \text{发散} \cr
p=0 & \begin{cases} q\leq 0 & \text{发散} \cr q>0 & \text{条件收敛} \end{cases} \cr
0<p<1 & \text{条件收敛} \cr
p=1 & \begin{cases} q\leq 1 & \text{条件收敛} \cr q>1 & \text{绝对收敛} \end{cases} \cr
p>1 & \text{绝对收敛}
\end{cases}
$$

{% <question title="2024 P2"> %}
讨论级数的敛散性和绝对敛散性：

$$\sum_{n=2}^{+\infty} \frac{(-1)^n (n+1)^2 \arctan \sqrt{n}}{n^2 (n+(-1)^n)^p}$$
{% </question> %}

绝对敛散性是容易讨论的。使用比较判别法，转为讨论 $\sum_{n=2}^{+\infty} \pi / 2n^p$ 敛散性使用熟知结论。

使用 Abel 判别法推论，题可被简化为 $\sum_{n=2}^{+\infty} (-1)^n / (n+(-1)^n)^p$ 敛散性，即 $\sum_{n=2}^{+\infty} \(-1)^{n-1} / n^p$ 敛散性, 用 Leibniz 判别法即可。

### 级数重排
有界重排（$|\sigma(n) - n|$ 有界）不会改变敛散性和值。对无界重排我们有：

{% <theorem title="Riemann 重排定理"> %}
若 $\sum_{n=1}^\infty a_n$ 收敛但不绝对收敛，则可以将它重新排列，使之收敛到预先指定的扩展实数系中的 $\alpha$.
{% </theorem> %}

令非负项按顺序排列是 $\\{x_n\\}$，负项按顺序排列是 $\\{y_n\\}$，则有 $\lim_{n\to\infty} x_n = \lim_{n\to\infty} y_n = 0$ 及 $\sum_{n=1}^\infty x_n = +\infty$，$\sum_{n=1}^\infty y_n = -\infty$.

对 $\alpha\in\R$，我们这样构造新序列：先按顺序填入非负项直到 $\geq \alpha$，再按顺序填入负项直到 $\leq \alpha$，重复进行此操作。

对 $\alpha=+\infty$，我们先按顺序填入非负项直到 $\geq 1$，然后填入一个负项，再按顺序填入非负项直到 $\geq 2$，依此类推[^infinite-ball-problem]；$\alpha=-\infty$ 的方法类似。

---

$\sum_{n=1}^{+\infty} a_n$ 与 $\sum_{n=1}^{+\infty} b_n$ 绝对收敛时，其乘积矩阵中元素按任何顺序构成的级数都绝对收敛。

Mertens 定理从略。

{% <question title="2024 P5"> %}
1. 将级数 $\sum_{n=1}^{+\infty} \frac{(-1)^{n+1}}{n}$ 重排，使其值为 $\ln 6$
2. 级数 $\sum_{n=1}^{+\infty} a_n, \sum_{n=1}^{+\infty} b_n$ 收敛，令 Cauchy 乘积级数 $c_n = \sum_{j+k = n+1} a_j b_k$，正方形乘积 $\sum_{i=1}^n d_i = \sum_{i=1}^{n} a_i \sum_{i=1}^n b_i$，证明：$\sum_{n=1}^{+\infty} c_n$ 收敛的充要条件是：

$$\lim_{n \to +\infty} \left(\sum_{i=1}^n d_i - \sum_{i=1}^n c_i\right) = 0$$
{% </question> %}

对第一问我们证明引理：如果依次选取，每次取 $p$ 个正项 $q$ 个负项，则和为：

$$\ln 2 + \frac 1 2 \ln \frac p q$$

对第二问只需必要性，即 Abel 定理。一种证明是用 Stolz 和 Toeplitz，令对应的部分和 $A_i, B_i, C_i$，有：

$$
\begin{split} \lim_{n \to \infty} C_n
&= \lim_{n \to \infty} \frac{C_1 + \cdots + C_n} n \\\\
&= \lim_{n \to \infty} \frac{A_1B_n + \cdots A_nB_1} n \\\\
&= \lim_{n \to \infty} A_n \lim_{n \to \infty} B_n
\end{split}
$$

另一种是给 $a_n, b_n$ 配 $x^n$ 考察幂级数，幂级数是下半学期的内容，此处从略。

{% <definition title="无穷乘积"> %}
用极限定义。注意积为 $0$ 时定义为发散。
{% </definition> %}

在 $a_n > -1$ 时 $\prod (1+a_n)$ 收敛当且仅当 $\sum \ln (1+a_n)$ 收敛。

{% <question title="2022 P6"> %}
1. 请给出 $\sum_{n=1}^\infty a_n$ 发散而 $\prod_{n=1}^\infty (1+a_n)$ 收敛的一个实例
2. 请尝试给出这样的 $a_n$ 的一般表达式并说明理由
{% </question> %}

考虑 $\ln (1 + x) = x - \frac 1 2 x^2 + o(x^2)$，一个想法是：

$$
\begin{align*}
a_{2n} &= \frac 1 {n^\alpha} + o\left(\frac 1 {n^{2\alpha}}\right) \\\\
a_{2n+1} &= -\frac 1 {n^\alpha} + \frac 1 {n^{2\alpha}} + o\left(\frac{1}{n^{2\alpha}}\right)
\end{align*}
$$

---

[^infinite-ball-problem]: 这让我想到一个佯谬：房间里有一个罐子，第 $k$ 次往里面放入 $m > 1$ 个有编号（编号为 $(k-1)m + 1, \dots, km$）的小球，然后取出编号为 $k$ 的小球。假设第一次用时 $t$，之后每次用时是上一次的一半，则经过 $2t$ 时间后的结果是什么？一方面，从数量上看应该罐子中有无穷多个小球；与此同时，任何一个有编号的小球都应该在某一刻被取出了。这意味着不能交换集合取极限与计算基数两个操作。
