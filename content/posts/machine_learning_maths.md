+++
title = "机器学习理论中的数学基础"
date = 2026-11-25

[extra]
math = true

[taxonomies]
categories = ["数学"]
+++

定义矩阵 $A$ 的 $1$-范数是 $\max_j \sum |a_{ij}|$，对于 $n \times 1$ 维，这就是向量的 $1$-范数。矩阵 $A$ 的 $2$-范数是最大奇异值，也就是 $\sqrt{\lambda_{\text{max}} (A^\top A)}$，对于 $n \times 1$ 维，这就是向量的 $2$-范数（即默认的范数）。

定义矩阵 $A$ 的 Frobenius 范数是 $\sqrt{\mathrm{tr}(A^\top A)}$，对于方阵这就是特征值的平方和的平方根；对于 $n \times 1$ 维，这和 $2$-范数是一致的。

对于 $A, B \in F^{n \times m}$，定义其 **Hadamard 积** $A \odot B$ 是指逐点的乘积。

定义向量化算子 $\mathrm{vec}$ 将 $n \times m$ 的矩阵转成 $nm \times 1$ 的矩阵，则有：

$$\mathrm{vec}(A \odot B) = \mathrm{diag}(\mathrm{vec}(A)) \cdot \mathrm{vec}(B)$$

对于 $A \in F^{n \times m}$ 与 $B \in F^{s \times t}$，定义是 **Kronecker 积** $A \otimes B$ 是 $ns \times mt$ 维的：

$$
\begin{pmatrix}
    a_{11}B & \cdots & a_{1n}B \\\\
    \vdots & \ddots & \vdots \\\\
    a_{n1}B & \cdots & a_{nn}B
\end{pmatrix}
$$

---

经常需要对矩阵乘法组成的式子求梯度。只考虑实矩阵与 $\beta \in \R^{d \times 1}$，$f(\beta) \in \R^{n \times m}$，这里采取分母布局，**约定** $\grad_\beta f$ 是 $d \times (nm)$ 维的，满足 $\dd(\mathrm{vec}(f)) = (\grad_\beta A)^\top \dd \beta$，其中 $\mathrm{vec}$ 是指将 $n \times m$ 维摊平成 $nm \times 1$ 维。

通常使用微分来计算较为清晰。考虑 $\norm{\beta}^2$，有：

$$
\begin{split} \dd \norm{\beta}^2
&= \dd \beta^\top \beta \\\\
&= (\dd \beta^\top) \beta + \beta^\top (\dd \beta) \\\\
&= (\dd \beta)^\top \beta + \beta^\top (\dd \beta) \\\\
&= (\beta^\top (\dd \beta))^\top + \beta^\top (\dd \beta) \\\\
&= 2\beta^\top (\dd \beta)
\end{split}
$$

故有 $\grad_\beta \norm{\beta}^2 = 2\beta$ 成立。如果直接计算，我们总结：对于常值 $X \in \R^{n \times d}$，有 $\grad_\beta (X\beta) = X^\top$；对于 $X \in \R^{n \times m}$ 有 $(\grad _\beta (X^\top)) _{k, i, j} = (\grad _\beta X) _{k, j, i}$；对 $X \in \R^{n \times m}, Y \in \R^{m \times p}$ 有：

$$\grad_\beta (XY) = (\grad_\beta X)(Y \otimes I_n) + (\grad_\beta Y)(I_p \otimes X^\top)$$

对 $X \in \R^{n \times m}$，函数 $f$ 逐点作用，有：

$$\grad_\beta f(X) = (\grad_\beta X) \cdot \mathrm{diag}(\mathrm{vec}(f'(X)))$$

---

对于矩阵 $A \in \Complex^{m \times n}$ 及 $G \in \Complex^{n \times m}$，Moore–Penrose 方程是以下四个方程：

$$
\begin{cases}
    AGA = A \\\\
    GAG = G \\\\
    (AG)^\dagger = AG \\\\
    (GA)^\dagger = GA
\end{cases}
$$

若 $G$ 满足全部四个方程，称它是 $A$ 的 **Moore–Penrose 广义逆**，记作 $A^+$；其它情况按满足方程编号记作 $A^{(1)}, A^{(1, 2)}$ 等。

对于 $A$ 行满秩（必有 $m \leq n$），$AA^\dagger$ 有逆，$A^\dagger (AA^\dagger)^{-1}$ 即是一个 Moore–Penrose 广义逆。

{% <theorem> %}
对于行满秩的 $X \in \R^{n \times d}$，$\min_{\beta} \norm{\beta}_2 \text{ s.t. } X\beta = y$ 的解是 $X^+ y$.
{% </theorem> %}

用 Lagrange 乘子法，考虑的是：

$$L(\beta, \lambda) = \frac 1 2 \beta^\top \beta - \lambda^\top (X\beta - y)$$

$\grad_\beta L = 0$ 给出 $\beta = X^\top \lambda$，代入得 $XX^\top \lambda = y$，从而 $\lambda = (XX^\top)^{-1} y$，即 $\beta = X^+ y$.

---

定义一个函数 $k(x, y)$ 是半正定（PSD）的，如果对有限集 $\set{\alpha_1, \dots, \alpha_n}$，和 $\sum_{i, j = 1}^n \alpha_i \alpha_j k(x_i, x_j)$ 总是非负的，也就是说取 $n$ 行及对应的列，矩阵半正定。这等价于它可以写成 $\braket{\phi(x), \phi(y)}$.

{% <theorem title="Schur 乘积定理"> %}
对半正定矩阵 $A, B$，有 $A \odot B$ 半正定。
{% </theorem> %}

设 $A_{ij} = \braket{u_i, u_j}$，$B_{ij} = \braket{v_i, v_j}$，则有 $(A \odot B)_{ij} = \braket{u_i \otimes v_i, u_j \otimes u_j}$.

{% <theorem title="下降引理"> %}
对于 $L$-光滑函数 $f$ 有：

$$f(y) \leq f(x) + \braket{\grad f(x), y - x} + \frac L 2 \norm{y - x}^2$$
{% </theorem> %}

$$
\begin{split} f(y) - f(x)
&= \int_0^1 \braket{\grad f(x + t(y - x)), y - x} \dd t \\\\
&= \int_0^1 \braket{\grad f(x), y - x} \dd t + \int_0^1 \braket{\grad f(x + t(y - x)) - \grad f(x), y - x} \\\\
&\leq \braket{\grad f(x), y - x} + \frac L 2 \norm{y - x}^2
\end{split}
$$

分析梯度下降的收敛性时常用 Telescoping Sum，其实就是裂项法。对于随机梯度下降，可以先推导成 $\Exp[f(x_{t+1}) | x_t] = C \cdot f(x_t) + \cdots$ 再两边取期望。
