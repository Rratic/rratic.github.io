+++
title = "机器学习（五）：生成模型与扩散模型"
date = 2026-12-18

[extra]
math = true

[taxonomies]
categories = ["计算机"]
+++

对应于[教师 Lecture Notes](https://leiwu0.github.io/courses/mi2ml/index.html) 的 Lecture 10, 11.

<!-- more -->

## 生成模型
分布学习（Distribution Learning）的一般目标是，对 $\\{x_i\\}_{i=1}^n \sim \rho^\ast$，从中学习一个好的近似，一种基础任务是密度估计，我们之前在[无监督学习](@/posts/machine_learning_2.md)中讨论过，另一种就是生成模型。

### 基于能量的模型
Energy-based Model 的密度表达方式是，设 $V_\theta: \mathcal X \to \R$ 是带参数的潜在能量函数，取相应的 Gibbs 分布：

$$p_\theta(x) = \frac{e^{-V_\theta(x)}}{Z_\theta \coloneqq \int e^{-V_\theta(x)} \mathrm dx}$$

这样一来，学习分布的问题转化成了学习能量函数的问题。可以使用 Markov Chain Monte Carlo (MCMC) 方法从 $p_\theta$ 采样，但这在高维时可能非常慢。

### 基于变换的模型
设 $Q$ 是某个简单分布（如 $Q = \mathcal N(0, I_D)$ 或 $\mathrm{Unit}([0, 1]^D)$），$Z \sim Q$，设某个变换 $G: \R^D \to \R^d$，那么用它生成某个 push-forward 分布 $P$：

$$P = \mathrm{Law}(X), \quad X = G_\theta(Z)$$

学习分布的问题转化成了学习变换 $G$ 的问题，我们可以用神经网络来参数化它。

我们可能选取 $D \ll d$，此时 $P$ 是退化的，也就是集中在一个 $D$ 维子流形上：

$$\mathrm{Supp}(P) = \mathrm{Range}(G)$$

如果 $d = D$，那么 $X$ 的密度函数是：

$$P(x) = Q(G^{-1}(x)) |\det (\nabla G^{-1}(x))|$$

这是因为我们可以选取一个测试函数 $h$，然后推导：

$$
\begin{split} \int h(x) P(x) \mathrm dx
&= \int h(G(z)) Q(z) \mathrm dz \\\\
&= \int h(y) Q(G^{-1}(y)) \frac{\mathrm dz}{\mathrm dy} \mathrm dy \\\\
&= \int h(y) Q(G^{-1}(y)) |\det (\nabla G^{-1}(y))| \mathrm dy
\end{split}
$$

### 基于流的模型
我们希望构造出来的 $G$ 使得 $G^{-1}(x)$ 与 $\nabla G^{-1}(x)$ 能被高效计算。Flow-based Model 将 $G_\theta: \R^d \to \R^d$ 构造为：

$$G_\theta = f_{w_k} \circ \cdots \circ f_{w_1}$$

$$\log |\det \nabla_z G_\theta(z)| = \sum_{t=0}^{L-1} \log |\nabla f_{w_t}(z_{t-1})|$$

我们希望降低 $|\det \nabla f_w|$ 的计算成本，产生了许多变体，如 Normalizing flow、NICE、Real-NVP、Masked autogressive flow、Inverse autogressive flow、Continuous normalizing flow 等，如 NICE 与 Real-NVP 将 $\nabla f_w$ 变成下三角阵，这里略去。

### 损失函数的选择
我们希望用一个函数 $L(P, P^\ast)$ 衡量两个分布的区别，并期望 $\min_\theta L(P_\theta, P^\ast)$，但我们只能做的是：

$$
\min_\theta L(P_\theta, \hat P_n) + \lambda_n R(\theta) \\\\
\hat P_n(x) = \frac 1 n \sum_{i=1}^n \delta(x - x_i)
$$

$L$ 的选取是非常非平凡的。朴素的想法是用 $L^p$ 距离，但我们只有样本 $x_1, \dots, x_n$，无法进行：

$$\int |P_\theta(x) - \hat P_n(x)|^p \mathrm dx$$

在 $P_\theta$ 有密度函数时，Strong Form 等价于最大化似然，是：

$$
\begin{split} \mathrm{KL}(\hat P_n || P_\theta)
&= \int \log \frac{\hat P_n(x)}{P_\theta(x)} \mathrm d\hat P_n(x) \\\\
&= C - \mathbb E_{\hat P_n(x)} [\log P_\theta(x)] \\\\
&= C - \frac 1 n \sum_{i=1}^n \log P_\theta(x_i)
\end{split}
$$

Weak Form 是准备一组测试函数的集合 $\mathcal F$，计算：

$$L(P, P') = \sup_{f \in \mathcal F} (\mathbb E_P[f] - \mathbb E_{P'}[f])$$

$\mathcal F$ 有许多选择，如：
- $\set{x, x^2, x^3, \dots}$
- $\set{\lVert f \rVert_{L^\infty} \leq 1}$
- $\set{\lVert f \rVert_{\mathrm{Lip}} \leq 1}$
- 再生 Hilbert 空间中的单位球
- 有特定约束的神经网络

损失函数的选择与模型基于能量/变换的选择的不同组合可以导出不同的模型。

### 生成对抗网络
Generative Adversarial Network (GAN) 使用弱形式的 Jensen-Shannon 散度（对称化的 KL 散度）：

$$
\begin{split} \mathrm{JS}(P, P')
&= \frac 1 2 D_{\mathrm{KL}}\left(P || \frac{P + P'} 2\right) + \frac 1 2 D_{\mathrm{KL}}\left(P' || \frac{P + P'} 2\right) \\\\
&= \sup_q (\mathbb E_P[\log q(x)] + \mathbb E_{P'}[\log q(x)])
\end{split}
$$

其中的 $q$ 是 $\R^d \to [0, 1]$ 的可测函数。将它重命名成 $D$，使用神经网络，我们建立的是：

$$L(P, P') = \sup_D (\mathbb E_P[\log (1 - D(x))] + \mathbb E_{P'}[\log D(x)])$$

考虑生成模型 $P = G\\#Q$，那么就变成了最小化最大值问题。GAN 的动机是，假设有 Discriminator 与 Generator 两者之间的博弈，前者区分虚假与真实信息，后者生成与真实数据无法区分的数据。

### 生成模型的评估
生成模型的评估是比较困难的。人类评估、Wasserstein $W_2$ metric、Frechet inception distance 等是弱的度量；对数似然、Inception score 是强的度量。

## 扩散模型
### 扩散过程
物理上，墨水在水中扩散，是因为墨水分子与水分子不断碰撞，可以建模为：

$$
\xi_k \stackrel{\text{iid}} \sim \mathcal N(0, 1) \\\\
x_{k+1} = x_k + \sqrt \eta \xi_k
$$

连续化之后 $X_t \sim \mathcal N(X_0, t)$，我们称 $B_t \coloneqq X_t - X_0$ 是 Brownian 运动，其满足（第二个性质是 Einstein 最先推导出的）：

$$\mathbb E[B_t] = 0, \quad \mathbb E[B_t^2] = t$$

其中可以注意到，扩散是无记忆的；如果墨水分子较大，可能成为 subdiffusion，右侧变为 $t^{0.3}$ 等值。

可以添加一个外场 $f(x, t)$，得到的一般的扩散过程是：

$$x_{t + \eta} - x_t = \underbrace{f(x_t, t) \eta} _{\text{drift}} + \underbrace{\sigma(x_t, t) \sqrt \eta \xi_t} _{\text{diffusion}}$$

令 $\eta \to 0$，得到对应的随机微分方程：

$$\mathrm dx_t = f(x_t, t) \mathrm dt + \sigma(x_t, t) \mathrm dB_t$$

关于 Langevin dynamics 等略去。

### 扩散模型
在扩散模型中，我们逐渐给数据样本注入噪声，直到它成为完全的 Gauss 噪声，这是前向的过程。而后模型学习一个（概率的）反向过程，将噪声还原成数据样本。

相较 GAN、flow、VAE，扩散模型中有已知的前向噪声过程，从而提供了有信息的中间层。那么核心的问题是如何设计合适的前向扩散过程及如何充分应用这个前向扩散来有效学习反向过程。

Denoising Diffusion Probabilistic Models (DDPM) 选择了保持方差的前向扩散过程：

$$x_{k+1} = \sqrt{1 - \beta_k} x_k + \sqrt{\beta_k} \xi_k$$

### 得分匹配
反向 SDE 的关键量是得分函数 $\nabla_x \log p(\cdot, \cdot): \R^d \to [0, T] \to \R^d$，使用神经网络 $s_\theta$ 去建模，我们的训练目标是：

$$
L_t(\theta) = \mathbb E_{x \sim p_t} [\lVert s_\theta(x, t) - \nabla_x \log p(x, t) \rVert^2] \\\\
\min_\theta L(\theta) \coloneqq \mathbb E_{t \sim \pi} [L_t(\theta)]
$$

可以使用 log-derivative trick 将式子展开成：

$$
\begin{split} L_t(\theta)
&= \mathbb E_{x \sim p_t} [\lVert s_\theta(x, t) - \nabla_x \log p(x, t) \rVert^2] \\\\
&= \mathbb E_{p_t} \lVert s_\theta(x, t) \rVert^2 + \mathbb E_{p_t} \lVert \nabla_x \log p(x, t) \rVert^2 - 2\mathbb E_{p_t} \braket{s_\theta(x, t), \nabla_x \log p(x, t)} \\\\
&= \mathbb E_{p_t} \lVert s_\theta(x, t) \rVert^2 + \mathbb E_{p_t} \lVert \nabla_x \log p(x, t) \rVert^2 + 2\mathbb E_{p_t} [\nabla_x \cdot s_\theta(x, t)]
\end{split}
$$

### 可控生成
可控生成可以建模为从 $p(x|y)$ 中采样，其中 $y$ 表示控制因子。Bayes 公式对应给出：

$$\nabla_x \log p(x|y) = \nabla_x \log P(y|x) + \nabla_x \log P(x)$$
