+++
title = "《分析哲学概论》复习笔记"
date = 2026-12-16
updated = 2026-12-23

[extra]
math = true
tikzcd = true

[taxonomies]
categories = ["哲学"]
+++

本文为学习Ⅰ类通识课“分析哲学概论”的笔记。一学期的主要内容是语言哲学的主线与一点点心灵哲学与知识论。选择此课程一是为了让自己改变些许对哲学的偏见，二是体感上相比其它哲学领域更偏好于分析哲学，同时一定程度上也是[逻辑导论](@/posts/logic_1.md)课程的承接（这在课程中的痕迹较少，但还是可以窥见 Kaplan *Demonstratives* 中对二阶段理论建立形式系统等蛛丝马迹）。

<!-- more -->

<style>
blockquote em {
    font-style: normal;
    text-decoration: underline;
}
</style>

想要精准刻画什么是分析哲学比较困难（“分析哲学作为一种解释意义上的历史（‘An interpretive history’），其统一性也许只是错觉（‘illusion of unity’）”）。其大概分支有语言哲学（philosophy of language）、形而上学（metaphysics）、心灵/心智哲学（philosophy of mind）、知识论/认识论（theory of knowledge / epistemology）、哲学逻辑（philosophical logic）、伦理学（ethics）、政治哲学（political philosophy）、美学（aesthetics）等。

其大致是在：提出最普遍性/一般性/关于最根本对象的问题；探求合理信念之间的关系；检验合理信念的根据；而后形成合理的、融贯的（coherent）、一致的（consistent）、可辩护的（justifiable）信念系统。因此，其中一个重要特征是重视常识。

## Frege 论涵义与指称
### 语言哲学
语言大概是：有能力的使用者知道并使用的符号体系（a system of symbols, which competent speakers/users know and use）。

语言哲学关心：**语义**（meaning/semantics）、**语用**（linguistic uses/pragmatics）如反讽现象、**语力**（linguistic forces/performances）如某人声称渴时用“桌子上有一瓶水”表达许可、规范性（normativity）、规则（rules）等。

先来区分几个重要的术语：
- **类型**（type）的实例称为**殊例**（token），如“The cat is on the mat”有 6 个 word token，5 个 word type
- **使用**（use）与**提及**（mention）：提及某表达是讨论该表达本身，如“‘Is’ is a verb”
- **元语言**（meta-language）是用来讨论**对象语言**（object language）的语言，作出此区分就可解决说谎者佯谬
- **句子**（sentence）是语言系统中的物理序列，**陈述/断言/话语**（statement/assertion/utterance）是特定时间特定地点进行的一个人类行为；**命题**（proposition）是句子的语义内容；我们说：
> When a person utters/asserts a sentence, she/he thereby make a statement.

### 涵义
我们观察到：一些假的句子可以被理解，因此我们要区分真值、真值条件与陈述的验证。

另有一些基本的观察：某些记号构成的串是有意义的句子；有意义的句子有有意义的部分；有意义的句子有特别的意义（“mean something in particular”）；有能力的语言使用者能够不费力、瞬间地理解许多该语言的句子。

Locke 认为，语言是为了表达思想的外在可感知记号（涵义的观念理论[^idea-theory-of-meaning]）：

> Man, though he have great variety of *thoughts*, ... yet they are all within his own breast, invisible, and hidden from others, ... The comfort and advantage of society not being to be had without *communication of thoughts*, it was necessary, that man should find out *some external sensible signs*, whereby those *invisible ideas*, which his thoughts are made up of, might be made known to others.

然而观念是私人、不可见的，这无法解释不同人可以用语言交流的问题。

The Referential Theory 认为，
- linguistic expressions have the meanings they do because they stand for things
- what they mean is what they stand for

然而，其在辖域上有“不存在的事物”、组合关系、无穷倒退问题、一些名词副词自身不代表特定事物的反驳；无法同时解释有意义的句子成分和看似句子却无意义/不合语法的符号串；有 Frege 之谜的反驳。

### Frege 之谜
我们知道晨星（Phosphorus）与昏星（Hesperus）说的是一个东西，即金星。于是可以考虑以下命题对比：

| $a = b$ | $a = a$ |
| :-----: | :-----: |
| 晨星是昏星 | 晨星是晨星 |
| 点 $B$ 等于点 $A$ | 点 $B$ 等于点 $B$ |
| 线 $a, b$ 交点等于线 $b, c$ 交点 | 线 $a, b$ 交点等于线 $a, b$ 交点 |

这里我们区分内涵内容（intensional content）与外延内容（extensional content），前者大致是“决定其外延的方式”[^intensional-content]，后者是在真实世界中对应的对象/集合/真值。

如此，形如 $a = b$ 的命题是有信息量、有认知价值、后验的；而同一性/等同性（identity/equality）命题反之。如果同一性/等同性只是对象与自身的关系，那么在 $a = b$ 为真的前提下，无法解释为什么 $a = b$ 比 $a = a$ 认知价值更高。而如果同一性/等同性只是名称/对象的标记的关系，则无法解释为什么有 $a = b$ 是具有认知价值的。由此提出一个双层的理论。

### 涵义与指称
Frege 的意义理论中，一个符号有两层语义因素：
- **指称**（reference/Bedeutung）是该符号所指向的对象（referent/object）
- **涵义**（sense/Sinn）中包含关于指称对象的呈现模式（the mode of presentation）

所以可以画关系为：

$$
\begin{tikzcd}
\substack{\text{单称词项} \\\\ \text{singular term}}
\arrow[r, "\text{表达}", "\text{expresses}"']
\arrow[rd, bend right, sloped, "\text{指涉}", "\text{denotes}"'] &
\substack{\text{涵义} \\\\ \text{sense}} \arrow[d, "\text{决定 determines}"] \\\\
& \substack{\text{指称物} \\\\ \text{reference}}
\end{tikzcd}
$$

其中 Frege 本人对指涉的用词是指称（refer），这有直接从单称词项到指称物的嫌疑，因此现代更标准化的使用方式是**指涉**（denotes）。然而这一用词有倾向外延主义语义学之嫌，因此也有用中性的代表（stand for）、标示/指称（designate）。

这里的“呈现模式”不应简单理解为一个人脑中的图像或观念。John Perry 将它解释为一种内涵性的函数或规则：给定某些参数，通过某种方式确定一个对象，如几何中，“$a$ 与 $b$ 的交点”是一种确定点的规则。

### 专名与单称词项
Frege 关于**专名**（proper name）术语的使用是：

>  “By ‘*sign*’ and ‘*name*’ I have here understood any designation representing a proper name, which thus *has as its reference a definite object* (this word taken in the widest range), but *not a concept or a relation*, which shall be discussed further in another article. The designation of a single object can also consist of several words or other signs. For brevity, let every such designation be called a proper name.”

即，整体上指称一个确定对象的表达式。

**单称词项**包括：
- 专名，如“Jane”、“Winston Churchill”、“3”
- 限定摹状词，如“the Queen of England”、“the cat on the mat”
- 人称代词，如“you”、“she”
- 指示代词，如“this”、“that”
- 复杂指示语，如“this book”、“that table”
- ……

在日常语言中（定义个人语型（idiolect）：由一个人或一个群体使用的语言），对于“亚里士多德”之类的真正专名，人们对它的涵义的理解会出现分歧，如有人理解为“柏拉图的学生和亚历山大大帝的老师”，另一人理解为“出生于斯塔吉拉的亚历山大大帝的老师”；只要指称保持同一，涵义上的这些分歧是可以允许的（但严格的科学语言中应避免，理想语言中不应出现）。

涵义与知识状态也有联系：熟悉相关语言的人可以把握专名的涵义，但这只照亮了指称对象的一个方面，关于对象的完备知识要求能够直接说出给定的涵义是否属于它，而这是永远无法达到的。

合语法的、代表专名的表达式总是有涵义，但涵义不一定有指称，如“收敛最慢的级数”、“以太”。

### 与观念之别
观念（idea）是个人心理中的内部图像（internal image），而不是涵义。Frege 使用望远镜的类比：观念是心灵中的；涵义是呈现在望远镜目镜上的图像；指称物是天体本身。

与 Locke 的观念理论相比，Frege 的理论中同一个涵义可以被不同人把握，于是有了公共、可交流的思想内容。

一个观念主义者/怀疑论者可能反驳：在说“月亮”时，如何知道名称“月亮”有指称物？Frege 的回应是，我们说“月亮”并不是想谈月亮的观念，而是预先假设了一个指称物存在。我们说“月亮比地球小”而不是“我的月亮观念比我的地球观念小”。

### 陈述句
一个完整的陈述句包含一个**思想**（thought）。如果把句中一个词替换为指称相同、涵义不同的词，句子的指称不会变，故思想应当是句子的涵义。

一些陈述句有真值，此时句子的指称就是这个真值。而 Frege 理论中陈述句也可能出现真值空缺（truth-value gap），这可能来自于：无指称的单称词（“现任法国国王是秃头”，但没有现任法国国王）、范畴错误、前提未满足、歧义与含混等。

这会产生奇怪的后果：所有真句在指称层面完全相同，所有假句也完全相同。故而我们不能只关心指称。

判断（judgement）可以理解为从思想到真值的推进。

### 组合性原则
我们给出三种组合性：
- 指称的组合性：句子的真值由各部分的指称（及句子的组合方式）决定
- 涵义的组合性：句子的思想由各部分的涵义（及句子的组合方式）决定
- 句法的组合性：句子的结构由各部分的句法性质（及句子的组合方式）决定

$$
\begin{tikzcd}
\substack{\text{Compositionality} \\\\ \text{of syntax}} &
\substack{\text{Singular} \\\\ \text{term}} \arrow[r, phantom, "+"] \arrow[d, Rightarrow, "\text{expresses}"] &
\text{Predicate} \arrow[r, phantom, "\to"] \arrow[d, Rightarrow, "\text{expresses}"] &
\text{Sentence} \arrow[d, Rightarrow, "\text{expresses}"] \\\\
\substack{\text{Compositionality} \\\\ \text{of sense}} &
\substack{\text{Sense of} \\\\ \text{singular term}} \arrow[r, phantom, "+"] \arrow[d, Rightarrow, "\text{determines}"] &
\substack{\text{Sense of} \\\\ \text{predicate}} \arrow[r, phantom, "\to"] \arrow[d, Rightarrow, "\text{determines}"] &
\text{Proposition} \arrow[d, Rightarrow, "\text{determines}"] \\\\
\substack{\text{Compositionality} \\\\ \text{of reference}} &
\text{Object} \arrow[r, phantom, "+"] &
\text{Extension} \arrow[r, phantom, "\to"] &
\text{Truth-value} \\\\
\end{tikzcd}
$$

### 反思
关于早期、后期 Frege 的区分，惯常、直接的涵义与指称的区分略去。

对于观点，可以采取宽容/善意原则（Principle of Charity）[^principle-of-charity]: 

{% <quote by="Humanity, principle of; Radical interpretation (Tanesini 2007, 23)"> %}
A principle to which, according to Davidson, we appeal when interpreting the words of other people. We apply charity to their pronouncements by assuming that they hold beliefs that are mostly true. Thus, we interpret other people’s words in a way that maximises truth. Thus, if one says, ‘That saucepan has a teflon coating’, and I see that the person is gesturing towards a frying pan, I would normally take that person to mean frying pan by ‘saucepan’. That is to say, I would normally apply the principle of charity and take that person to be saying something which is true.
{% </quote> %}

## Russell 的摹状词理论
### 单称词项与摹状词
Russell 认为摹状词可分为两种，**限定性摹状词**（definite description）形如“那个某某”（the so-and-so），非限定摹状词（indefinite description）形如“一个某某”（a/an F）。

注意有些限定性摹状词可能不含 `the`，如“his book”，这可改写为“the book of him”；含 `the` 的表达式不一定是摹状词，如“the Holy Roman Empire”，更应当是专名。

Russell 强调一种现实感，独角兽、金山、圆的方等“不真实的对象”不应被当作命题成分。命题“$x$ 是非真实的”只有在 $x$ 是一个摹状词时才有意义。这样，“独角兽不存在”句子有意义且为真，断言不存在满足“独角兽”描述条件的对象，而不是谈论一个叫“独角兽”的对象并赋予它“不存在”性质。

Frege 也可以将“独角兽不存在”理解为没有任何对象落在“独角兽”这个概念之下，认为并不真值空缺。而“Odysseus was set ashore at Ithaca while sound asleep”包含无指称的单称词项，在相应的 Frege 式分析中会出现真值空缺。

### 标准的理论
句子“an object having the property $\varphi$ has the property $\psi$”中 `a` 只要求存在性，可以理解为：

> The joint assertion of $\varphi_x$ and $\psi_x$ is not always false.

句子“The F is G”中 `the` 要求唯一性（至少一[^winged-horse]且至多一），可以理解为：

$$\exists x (F_x \land \forall y(F_y \to y = x) \land G_x)$$

如此、表面上像主词的摹状词，实际上被消解为存在量词、唯一性条件和谓词条件。

### 专名与摹状词的差异
Russell 区分：名称是简单符号，直接指称某个对象，意义不依赖于其他词的意义；摹状词：由多个已有意义的词组成，其逻辑作用来自这些词的组合。

故，“Scott 是 *Waverley* 的作者”不能简单等同于“Scott 是 Scott”，前一句包含存在性、唯一性和作者身份条件；“*Waverley* 的作者是 *Waverley* 的作者”也有信息，因为不存在现任法国国王时，“现任法国国王是现任法国国王”在 Russell 的分析中为假。

于是体现了一个方法论：在进行句子的语义/逻辑分析（semantic/logical analysis）时，不应该不加反思地使用其表面语法形式（surface/apparent grammatical/syntactical form）。

### 组合性原则与语境原则
Frege 的语境原则说，不能孤立地追问词的意义，只能在命题语境中理解词。Russell 的理论中摹状词的贡献要在完整句子中展开体现了这一点。

在现代形式语义分析中，一般仍用组合性原则，因为语境原则难以贯彻。

### 摹状词理论的形而上学应用
在形而上学中，Russell 的分析解决了三个经典问题：
- 对不存在对象的显示指称问题
- 否定存在命题问题
- 排中律问题：在 $F$ 不存在时“The F is G”与“The F is not G”都不真，这是不矛盾的，因为存在辖域歧义的问题（后一句的否定只作用于谓词，而不是在命题外部）
    - 区分主要出现（primary occurrence）与次要出现（secondary occurrence）
    - 从物（de re）是针对某个对象断言它必然或可能具有某种性质；从言（de dicto）是断言整个命题必然或可能为真

### 摹状词理论的语言哲学应用
在语言哲学领域，Russell 针对非摹状词相关的语言哲学现象作出了回应。在说 Homes 是否存在时，Homes 是被缩写的摹状词，是“the author of the *Iliad* and the *Odyssey*”的缩写，同样的考虑可以应用到其它看起来是专名的地方。Russell 的 Name Claim 认为，日常专名不一定是真正的（Mill 式）名称，而可能是被伪装或缩写的摹状词。

这一主张与摹状词理论是独立的。Kemp 解读为：某个主体在某次使用或理解一个专名时，会把它当作某个摹状词的缩写，故不同主体、不同场合可能使用的是不同摹状词。

Searle 认为，核心的问题是：“专名在我们的语言中独特的作用是什么”。与指示代词（demonstratives）相较，专名的指称不需要预设任何设定或者特殊的语境条件（“refers without presupposing any stage settings or any special contextual conditions surrounding the utterance of the expression”）；与摹状词相较，专名一般不规定（“do not in general specify”）其指称的对象的任何特征，尽管如此，我们预设了某些特定的描述陈述的真，尽管无法标明是哪些陈述。

这里预设（presupposition）是指为了让论证有效/立场站得住脚而必要的被忽略的前提或背景框架。Blackburn 更正式地将其定义成，一个对另一个陈述的真、假必要的命题的真性（“a proposition whose truth is necessary for either the truth or the falsity of another statement”），故，如果 $p$ 预设 $q$，则 $p$ 真或假必须 $q$ 为真。

Searle 的专名的簇理论认为，专名与一簇描述相联系（如“亚里士多德”可能联系“柏拉图的学生”、“《形而上学》的作者”、“逍遥学派创始人”等），专名不是作为描述起作用，而是提供一个“挂钩”（peg），让我们围绕对象附加描述。要求对象满足相关描述中足够多，但具体数量不定的一部分。这种松散性正是分开语言的指称功能与描述功能的必要条件。

Lycan 对 Searle 簇理论的解读中，这种联系是模糊（vague）[^vague]的，这正是我们拥有并使用专名而不只摹状词的原因。

### 摹状词理论的知识论应用
**亲知知识**（knowledge by acquaintance）是主体能够直接把握的东西，这只包含感觉材料（sense-data）、共相（universals）[^universal]与自我（the self）。Russell 的亲知原则认为，任何能够被理解的命题必须完全由主体亲知的实体构成。

假设某人看到一张杂乱的桌子并说“这张桌子杂乱”，则我们实际上是经由感觉材料去讨论桌子（因此可能对桌子存在性出错但不对感觉印象出错），想的是：

> The external cause of THIS (table-shaped batch of sense-data) is cluttered.

存在一个唯一的对象，它是 THIS 的外在原因，并且它是乱的。

假设两个人站在一张桌子前，一人说“这张桌子是圆的”。设这个人相应的感觉材料 $\varphi$，另一个人相应的感觉材料 $\psi$，则情况是：
- 第一个人想：“$\varphi$ 的外在原因是圆的”
- 第二个人想：“$\psi$ 的外在原因是圆的”
- $\varphi$ 的外在原因等于 $\psi$ 的外在原因

我们都不直接亲知对方的感觉材料，故不能直接把握“$\varphi$ 的外在原因等于 $\psi$ 的外在原因”这一命题。但我们同时有描述知识（knowledge by description）：那个桌子存在。故我们都知道存在一个单称命题“$a$ 是圆的”，但我们不能亲知 $a$，不能把握这个命题。

由此种图景，Russell 被认为是经验主义者。与 Frege 更重视公共的涵义结构相较，Russell 把对象知识和逻辑分析建立在亲知与描述的区分上。

### Strawson 的批评
Russell 的理论是一个纯语义的理论，忽视了说话者、使用场合和语用行为。Strawson 认为，指称不是表达式与对象之间抽象的二元关系，而是某人在特定时间、场合使用表达式所完成的行为（an act done by a person at a time on an occasion）。

回忆不存在 $F$ 时“The F is G”是有意义而否定的命题。Strawson 的分析是：说话者使用了一个表面上像是指称表达式的说法，但根本没有成功指称任何东西，因而这句话是不完整、夭折（abortive）的，谈不上真假。

Strawson 进一步提出，存在 $F$ 是“The F is G”的预设。如果预设失败，话语可能没有真假值。Blackburn 指出，这一文本解读有“说话者没有作出陈述”与“陈述的真值空缺”两个可能，两种理论都有代价，对于限定摹状词这类例子，Russell 的处理更为省事，既不真又不假的直觉可以理解为会话含义（implicature）的效果。Strawson 的替代形式化方案为：$\iota_x(F_x) \bullet (G_x)$.

另外，Strawson 认为 Russell 的分析漏掉了语境显著性（context salience）。“The table is covered with books”说的是语境中显著、可识别、说话双方都知道的那张桌子，唯一性相对于语境而不是整个世界。

### Donnellan 的调和
Donnellan 认为限定性摹状词的用法有双重功能：
- 归属性用法（attributive use）：说话者并不预先指向某个特定对象，而是断言“满足该描述的对象具有某性质”
- 指称用法（referential use）：说话者使用摹状词把听者的注意力引向某个特定对象；即使描述严格来说不适用于该对象，听者仍可能成功理解说话者在谈谁

假设在聚会上看到一个手里拿着酒杯的人，某人说“那个男人喝醉了”。如果说话者只是借“那个男人”让听者找到眼前的某个人，即使那个人其实是女性，听者仍可能知道说话者指的是谁；这是指称用法；如果是说“无论谁是那个唯一的男人，他都喝醉了”，则接近归属性用法。“杀害了 Smith 的人是疯子”同理。

Donnellan 主张，两种用法的差异不在句法或语义层面，而是取决于说话者的意图，在语用上有歧义。

### Kripke 的区分
Kripke 作出了语义学指称（semantic meaning）与说话者指称（speaker meaning）的重要区分。前者是：语言约定与语境共同确定某场合中的语义内容；后者是说说话者说特定词想表达的含义。

可以说，在给定的个人语型中，前者是一般的意图，后者是特定的意图。

### 反思
对于“当今法国国王是秃的”这个句子，Russell 的分析会认为它是假的。Strawson 的分析会认为由于预设失败，所以既不真也不假。

考虑“当今法国国王不存在”这个句子。Russell 的分析把它形式化成 $\neg \exists x(F_x \And \forall y(F_y \to y = x))$，故为真。而用 Strawson 的方法可以预见它的复杂。考虑陈述“Aristotle is a philosopher”，给定 $a$ 与 $P x$ 将它形式化成 $P a$，陈述“Aristotle exists/-ed”也许形式化成 $\exists x(x = a)$，陈述“Aristotle does/did not exist”形式化成 $\neg \exists x(x = a)$ 是可疑的：$a$ 是什么？相较来说断定集合是空集比断定某物不存在要好解释。

如果采取的统一性的解释策略，仍然认为预设失败因此非真非假，考察这个解释的辩护，作语义上行[^semantic-ascent]，发现其中需要“当今法国国王不存在”是真的。

因此，如果 Strawson 想要解释，需要指出“存在”更接近量词而不是谓词，需要援引量词的特殊性，某种意义上会作出与 Russell 相似的解释。

## Kripke 论日常专名
### 名称
在 Mill 的广义名称（names）中，除了专名还有通名（general names），能够以同一意义适用于多个个体，如自然类词（natural-kind terms）、性质名称（“白性”）等。

这一部分 Kripke 讨论的名称是通常语言中的专名，如人名、城市名、国名，以防混淆我们强调不包括限定性摹状词。这里称为“日常专名”。

### 区分
- 形而上学中，**必然性**（necessity）是说一个命题或事态必然如此，在所有可能世界中为真；**偶然性**（contingency）是说在现实世界为真但在某个可能世界不真
- 认识论上，**先天的**（*a priori*）是说知识的辩护不依赖经验；**后天的**（*a posteriori*）反之
- 认知/心理层面上，**确定性**（certainty）是说主体对某命题持有不可动摇的信念；**不确定性**（uncertainty）反之
- 语义学上，**分析性**（analyticity）的真是说仅凭其中词项的意义即为真；**综合性**（syntheticity）的真需要诉诸世界的事实
- **本质主义**（essentialism）认为事物具有本质，本质决定事物的同一性与必然属性，一个实体可以有一组本质属性
- **唯名论**（nominalism）否认共相（universals）或抽象对象独立存在，认为世界上只有个别事物（particulars），“属性”、“种类”、“本质”只是名称、语言约定或心理概括，而非真实存在的实体

有一些例子如下：

<table style="table-layout: fixed; text-align: center;">
<colgroup>
    <col style="width: 4em;">
    <col><col><col><col>
  </colgroup>
<tr>
    <th></th>
    <th colspan="2" style="text-align:center">必然</th>
    <th colspan="2" style="text-align:center">偶然</th>
</tr>
<tr>
    <td><strong>先天</strong></td>
    <td>被证明的定理</td>
    <td rowspan="2">认知上未确定的必然事实，如未被证明的猜想</td>
    <td>标准的“米”长度</br>断言“我现在在这里”</td>
    <td rowspan="2">认知上未确定的偶然事实，如某个谷堆中的谷粒数量</td>
</tr>
<tr>
    <td><strong>后天</strong></td>
    <td>计算机算出的算术真理</td>
    <td>经验科学中的发现，如 $F = ma$</td>
</tr>
</table>

其中断言“我现在在这里”是否分析性地真需要进一步澄清。该断言可能在录音中播放，而说话者在播放时已经离开，因此需要确定相关的主体、地点与时间，不能套用默认情形。

### 可能世界
当人们用纯定性（purely qualitative）的方式（只用性质、特征来描述一个世界，而不直接指定其中的个体）描述可能世界（possible worlds）时，容易产生一种想法：在另一个可能世界中，“Nixon”这个名称所指称的个体，就是那个最像现实世界中 Nixon 的个体。这种思路更有利于描述理论（description theory）（名称通过一组描述性条件来确定指称）而不利于直接指称理论（direct reference theory）。

可能世界是由我们与之关联的描述性条件给出的，这些条件是我们规定的（stipulated），故可能世界不是我们能观测发现的东西。因此完全可以规定 Nixon 在某个反事实情景中会遭遇什么。

如果实在论地看（如模态实在论者 Lewis），就会产生跨世界同一性的形而上学问题：我们如何确定两个 Nixon 是同一个？Kripke 主张，可能世界是依赖于我们怎么描述的，不是需要像观测行星一样去识别个体的具体世界，跨世界同一性是原始给定的。我们实际上是锚定现实世界，然后设想改变。

### 驳命名的描述理论
Kripke 认为，命名的描述理论（the descriptivist theory of naming）包含以下 6 点：

给定说话者为 $A$，
1. 每一个名称或指称表达式 $X$，都对应着一簇属性，即 A 相信 $\phi X$ 的那个属性族 $\phi$
2. $A$ 相信其中某个属性或某几个属性的合取能唯一挑出某个个体
3. 若这些 $\phi$ 中的大多数，或加权后的大多数，被某一个唯一对象 $\gamma$ 所满足，则 $\gamma$ 就是 $X$ 的指称
4. 若这一“投票”没有产生唯一对象，则 $X$ 无指称
5. 陈述“若 $X$ 存在，则 $X$ 具有大多数 $\phi$”被 $A$ 先天地知道
6. 陈述“若 $X$ 存在，则 $X$ 具有大多数 $\phi$”表达了一个必然真理（在 $A$ 的个人语型中）

及一个方法论条件：对于任何成功的理论，其说明都不得是循环的。用于“投票”的那些属性，本身不能以最终无法消除的方式牵涉指称概念。

---

对于论题 (6) 的模态反驳是：考虑 Nixon 在 1968 赢取了选举。这是必然真还是偶然真？若“Nixon”意为“那个赢取了 1968 年选举的人”，则这是必然真的；若偶然真，则“那个赢取了 1968 年选举的人”不构成“Nixon”的涵义。而我们在直观上强烈认为这是偶然真的。

这个反驳有一些潜在的挑战：
- “the number of planets is necessarily odd”有两种不同的辖域读法，而理论不能将其区分
- 描述理论作为一种指称机制没有被完全驳倒
- 本质属性是什么不明确：Nixon 是人是否必然？
- 跨世界同一性：其它可能世界中如何确定哪个人才是 Nixon

Kripke 提出，专名是严格指示词（rigid designators）。其中指示词是严格的是指：

> When I say that a designator is rigid, and designates the same thing in all possible worlds, I mean that, as used in *our* language, it stands for that thing, when we talk about counterfactual situations.

这里没有要求其它可能世界用相同的词指称这个指称对象，也没有要求所有可能世界都存在这个指称对象。

于是，我们可以设想具有反事实情境的可能世界，那么“若 $X$ 存在，则 $X$ 具有大多数 $\phi$”是偶然而不是必然的。

实际上，Kripke 把严格指示词定义为在所有（对象存在的）可能世界中指示同一个对象的词。一个限定性摹状词也可以是严格指示词，如“the even prime number”。专名的严格指示性反对将其意义等同于通常的非严格摹状词，但严格指示性本身不排除通过描述固定指称。后面的例子进一步表明，描述匹配也不能普遍地解释日常专名的指称如何被决定。

---

Kripke 进一步认为，论题 (2)(3)(4) 有大量反例，论题 (5) 往往是错的，这样一来 (1) 就变成空洞的定义。只有在罕见的情况下（通常是最初的历史因果链条（baptism）），(1) 至 (5) 才是正确的。

对于论题 (2)，考虑某个人只知道 Feynman 是著名的物理学家，则这个属性对于唯一锁定不是充分的[^kripke-arg-2]（实际上也不是必要的，因为通过历史因果也能指称）。即使唯一锁定了，如认为 Einstein 是发明相对论的人，这里相对论也可能是通过“Einstein 发明的理论”被锁定而出现循环。

Kripke 承认，有些情况下描述理论确实有用，如海王星（Neptune）是先计算出来再用望远镜发现的。但一旦命名完成，这个名字就成了严格指示词。

对于论题 (3)，考虑我们对 Gödel 的重要描述“证明了不完备性定理”。假设实际上是 Schmidt 证明了这个定理而被 Gödel 剽窃，按照论题 (3) 的说法，该可能世界中 Gödel 指的是 Schmidt；但根据日常直觉，指的还是 Gödel，而且如果指的是 Schmidt 我们就很难描述剽窃这回事。

这在日常生活中也存在：所谓 Peano 的自然数公理，实际上 Dedekind 早几年就发现了，而 Peano 独立发现并在之后引用了 Dedekind；这表明认识论上与形而上学上是分离的。

对于论题 (4)，考虑圣经里说 Jonah 被大鱼吞了，即使历史上并没有叫 Jonah、被大鱼吞了的人，“Jonah”仍可能成功指称那个处于相关历史传承源头的人。

在 (3)(4) 恰巧正确情况下，考虑论题 (5)：我们相信 Gödel 证明了不完备性定理而 Schmidt 的故事是幻想，是因为我们读了历史书/百科并相信，而这是后验的。

---

Kripke 预判命名的描述理论的支持者可能会有的挽救策略：一、诉诸“大多数人的想法”，但可能所有人都被历史骗了；二、诉诸“从别人那里继承指称”，这实际上已经倒向了历史因果链条的理论。

于是，Kripke 指出，整个命名的描述理论的图景都是错的。

### 关于日常专名的直接指称
Kripke 自己的理论是其历史的、因果的指称理论。

大致的命名现象长成：
- 某人出生后其家长以特定的名去称呼
- 这个名像链条一样一环接一环传播
- 有关的是实际交流链条而不是说话者认为的得到指称对象的方式
- 并非所有因果链条都能确立指称

初始命名通常有两种方式：**实指**（ostension）是直接指着对象说；允许通过描述固定指称。而后，名字在传播时，接收者必须有一种意图：以后使用时，指称的是和之前同一个对象。这里把“意图指向同一个对象”作为一个基础给定，不构成循环论证。

Kripke 承认他的理论只是一个草图，留待后来的哲学家去完善和修补（如指称对象发生偏移、虚构名字、名字消亡等）。

### 专名的直接指称论的应用
关于同一性陈述，Kripke 认为，两个严格指示词之间的同一性陈述，如果为真，就是必然真的（不要求其对象在所有可能世界存在）。如“Hesperus is Phosphorus”这个陈述是后验的，而又是必然真的。这不仅适用于日常专名，也可能适用于“热是分子运动”之类的理论同一性陈述。

我们确实可以设想：某人拥有与我们在定性上不可区分的观测证据，但晚上看见的天体与早晨看见的天体不是同一个。然而，这说明“晚上在那个位置看见的天体是早晨在那个位置看见的天体”是偶然真的，而不说明“Hesperus is Phosphorus”是偶然真的。

---

**自然类**（natural kinds）大致是按事物自身的性质而不是人的分类兴趣划分的种类，如不同的化学元素、某些生物种类；**自然类词**（natural-kind terms）是用来指称这些种类的词，如“金”、“老虎”、“猫”。以金与黄铁矿为例：即使黄铁矿具有我们原先用来辨认金的外观特征，它也不因此成为金；而某块金即使没有典型的外观，也不因此不再是金。按 Kripke 的处理，“金的原子序数是 79”表达的不是关于金的偶然发现，而是通过经验发现的本质属性，因此是后验而必然的。类似的例子还有“猫是动物”、“水是 H₂O”、“光是光子流”、“闪电是放电现象”等。[^natural-kind]这里说的是，如果这些陈述确实揭示了相关自然类或现象的本质，就不是只在现实世界中恰好如此。

Kripke 关于自然类词的主要想法依次为：
1. 自然类词与专名比通常认为的更相似，它们不只是若干描述性条件的缩写
2. 固定指称时使用的性质不等于词的意义；正如专名一样，我们可以先天地用某种描述固定指称，但对象具有该描述的性质仍可能是偶然的
3. 人们先通过原初样本的一些典型特征辨认新样本，但这些特征不必先天地适用于该类，某物也可能满足这些特征却不属于该类
4. 科学研究通过更基本的结构特征寻找种类的本性或本质；发现更好的辨认方式，不会改变原词的意义
5. 原初样本会随着新发现而扩充，种类名称也会像专名一样沿交流链条传播，因此从未见过金的人也可以成功使用“金”

于是，科学中的理论同一性陈述往往涉及两个严格指示词，因此是后验、必然的。

---

在心灵哲学中，先来考虑 Descartes 的心身二元论（mind-body dualism）。Descartes 使用了一系列怀疑论情景。一、似乎没有绝对可靠的标记能够区分清醒与做梦，因此眼前的身体及其活动都可能只是梦中的表象；二、邪恶的精灵（the evil demon scenario）：一个极其强大、狡诈的欺骗者可能使关于外部世界、感官乃至身体存在的信念全部出错。

Descartes 支持心身有别的论证大致有三种：
1. 怀疑论证（the argument from doubt）：不能怀疑心灵的存在，却可以怀疑身体的存在[^argument-from-doubt]
2. 可设想性论证（the conceivability argument）：能够设想心灵脱离身体而存在[^conceivability-argument]
3. 可分性论证（the divisibility argument）：身体可以分割而心灵不可分割

与之相反，心脑同一论（the mind/brain identity theory）主张，心灵状态或过程就是大脑状态或过程，而不只是与它们相关。严格说，这不必是把“心灵”这个整体直接等同于“大脑”这个器官。Kripke 区分了几种同一性主张：
- 人或心灵与其身体的同一性，如 Descartes 与 Descartes 的身体
- 殊例与殊例的同一性（token-token identity），如 Jones 在 6 点的这次疼痛就是他当时的这次 C 纤维激发
- 类型与类型的同一性（type-type identity），如疼痛这种心理状态就是 C 纤维激发这种物理状态

对于第一种，令“Descartes”严格指示某个人，“B”严格指示其身体。若两者确实同一，则它们的同一性是必然的，不能一方面承认 Descartes 可以脱离 B 而存在，另一方面又坚持两者同一。因此，反对笛卡尔式结论的人必须反驳其关于可能性的前提，这是非平凡的。

对于第二种，令“A”命名某次特定的疼痛感觉，“B”命名相应的特定脑状态。若 A 与 B 同一，那么它们也不能只是偶然同时出现。同一论者需要说明，为什么我们仿佛可以设想 A 不伴随 B、B 不伴随 A，而不能直接接受这些直觉后又坚持两者同一。故，为使论断精确，需要落实到 token 层面。

对于第三种，“疼痛”严格指示这种感觉，“C 纤维激发”也被假定为严格指示相应的物理状态类型，于是“疼痛是 C 纤维激发”如果为真，就必须必然为真。但我们似乎可以设想具有相应纤维及激发过程、却没有意识或疼痛的存在者。故，同一论者需要解释，这里的偶然性印象为何只是错觉。

一个挽救策略是类比“热是分子运动”：我们也曾以为热可以不是分子运动，但后来发现了其必然同一性。然而 Kripke 认为，这个类比不成立。热与热感觉之间的联系可以是偶然的；固定“热”的指称时，我们借助的是它引起某种感觉的性质，这不等于热本身。

对于热来说，热源可以被推开，故我们可以区分热源、热的物理过程与自己的热感觉。疼痛则无法“被推开”，其现象性的属性，即感觉起来是什么样，正是把握疼痛本身的根本性质。有人会用幻肢痛（phantom pain）来反驳，解释是幻肢痛中对疼痛的身体定位有错，但疼痛确实发生了。

{% <quote by="Kripke <em>Naming and Necessity</em>"> %}
I regard the mind-body problem as wide open and extremely confusing.
{% </quote> %}

### Kripke 专名理论的一些问题
这些困难大体都可追溯至围绕指称对象而展开的具有形而上学性质的现象。

困难有：
- 虚构对象与空名问题
- 指称对象的转移
- 初始命名仪式与险些发生的“调包”情形
- 移指现象与范畴错误现象
- 复杂的因果链条与错误识别问题

### 反思
一个较完整的图景需要同时考虑：说话者/使用者的意图、关于对象的心理档案（profile/dossier）、实际的指称对象、语言共同体及使用惯例、语境。

回到 Frege 之谜，Kripke 主义者会认为，即使“晨星是昏星”必然为真，我们仍可能需要经验才能知道它为真：主体可能通过两个名字建立了不同的认识途径，却不知道它们通向同一对象；发现两条途径汇合，仍可以是一项经验发现，不必须将这种差异放进 Frege 式的涵义中。

之后有 Nathan Salmon、Aidan Gray 等人的发展。

对于限定摹状词，Kripke 可能会部分接受 Russell 的分析；对于“以太”这样的空的理论词，Kripke 承认没有满意的分析。

## 语境、指示词与索引词
### 语境敏感性
一些表达式在不同的使用场合可以有不同的语义值，这称为语境敏感性（context-sensitivity）。

典型的**索引词**（indexicals）包括：
- 代词，如“I”、“you”、“he”、“she”、“it”、“they”、“this”、“that”、“my”
- 副词，如“here”、“there”、“now”、“today”、“yesterday”、“tomorrow”、“actually”
- 形容词，如“present”、“past”、“future”、“actual”

索引词还有一些有争议的候选者，如时态（tense）、模态词（modals）、可分级形容词（gradable adjectives）、可带补语的形容词与名词、“know”、量词短语等。

注意需要区分索引词与歧义（aomonyms / ambiguity），如“bank”的不同语义“银行”、“河岸”属于歧义。对于代词也要注意存在非索引的用法，如约束变元用法：“Every young boy thinks that he will go to school”中“he”随量词所约束的对象变化；无约束的照应用法，如“Johnny was riding a bike. He was having a good time”，其中“He”承接前文的“Johnny”。

### 语境主义与恒定主义
对于某个表达式，若理论主张其语义随语境改变，则是关于该表达式的**语境主义**（contextualism）；若主张其语义不随语境改变，则是**恒定主义**（invariantism）。

如考虑陈述“Susan is tall”。语境主义认为，“高”的标准由语境提供，写作：

$$[[\text{\`Susan is tall'}]]^c$$

恒定主义认为可以把比较项明确写入结构，分析为“Susan is tall for x”，或者认为“tall”本身具有固定语义，而把使用上的变化交给其他因素处理。这里语境主义与恒定主义的争议在于它在理论的哪个位置起作用。

$$[[\text{\`Susan is tall for x'}]] \text{ or } [[\text{\`Susan is tall'}]]$$

对于比较/可分级形容词（comparative / gradable adjectives）如“tall”、“flat”等，可以把相关对象映射到一个尺度，并在语境中设定最低标准，形如：

$$\text{\textquotedblleft} \alpha \text{ is tall" is true in content } C \iff (\geq) \cdot \braket{\Phi(\alpha), V_{\text{MIN}}(C)}$$

### 索引词与殊例
索引词不仅是语境敏感的，有时还具有殊例反身性（token-reflexivity）：必须联系表达式这一次具体的出现或使用，才能确定它指向什么。[^self-locating-belief]例如：

$$
\text{This point} \longrightarrow \bullet \\\\
\text{This point} \longrightarrow \bullet
$$

历史上，Frege 在 *Thought* 中、Russell 在关于自我中心词（egocentric terms）的讨论中都涉及过相关问题。当代讨论还包括 Perry 的“Frege on Demonstratives”、“The Problem of the Essential Indexical”，以及 Cappelen 与 Dever 对索引性及第一人称视角的重要性的反思。

### Kaplan 的两类索引词
Kaplan 在 *Demonstratives* 中区分了两类索引词：
- **纯索引词**（pure indexicals），如“I”、“now”、“today”、“tomorrow”、“here”，其指称不依赖说话者额外的指点动作或选择意图；Perry 的观点下是自动索引词（automatic indexicals），依赖主体、时间、地点等窄语境（narrow context）
- **真正的指示词**（true demonstratives），如以指示方式使用的“he”、“she”、“that”，其指称依赖伴随的指示动作或意图；Perry 的观点下是自主选择的索引词（discretionary indexicals），依赖指点、意图等宽语境（wide context）

Kaplan 给出两个基本的原则：一、纯索引词的指称取决于语境，真正指示词的指称取决于相关指示；二、两者都是直接指称的。

### Kaplan 的二阶段理论
我们区分使用语境（context of use）与评价情形（circumstance of evaluation）。前者是说话发生的场合，后者是评价这次所说内容的真假的情形。

考虑陈述“I could have been elsewhere”，其中“I”由当前使用语境确定为我；在评价“我本来可能在别处”时，不会因为另一个可能世界中的说话者不同，就把“I”的对象也换成那个人。

Kaplan 以特征（character）与内容（content）区分两层语义。

$$
\begin{align*}
\text{Character} : \relax{} &\text{Contexts} \Rightarrow \text{Contents} \\\\
\text{Content} : \relax{} &\text{Circumstances} \Rightarrow \text{Extensions}
\end{align*}
$$

或者用更熟悉的话来说：

$$
\text{Meaning} + \text{Context} \Rightarrow \text{Intension} \\\\
\text{Intension} + \text{Possible World} \Rightarrow \text{Extension}
$$

**二阶段理论**（the two-stage theory）为：

$$
\begin{rcases}
    \begin{rcases}
    \text{Character } [[.]] \\\\
    \text{Context } c
    \end{rcases} \to \text{Content } [[.]]^c \\\\
    \text{Circumstance of evaluation } w, t
\end{rcases} \to \text{Truth } [[.]]^{c, w, t}
$$

其中语境 $c = \braket{c_a, c_p, c_w, c_t}$，分别表示主体、地点、世界、时间；评价情形可以包含另一个世界与时间。于是，“I”在不同语境中具有相同的特征，可以具有不同的内容，而改变评价世界不会重新挑选“I”的指称。

### 语境主义的不同方案
除 Kaplan 的理论外，一种更激进的语境主义允许自由充实（free enrichment）与调制（modulation）：语境可以在没有对应的显式表达式成分时参与确定内容，因此需要区分句子的语言形式与某次话语实际表达的内容。如中文的“切”与“割”分别容易让人想到竖直、水平的动作，但不能据此把“cut”的各次使用都规定为同一种动作方向。“cut grass”所涉及的动作方式需要结合对象与场景理解。争议在于，这类补充是否进入了所说内容，以及它是否由语言形式中的某个位置要求。

另一种方案称为“fancy contextualism”，语境的作用被放在评价情形一侧，而不是改变命题内容。

进一步说，语义评价所用的索引（index）可以区分为内容生成参数与内容评价参数。语境承担前一种作用，解决依赖关系、确定说了什么；评价情形承担后一种作用，给出所说内容在何种情形下为真。

### 自然类词的语义学刻画方案
Putnam 将自然类词的语义刻画为类似索引词的模型。其特征可记为 $\text{Same}_L$，大意是：与相关使用环境中的样本属于同一种类。于是，“水”是借助当地样本来固定一个自然类。

如“水是湿的”，先由使用语境中的相关样本确定“水”指称哪一类物质，再评价这类物质是否是湿的。当地样本的作用在于生成内容；一旦其指称被固定，在其它可能世界评价内容时，就不会把可能世界当地看起来像水的东西都当作水。

### 二维语义学
**二维语义学**（two-dimensional semantics）进一步把使用语境（context of utterance，CU）与评价情形（circumstance of evaluation，CE）分成两个维度。

考虑：在可设想性上，我们能够去设想“水不是 H₂O”；但在形而上学上，水不可能不是 H₂O、水必然是 H₂O. 我们建立表格：

| CU \ CE | CE₁：水样物质为 H₂O | CE₂：水样物质为 XYZ |
| :-: | :-: | :-: |
| **CU₁：水样物质为 H₂O** | “水是 H₂O”真；“水是 XYZ”假 | “水是 H₂O”真；“水是 XYZ”假 |
| **CU₂：水样物质为 XYZ** | “水是 H₂O”假；“水是 XYZ”真 | “水是 H₂O”假；“水是 XYZ”真 |

第一行对应的是 Kripke、Putnam 关心的形而上学问题：是否存在世界，“水是 H₂O”所实际表达的命题为假？答案是否定的。第一列对应的是可设想性的认识论问题：是否可设想“水是 H₂O”是假的？答案是肯定的。也可以沿着主对角线/副对角线比较，这里略去。

## 语义外在主义
### 传统意义理论
Putnam 认为，传统意义理论不只区分内涵与外延，还同时接受两个假定：一、知道一个词的意义或内涵，就是处于某种特定心理状态；二、内涵对外延有决定作用。他的批评是，这两个要求不能被任何一种观念或理论同时满足。

### 语义内在主义与语义外在主义
我们在当代语言哲学中刻画语义内在主义与语义外在主义两种立场。称一组属性 $A$ **随附于**（supervenes on）另一组属性 $B$，当且仅当，不存在两个对象在 $B$ 类属性上无差异，却在 $A$ 类属性上有差异。换言之，$B$ 类属性的不可区分性（indiscernibility）蕴涵 $A$ 类属性的不可区分性。

**语义内在主义**（semantic internalism）主张，命题内容随附于主体的（广义）内在特征或者完全被主体的（广义）内在特征决定。这里的内在特征可以包含内在物理、经验、心理属性，以这种方式个体化的内容称为窄内容（narrow content）。

**语义外在主义**（semantic externalism）允许命题内容不随附于主体的（广义）内在特征或者不是完全被主体的（广义）内在特征决定。依赖外在因素来个体化的内容称为宽内容（wide content）。

### Putnam 的孪生地球案例
Putnam 提出的语义外在主义的经典口号是：

{% <quote by="Putnam"> %}
Cut the pie any way you like, ‘meanings’ just ain’t in the head!
{% </quote> %}

为了论证语义外在主义立场、批判语义内在主义立场，Putman 设计了一系列的思想实验。

先考虑关于水的孪生地球案例。设地球上有 Mary，孪生地球上有孪生 Mary；两人的相关内在状态与属性完全相同，所处环境在日常可辨认的性质上也相同。但地球上的水是 H₂O，孪生地球上与水外观、日常作用相同的物质是化学结构不同的 XYZ；两地都把当地的这种液体叫作“水”。论证可整理为：
1. Mary 在地球上说“水是湿的”为真，当且仅当 H₂O 是湿的
2. 孪生 Mary 在孪生地球上说“水是湿的”为真，当且仅当 XYZ 是湿的
3. 句子的真值条件不同会导致该句子表达的命题不同
4. 因此，当 Mary 和孪生 Mary 说出相同句子类型的不同殊例时，她们表达的命题不同
5. 但 Mary 和孪生 Mary 的内在状态与内在属性是相同的
6. 因此，Mary 和孪生 Mary 表达的命题未能随附于她们的内在特征或内在状态内部特征

这个论证中 (3) 实际上有一些问题。我们约定了属性完全相同，故湿性也完全相同。虽然说真值条件是涉及评价情形的，这里“真值条件不同”是存疑的。另外 (3) 可以如此推导也存疑，参考后文对 Tyler Burge 那个论证的讨论。

### Putnam 论语言的劳动分工
另外还有关于“铝”（“aluminum”）与“钼”（“molybdenum” ）角色交换的孪生地球案例、Putnam 自身无法区分“榆树”（“elm” ）和“山毛榉”（“beech”）的案例。

Putnam 指出，思想实验告诉我们存在**语言劳动分工**（the division of linguistic labor）。语言共同体中，判断某物是否属于一个词的外延的条件、辨认标准等，可以由不同成员分别掌握；个体通过与其它成员的合作使用这个词，不必独自掌握全部标准。这种语言劳动分工又依赖于非语言的劳动分工，如金匠、化学家等。

进一步地，语言劳动分工的普遍性假说认为：每个语言共同体都至少有一些词，其相关标准只被一部分使用者掌握，其它人的使用则依赖与这些人的有组织的合作。这个假说意味着，如果一个词是语言劳动分工的对象，则“平均”的说话者不具备任何能够固定其外延的东西（特别地，其内在状态无法固定其外延），只有说话者所在的合作的语言主体的社会状态能够固定其外延。

这里引入的语义外在因素是：现实世界、形而上学世界中的、独立于人类而存在的对象、事物、事项等相对于人类个体或群体而言是外在的。这包括语言的劳动分工与约束意义的社会性因素。

### Tyler Burge 论外在主义
Burge 的“关节炎”（arthritis）案例进一步考察共同体约定的作用。论证可整理为（可以将 John 与“孪生 John”理解为同一个人在两种反事实情景中的比较，避免认为是不同的人而有差异）：

1. 假设在实际情况下，John 对关节炎有很多真信念，但也相信“我的大腿有关节炎”（关节炎必然是关节疾病，这是错误的）
2. 假设存在一个与实际情况完全相同、但关于“关节炎”的使用不同的语言共同体，其中的孪生 John 具有与 John 完全相同的内在状态和内在属性；在该共同体之中，“关节炎”适用于关节以外的类风湿性疾病，在这种情况下，孪生 John 也相信“我的大腿有关节炎”
3. 在 (1) 中，John 不可能具有其“大腿有关节炎”的真信念；而在 (2) 中，孪生 John 可以具有其“大腿有关节炎”的真信念
4. 因此，John 与孪生 John 的信念真、假的区别反映出他们相信的命题内容是不同的
5. 但按照案例的约定，John 与孪生 John 的相关内在状态与内在属性相同
6. 因此，John 与孪生 John 的信念内容未能随附于这些内在特征

这一论证实际上有一些问题：不能仅由信念真、假的区别推导出相信的命题内容不同（如“这个杯子在桌上”可以因杯子的位置不同而改变真值）。命题内容不同是直接通过两个判断对病变提出的分类要求不同推导出来的。Burge 认为，一个人即使不完全理解某个概念，仍可以用它思考（并接受共同体中专家的纠正）。信念真、假的区别是内容差异的具体表现。

这里的外在因素是：语言的个体使用者所从属的语言共同体（及其相关语言约定等）相对于人类个体语言使用者而言是外在的。

### Donald Davidson 论外在主义
Davidson 提出了“沼泽人”案例（the Swampman case）。设想 Davidson 在沼泽旁遭雷击而消失，偶然的物理过程又使沼泽中的物质形成一个在当下内部物理结构上与他完全相同的复制品。Davidson 的历史性内容理论预测，刚出现的沼泽人虽能发出与“那是一座房子”相同的声音，却还没有经历使这些语词获得相应内容的学习与互动史，因此这样说是不具备意义的。[^swampman-meaning][^swampman-remark]

考察 Davidson 的语言习得。以“房子”为例，Davidson 曾在老师指着房子的情景中学习这个词。具体的过程称为三角测量（triangulation）：在与教师的合作中，学习者通过识别位于从学习者和教师到外部世界的对象的因果路径交叉点的对象，对教师的“房子”标记的指称进行三角测量。

这引入的外在主义因素是：作为有意义地使用语言的个体所经历的满足三角测量的、过往因果历史等相对于该人类个体的当下“时间切片”而言是外在的。

### 心灵状态的个体化
语义外在主义还涉及心灵状态的个体化（individuation of mental states）：在什么条件下，应当把两个状态算作同一种信念或知识状态？

这可以与 Frege 之谜及 Perry 的自我定位信念相对照。Perry 的杂货店案例中，一个人沿着地上的糖迹寻找弄洒糖的顾客，后来才意识到“我就是那个弄洒糖的人”，从而停下来整理自己的购物车。“那个顾客弄洒了糖”与“我弄洒了糖”关乎同一件事，却与主体的行动有不同联系。因此还需考察，第一人称、自我定位及主体把握内容的方式在心灵状态中起什么作用；Cappelen 与 Dever 对这类索引性的重要性提出了不同看法。

考虑 Williamson 的飞行员案例。Scott 正常飞行在大西洋上空，并知道自己在那里。再设想另一种情景：他实际上处于机场的完美飞行模拟器中，但头脑内部的物理状态与真实飞行时相同，仍相信自己在大西洋上空。两种情况下，他相信的内容相同，却只有前一种构成知识。因为知道具有事实性（factivity）：知道 $p$ 蕴涵 $p$ 为真，而模拟器中的 Scott 所相信的命题为假。

进一步设想，孪生地球上有一个内部情况与 Scott 相同的孪生 Scott，正在当地的孪生大西洋上空飞行。当地人也把那片海洋称为“Atlantic”，但指称的是他们自己的海洋。因此，孪生 Scott 可以知道自己在哪里：他相信且知道自己在孪生大西洋上空；地球上的 Scott 则相信且知道自己在地球的大西洋上空。两人的相关内部情况相同，信念内容却因所涉及的外部对象不同而有所区别。

这两组对比分别表明：尽管知识依赖于外部条件，信念同样如此。故 Williamson 主张，既然一般认为信念属于心灵状态，那么知识也可能属于心灵状态。

### 反思
我们区分语义的内/外在主义与认识论的内/外在主义：

| 争论 | 主要问题 | 外在主义所允许的情况 |
| :-: | :-----: | :-----: |
| 语义内/外在主义 | 主体的语词或思想具有何种内容，由什么决定？ | 内部情况相同，仍可能因为环境或共同体不同而具有不同内容 |
| 认识论内/外在主义 | 主体的信念凭什么得到辩护，相关条件是否必须能由主体把握？ | 某些决定辩护的因素可以不在主体反思可及的范围内 |

## 延展心智与延展知识
### 心智与世界的边界
{% <quote by="Clark & Chalmers, “The Extended Mind”, p. 643."> %}
Where does the mind stop and the rest of the world begin?
{% </quote> %}

我们区分：
- **认识性行动**（epistemic actions）通过改变世界来辅助与增强认知过程，如辨认、搜索、在纸上演算、用计算机模拟、画图演示等
- **纯粹实用的行动**（merely pragmatic actions）改变世界，是因为所产生的物理变化本身就是所欲求的结果

### 耦合系统
当人类有机体与外部实体发生双向互动时，可以形成一个本身应被看作认知系统的**耦合系统**（coupled system）。其中各成分都发挥积极的因果作用，共同以通常认知所具有的方式支配行为；若移除外部成分，整个系统的行为能力就会下降，如同移除大脑的一部分。

我们来考虑一些例子。假设 Inga 听说现代艺术博物馆有一个展览，决定去看。她稍加回想，记起博物馆在 53 街，便前往那里。通常我们会说，她在回想之前就已经相信博物馆在 53 街；这个信念不是偶发的（occurrent），它储存在记忆中等待被调用。再假设 Otto 患有阿尔茨海默症，依赖随身携带的笔记本安排生活。他听说了展览，在笔记本中查到博物馆在 53 街，便前往那里。对他而言，笔记本承担了通常由生物记忆承担的角色。

Clark 与 Chalmers 认为，若承认 Inga 在回想之前已经有相应信念，就有理由把 Otto 在查阅之前也刻画为具有相应信念。这里笔记本因其在生活中的稳定作用而被纳入心智的刻画：笔记本长期稳定地参与 Otto 的生活，信息容易取得，取出后通常被直接接受，并承担与记忆相应的功能。

再设想孪生 Otto 与 Otto 完全相同，除了曾错误地把博物馆记为在 51 街。此时应当刻画为：孪生 Otto 相信博物馆在 51 街，而 Otto 相信博物馆在 53 街。相应地也可以设想一个记错了地址的孪生 Inga。

从功能主义角度看，Inga 的生物记忆与 Otto 的耦合系统（Otto 加笔记本）可以功能等价：两者都保存地址信息、在需要时可被提取，并引导 Otto 或 Inga 采取行动。类似地，记错地址的孪生 Inga 与孪生 Otto 加笔记本也可以功能等价，尽管两者都未能找到博物馆。

由此也可区分**被动外在主义**（passive externalism）与**主动外在主义**（active externalism），后者强调外部环境积极地参与并推动认知过程。

回忆之前的内在/外在主义，我们可以区分关于“感受质”（qualia，指主观意识体验的实例）的内在/外在主义，前者认为主观感受由主体内部的状态决定，后者反之。

如果认为意义随附于“人加笔记本”的整个系统，它可以相对于颅骨是外在的，同时相对于延展系统是内在的。故我们还可以区分延展心智的内在/外在主义者与 skull / bone 的内在/外在主义。

有一组研究心智的取向称为“The 4E approach to mind”，其中的主张有：
- 延展心智（extended mind）
- **嵌入心智**（embedded mind）：认知发生在具体环境中，并会利用环境提供的线索和资源
- **具身心智**（embodied mind）：身体的感觉、姿势、动作能力和生理状态会影响认知
- **生成/施为心智**（enactive mind）：主体通过行动和感知与环境互动，逐步形成对周围世界的理解

### 延展认知与延展知识
随着人越来越依赖技术，是否每次使用工具都只是认知主体调用一个外部工具？Pritchard 的回答是：在适当条件下，技术可以成为认知过程本身的一部分。**延展认知**（extended cognition）指认知过程并不完全发生在主体的皮肤与颅骨之内，而包含技术或其它行动者等外部因素。

认知延展也可以是社会性的：其他人能够共同构成一个认知过程。因此**延展知识**（extended knowledge）就是经由延展认知过程取得的知识；更准确地说，是由其构成部分超出主体皮肤与颅骨的认知过程所产生的知识。

Pritchard 用“神经媒介”（neuromedia）指一种特殊的认知增强：技术升级介入主体的认知过程，但技术大多隐藏在皮肤之下，并且使用得如此无缝，以至于主体往往没有意识到自己正在依赖它。它与通常的延展认知相似之处，是生物认知过程与非生物认知资源交织在一起；差异在于这些非生物资源大多位于皮肤和颅骨以内。

### 认知德性
技术增强还会引出理智德性的问题。**理智德性**（intellectual virtues）是受求真动机引导的认知能力与品格特质，通常通过训练获得并培养；例如理智谦逊、认真负责与坚持不懈。若良好生活部分地由德性生活构成，理智德性也就具有特别的价值，而不只是达成其他目的的工具。

## 知识的类型与知识的分析
### 知识论与认识论
“知识论”（theory of knowledge）与“认识论”（epistemology）在用法上有细微差异。“认识论”源于古希腊语 *ἐπιστήμη*，视语境可指：知识、科学[^science]或理解；相应的动词视语境可指知道、理解或亲知（be acquainted with）。

知识论/认识论在哲学中具有一种基础地位，因为哲学研究、哲学争论和哲学主张不可避免地会提出知识论的/认识论
的问题。例如，Welbourne 对《理想国》评述，其中的哲学王将主权政治权威与认知权威结合在一起，是正义与正当生活等问题上的专家，具有认知的和政治的双重权威。

### 知识的类型
我们区分几种知识：
- **命题知识**（propositional knowledge），即“知道如是”，形式为 $S$ 知道 $p$；其内容是命题，也就是陈述句所表达的语义内容
- 能力知识/技能知识/如何（行事）的知识（skill knowledge / ability knowledge / knowledge how），即“知道如何”，以 Ernest Sosa 为例：
    - 关于能力，SSS 条件是技能（Skill/Seat）条件、体态（Shape）条件、形势/情境（Situation）条件
    - 关于知识，AAA 说明是准确性/成功（Accuracy），即达成了尝试的目的；灵巧或能力（Adroitness）与“恰切性”（Aptness），即准确性展现了熟练性
    - 区分“构成性的德性”（constitutive virtues）与“辅助性的德性”（auxiliary virtues）
    - 完满的知识（knowing full well）
- 关于（对象）的知识/亲知（knowledge of O / knowing of O / acquaintance），即认识某个对象或个体，回忆 Russell 认为的亲知只有感知觉材料、共相与自我
- 良知、良能/动力之知“S knows to …”，知行问题，在中国思想传统有孟子、王守仁等

### 命题知识的初步分析
关于命题知识一般有以下三个条件：
- “真”之条件（truth requirement）
- “信念”之条件（belief requirement）：若 $S$ 知道 $p$，则 $S$ 相信 $p$；但 Williamson 式的“知识优先”观点则拒绝把知识分析为由信念等概念构成
- “荣誉”/“成功”/“规范性”之条件（credit / success / normativity requirement）：有争论，如要求认知的正当性（“有理由相信”）、在行动中表现为知道

经典的“受辩护的真信念”定义（justified true belief，JTB）因此将命题知识分析为：

$$
S \text{ knows that } p \coloneqq
\begin{cases}
    S \text{ believes that } p \cr
    p \text{ is true} \cr
    S \text{ is justified in believing } p
\end{cases}
$$

### Gettier 问题
Gettier 问题通过提出思想实验[^thought-experiment]质疑 JTB 并不是充分条件。

其本人给出的第一个案例是：假设 Smith 与 Jones 申请某职位，并假设 Smith 有很强的证据（如有人告诉他 Jones 会最终得到职位，而他数了硬币个数）认为，“Jones 将会得到职位”且“Jones 口袋里有十枚硬币”。他于是推断，“将得到职位的那个人口袋里有十枚硬币”。假设实际上发生的是 Smith 自己得到了职位且口袋里有十枚硬币，则“将得到职位的那个人口袋里有十枚硬币”是受辩护的真信念，但一般不认为是知识。

第二个更怪异的案例是：假设 Smith 有很强的证据认为“Jones 拥有一辆 Ford 车”，又假设 Smith 有一个好友 Brown，Smith 随机列举了三个地点并考虑三个命题“Jones 拥有一辆 Ford 车或者 Brown 在 Boston”、“Jones 拥有一辆 Ford 车或者 Brown 在 Barcelona”、“Jones 拥有一辆 Ford 车或者 Brown 在 Brest-Litovsk”，但他不知道 Brown 实际上在哪。假设实际上发生的是 Jones 不拥有 Ford 车而 Brown 恰好在 Barcelona，则“Jones 拥有一辆 Ford 车或者 Brown 在 Barcelona”是受辩护的真信念，却不是知识。

对此，人们会质疑通过假信念推导出真信念是否真的能得到辩护？有一些案例预设得更少。如停止的钟表案例：设 John 一天早上下楼时看到钟上显示 8:20，因此相信现在是 8:20，但实际上钟在 24 小时之前停了。其可以辩护：自己通常在这个时间下楼、时钟的过往表现可靠。

又如伪谷仓案例：Henry 身处伪谷仓之乡，将车停在了该区域仅存的真正的谷仓前，那么他知道那是谷仓吗？

---

关于 Gettier 问题的研究将它们分成两组。在第一组中，案例的奇特情况使得认知途径/通路/方法出现了问题；第二组中存在高风险性要素，但事实上未起效：

| “有助益的” | “危险的” |
| :---: | :---: |
| Gettier 本人的案例Ⅰ与Ⅱ<br>“山上的绵羊”案例<br>“吴先生/尤先生”案例<br>“停止的钟表”案例 | “伪谷仓”案例<br>“刺杀事件的新闻报道”案例<br>“恶作剧的邮件”案例 |

对于第二组案例，我们可以讨论，如何排除风险呢？这类案例可以通过概括转化为怀疑论论证。课上提及，相关研究通常只考虑第一组案例。对于第二组案例，为了避免引出怀疑论问题，一种回应承认主体具有某种层次的知识。[^knowledge-level]

Pritchard 指出可以公式化地建构第一类 Gettier 案例：一、假设一名认知主体以一种通常会导致产生假信念的方式形成了信念；二、在相关案例中加入一些细节，以确保该认知主体的信念是得到辩护的；三、在给定的这一案例中，其信念恰好是真的。于是我们称“认知的运气”（epistemic luck）、“反运气的知识”（anti-luck knowledge）。

Zagzebski 指出，假设知识被定义为真信念加上某个 C 条件，核心问题是真信念与 C 条件之间的关系。如果 C 蕴含相关的信念为真，那么很可能过于苛刻，容易导致怀疑论问题；如果 C 不蕴涵相关的信念的为真，那么就可以构造进一步的 Gettier 案例。[^puzzle]

对于 Gettier 问题，有大量的理论被提出，包括但不限于可挫败性说明、无虚假假设说明、因果说明、敏感性说明、安全性说明、相关替代选项理论、能力/胜任性说明……以及“我们是否应该尝试定义知识”的讨论，提出“知识第一”知识论，认为知识是同信念一样的初始概念。Pritchard 指出没有简单的回答，也没有简单的弥补方法，相反，需要一种对知识全新的理解方式，这种方式要求世界给予更多的“合作”（greater co-operation on the part of the world），而不仅仅是所涉及的信念为真。

---

[^idea-theory-of-meaning]: 解释成纯观念其实应该是可以的，但我们希望发展一点应用的理论。
[^intensional-content]: 在可能世界语义学中，可理解为从可能世界到外延的函数。
[^principle-of-charity]: “总有大儒为我辩经。”
[^winged-horse]: 在 Russell 看来“The winged horse is winged”假。直觉上可能认为其真，解释为把它放在虚构语境中。
[^vague]: 不能像查字典排除歧义一样用技术手段澄清。
[^universal]: 共相指能够由多个不同事物共同具有的性质或关系，如“白性”、“相似性”、“在……左边”，故既包括性质，也包括关系。与它相对的是殊相（particulars）。
[^semantic-ascent]: Quine 提出的研究策略，把关于对象或事物的讨论转化为关于语言、词语或命题的讨论。
[^kripke-arg-2]: 我对此反驳：描述可能还包含这个属性：“名字叫‘Feymann’”，这里‘Feymann’是一个字符串，不会产生循环的问题。回应是，可以构造反事实情境去反驳这一点，而且这个观点恰恰证明了描述理论的失败。
[^natural-kind]: 我不认同这些例子。实际上哪些分类真正对应自然类本身仍是形而上学与科学的问题。
[^argument-from-doubt]: 这是认识论层面的问题，需要辩护。一个人也可能怀疑“晨星存在”而不怀疑“昏星存在”。在关于相信、知道、怀疑的语境中，不能不加限制地用同一对象的另一名称替换原名称。
[^conceivability-argument]: 仅仅是可设想不具有论证效力。Descartes 在这里强调：可以清晰明了地设想。可设想性如何过渡到形而上学可能性仍需讨论，如 Kripke 会认为晨星与昏星分离是不可能的。
[^self-locating-belief]: 可以对比 Perry 关于自我定位信念（self-locating belief）、自我知识（self-knowledge）的理论：把握关于某个人、地点或时间的事实，与把握“我”、“这里”、“现在”所表达的内容之间，有什么关系？
[^swampman-meaning]: 我倾向于关于思想内容的内在主义：完整的当下内部物理状态足以决定语言理解与思想内容，因此直觉上反对 Davidson 对刚出现的沼泽人没有相应内容的判断：考虑沼泽人说“我是妈妈生的”，我认为它理解这句话，只是对自己的经历判断错误。
[^swampman-remark]: 讨论时需要注意区分颗粒度。神经网络的激活模式是物理实现层面的描述；这里考虑的是语言与语义内容。
[^science]: 这里是广义的，指系统性、体系化的知识。
[^thought-experiment]: 实际上存在对应现实案例。之后会看到的分类中第一类案例对应有因弗戈登兵变；第二类案例对应有原始人类遗迹周边的猴群案例（猴子敲击石头产生截面，舔截面来补充无机盐，唾液会造成一定腐蚀，而附近恰好有旧石器时期的遗址）。
[^knowledge-level]: 区分低级的“动物性的知识”（animal knowledge）与高级的“反思性的知识”（reflective knowledge）。
[^puzzle]: “哲学问题就是两头堵比较有意思。”
