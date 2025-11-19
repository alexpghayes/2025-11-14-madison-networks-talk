#import "@preview/polylux:0.4.0": *
#import "@preview/metropolis-polylux:0.1.0" as metropolis
#import metropolis: bright, brighter, focus, new-section

#show: metropolis.setup.with(
  text-font: "Charter",
  math-font: "Tex Gyre Pagella Math",
  code-font: "Fira Code",
  text-size: 23pt,
)


#slide[
  #set page(
    header: none,
    footer: text(
      size: 0.7em,
      fill: gray,
    )[Heads up: talk starts with two minutes of easy audience participation! Grab a pencil and paper!],
    margin: 3em,
  )


  #text(size: 1.3em)[
    *Mapping Social Networks on a Budget*
  ]

  Using Aggregated Relational Data in Development Economics

  #metropolis.divider

  #set text(size: .8em, weight: "light")
  Alex Hayes

  November 14, 2025\
  University of Wisconsin-Madison
]


#slide[
  = On a piece of paper, or on your phone, write down...

  #toolbox.side-by-side(gutter: 8mm)[
    == Left side of the room
    #v(1em)
    Names of people in the department who you go to for professional advice
  ][
    == Right side of the room
    #v(1em)
    How many people you know in the department who study networks
  ]

  #align(center)[
    #v(2em)
    #text(gray)[Raise your hand when you're done!]
  ]
]

#slide[
  = Agenda

  #metropolis.outline
]

#slide[
  = This is joint work with my postdoc advisor\* and several others

  #toolbox.side-by-side(gutter: 3mm)[
    #align(center)[
      #image("arun.webp", height: 50%)

      Arun Chandrasekhar\* \
      #text(size: 0.8em)[Stanford Economics]
    ]
  ][
    #align(center)[
      #image("tyler.jpg", height: 50%)

      Tyler McCormick \
      #text(size: 0.8em)[U. Washington Statistics]
    ]
  ][
    #align(center)[
      #image("emily.jpg", height: 50%)

      Emily Breza \
      #text(size: 0.8em)[Harvard Economics]
    ]
  ]
]

#new-section[Collecting network data]

#slide[
  = Development economists run enormous experiments on networks

  _Example 1_: Randomizing access to micro-credit amongst 75 villages in Karnataka, India, mapping out networks for 16,476 households @banerjee2024b

  #v(2em)

  #uncover(2)[
    _Example 2_: Randomizing whether information goes to an entire village or just a few seed households in each village, amongst 225 villages in Odisha, India @banerjee2024d
  ]
]

#slide[
  #show: focus
  Measuring social networks in person is very expensive
]

#slide[
  = Measuring social networks in person is very expensive

  #toolbox.side-by-side(gutter: 12mm, columns: (1fr, 1.5fr))[

    #set text(size: 13.5pt)

    #align(center)[
      #table(
        columns: (18em, 5em),
        align: (left, center),
        stroke: none,
        inset: 5pt,

        table.hline(stroke: 0.5pt),

        [_Panel A. Assumptions_], [],

        table.hline(stroke: 0.5pt),
        [Project duration (months)], [8.2],
        [Number of villages], [120],
        [Census sampling rate (percent)], [100],
        [Fully enumerated census], [Yes],
        [Sampling rate (percent)], [100 %],

        table.hline(stroke: 0.5pt),
      )
    ]
  ][

    #set text(size: 13.5pt)

    #align(center)[
      #table(
        columns: (15em, 8em, 10em),
        align: (left, right, right),
        stroke: none,
        inset: 5pt,

        [], [Total cost (\$)], [Per village cost (\$)],
        table.hline(stroke: 0.5pt),

        [_Panel B. Costs_], [], [],

        table.hline(stroke: 0.5pt),
        [Variable], [], [],
        [#h(1em)Census], [29,904], [249],
        [#h(1em)Networks survey], [84,954], [708],
        [#h(1em)Data entry and matching], [14,284], [119],
        [#h(1em)Tablet rentals], [8,584], [72],

        [Fixed], [], [],
        [#h(1em)Project staff salaries], [20,185], [168],
        [#h(1em)Travel], [1,617], [13],
        [#h(1em)J-PAL training/staff meetings], [1,916], [16],
        [#h(1em)Office expenses], [3,047], [25],

        [OH], [], [],
        [#h(1em)J-PAL IFMR OH (15 percent)], [24,674], [206],
        table.hline(stroke: 0.5pt),

        [Total cost], [_189,164_], [1,576],
        table.hline(stroke: 1pt),
      )
    ]
  ]

  #v(1em)
  #align(center)[#text(size: 13.5pt)[Typical costs estimated by J-PAL and reported in Table 4 of @breza2020]]
]


#slide[
  = One alternative is to collect _Aggregated Relational Data (ARD)_

  #toolbox.side-by-side(gutter: 5mm)[
    == Traditional surveys
  ][
    == ARD surveys
  ]
  #v(2em)


  #toolbox.side-by-side(gutter: 5mm)[

    #v(1em)

    - Who do you go to for advice?

    - Who do you visit?

    - Who lends kerosene or rice to you?
  ][
    How many people do you know who...

    - gave birth to twins?

    - completed a college degree?

    - own a tractor?
  ]
]

#slide[
  #show: focus
  Collecting Aggregated Relational Data costs 20-30% as much a full network survey
]

#slide[
  = ARD is _much cheaper_ to collect and _preserves privacy_

  #align(center)[

    #set text(size: 14pt)

    #table(
      columns: (15em, 8em, 10em, 8em, 10em),
      align: (left, right, right, right, right),
      stroke: none,
      inset: 5pt,

      [],
      table.cell(colspan: 2, align: center)[Traditional network survey],
      table.cell(colspan: 2, align: center)[ARD survey],
      [], [Total cost (\$)], [Per village cost (\$)], [Total cost (\$)], [Per village cost (\$)],
      table.hline(stroke: 0.5pt),

      [_Panel B. Costs_], [], [], [], [],
      [Variable], [], [], [], [],
      [#h(1em)Census], [29,904], [249], [12,816], [107],
      [#h(1em)Networks survey], [84,954], [708], [4,486], [37],
      [#h(1em)Data entry and matching], [14,284], [119], [], [0],
      [#h(1em)Tablet rentals], [8,584], [72], [1,026], [9],

      [Fixed], [], [], [], [],
      [#h(1em)Project staff salaries], [20,185], [168], [7,959], [66],
      [#h(1em)Travel], [1,617], [13], [638], [5],
      [#h(1em)J-PAL training/staff meetings], [1,916], [16], [1,886], [16],
      [#h(1em)Office expenses], [3,047], [25], [1,201], [10],

      [OH], [], [], [], [],
      [#h(1em)J-PAL IFMR OH (15 percent)], [24,674], [206], [4,502], [38],
      table.hline(stroke: 0.5pt),

      [Total cost], [_189,164_], [1,576], [_34,512_], [288],
      table.hline(stroke: 1pt),
    )
  ]

  #v(1em)
  #align(center)[#text(size: 13.5pt)[Costs estimated by J-PAL and reported in Table 4 of @breza2020]]
]

#slide[
  = Pragmatically, there are number of challenges using ARD

  - How should you analyze the data?

  - What questions should you ask?

  - How many questions should you ask?
]

#new-section[ARD in low-rank networks]

#slide[
  = The goal: estimate parameters in low-rank networks using ARD

  == Data

  $
          A & in {0, 1}^(n times n) quad quad && "network adjacency matrix" quad quad && #text(bright)[unknown] \
          W & in RR^(n times k) quad quad     && "traits matrix" quad quad            && "observed" \
    Y = A W & in RR^(n times k) quad quad     && "ARD count matrix" quad quad         && "observed"
  $

  #v(1em)

  == Low-rank network assumption

  #v(1em)

  $EE(A mid(|) X) = U S U^top = X X^top$ with rank $k$

  _Goal_: estimate $U$ and $S$ using the information in $Y$ and $W$
]


#slide[
  = Intuition for why estimation should be possible

  _Intuitively:_ $"col"(Y) = "col"(A W) subset "col"(A)$

  In the population:

  $
    EE(Y mid(|) X) & = EE(A mid(|) X) space W \
                   & = U underbrace(S U^top space U_W S_W, B space = space Q_U S_B Q_V^top) V_W^top \
                   & = underbrace(U Q_U, U_cal(Y)) underbrace(S_B, S_cal(Y)) underbrace(Q_V^top V_W^top, V_cal(Y)^top)
  $

  Left singular vectors of $EE(Y mid(|) X)$ are left singular vectors $EE(A mid(|) X)$, subject to unknown rotation $Q_U$

]

#slide[
  = A number of intuitive assumptions are needed for identification

  In order to ensure that $EE(Y mid(|) X)$ has $k$ non-zero singular values, we assume:

  + Low rank network structure. $EE(A mid(|) X) = rho_n U S U^top$ with rank $k$

  + Sufficient number of traits. The trait matrix $W in RR^(n times k)$ has rank $k$.

  + Traits explain latent variation in all directions. $0 lt sigma_k (U^top U_W)$. Note that $sigma_k (U^top U_W) in [0, 1]$.

  #v(2em)
  Identification follows from Corollary 2.4 of #cite(<li1999>, form: "prose") via

  $
    sigma_k (S) space sigma_k (S_W) space sigma_k (U^top U_W) <= sigma_k (EE(Y mid(|) X)) <= sigma_1 (S) space sigma_1 (S_W) space sigma_k (U^top U_W).
  $
]

#slide[
  = ARD data can be used to estimate population singular vectors $U$

  Let $tilde(U) tilde(S) tilde(V)^top$ be the rank $k$ SVD of $Y in RR^(n times k)$. Additionally assume

  + the average degree is growing ($n rho_n$ is $Omega(log n)$)

  + and the traits are well-conditioned ($kappa(\W)$ is $cal(O)(1)$).

    Then, with high probability,

  $
    norm(tilde(U) - U Q)_(2 arrow oo)
    lt.eq (C log n) / (#text(fill: bright)[$sigma_k (U^top U_W)$] space n rho_n)
  $

  If we saw the network $A$, would use SVD of $A approx hat(U) hat(S) hat(V)^top$ with estimation error
  $
    norm(hat(U) - U Q)_(2 arrow oo)
    lt.eq (C log n) / (n rho_n)
  $
]

#slide[
  = ARD data can estimate population singular values $S$ (conjecture)

  In expectation

  $
          EE(Y) & = U S U^top W \
    U^top EE(Y) & = S U^top W
  $

  so if we have good estimates of $U$ and $EE(Y)$, we can estimate singular values by minimizing over diagonal matrices $S$

  $
    norm(U^top EE(Y) - S U^top W)_F
  $

  This has a closed form solution, and plugging in $tilde(U)$ for $U$ and $Y$ for $EE(Y)$

  $
    s_i = (U^top EE(Y) W^top U)_(i i) / (U^top W W^top U)_(i i) quad quad quad quad breve(s)_i = (tilde(U)^top Y W^top tilde(U))_(i i) / (tilde(U)^top W W^top tilde(U))_(i i)
  $
]

#slide[
  = ARD data can estimate population singular values $S$ (conjecture)

  _Conjecture (unproven)_: $abs(s_i - breve(s)_i) = cal(O)(abs(s_i - hat(s)_i))$

  This seems to be true in simulations, proof in progress

  #v(1em)

  Challenge: $breve(s)$ is not rotationally invariant but $tilde(U)$ only estimates $U$ up to an unknown rotation $Q_U$
]

#slide[
  = These spectral estimators are easier to use than past estimators

  #cite(<mccormick2015>, form: "prose") propose a Bayesian estimator under a Hoff model

  #v(1em)
  #toolbox.side-by-side(gutter: 5mm)[
    === MCMC Estimator
  ][
    === Spectral Estimator
  ]

  #v(1em)

  #toolbox.side-by-side(gutter: 5mm)[

    - MCMC takes _several days on a cluster_ on #cite(<breza2023a>, form: "prose") data

    - Traits must be _binary_

    - Traits must be _mutually exclusive_
  ][
    - Truncated SVD takes _15 seconds on a laptop_ on #cite(<breza2023a>, form: "prose") data

    - Traits can be _real-valued_

    - Traits do not need to be _mutually exclusive_
  ]
]

#slide[
  = Too few traits? Bad! Too many traits? Uninformative traits? Okay!

  #align(center)[
    #image("figures/slides/simulations/sin-theta.png")
  ]
]

#new-section[Designing ARD surveys]


#slide[
  #show: focus

  Current advice on designing ARD surveys:

  "Ask 5-8 ARD questions"

  #v(1em)

  This is where _people get stuck_
]

#slide[
  = We offer advice about how to design ARD surveys in two settings

  1. Experimenter must design survey using only domain knowledge (cannot run pilot study)

  #align(center)[$sigma_k (U^top U_W)$ unknown]

  #v(1em)
  2. Experimenter can run a pilot study where they collect full network data on one of several networks they are interested in

  #align(center)[$sigma_k (U^top U_W)$ estimable]
]

#slide[
  = Designing ARD surveys using only domain knowledge

  Want $W$ that maximizes $sigma_k (U^top U_W)$

  #v(1em)

  - Choose traits that explain as much homophily in the network as possible

  - Having too many traits is fine (but possibly expensive)

  - Traits must explain variation in every dimension of latent node embeddings (predict membership in all blocks in a blockmodel)

  - You need some estimate of the number of groups in your network $k$, and you must have at least $k$ linearly independent traits.

  - Avoid collinear and rare traits
]

#slide[
  = Need to know something (but not everything!) about the network

  #align(center)[
    #image("figures/slides/simulations/sin-theta.png")
  ]
]


#slide[
  = What traits would you select if you had a pilot network?

  #align(center)[Slight context switch: want to measure _multiple networks_]


  #v(1em)
  #toolbox.side-by-side(gutter: 5mm)[
    #align(center)[
      #image("figures/slides/blockmodel.png")
    ]
  ][
    Many candidate traits for each node:

    - age
    - sex
    - income
    - etc
  ]

  #align(center)[Want to select number of traits $k$ and the $k$ most informative traits]
]

#slide[
  = We propose a greedy method to select traits using pilot data

  + Choose the _largest village_ as the pilot network

  + Estimate $k$ via network CCA proposed in #cite(<fuchs-kreiss2025>, form: "prose")

    - Permutation test of dimension of shared subspace of $A$ and $W$

  + Estimate $k$ dimensional spectral embedding $hat(X) = hat(U) hat(S)^(1\/2)$

  + Use the group LASSO to predict $hat(X)$ from $W$

    - #cite(<fuchs-kreiss2025>, form: "prose") justifies use of group LASSO here

  + Keep the first $k$ features to enter the model

  #v(1em)
  #align(center)[
    #text(fill: gray, size: 0.8em)[\*Simulations forthcoming, but initial experiments are quite promising]
  ]
]

#slide[
  = Pilot trait selection methods applied to villages in Karnataka
  #toolbox.side-by-side(gutter: 5mm)[
    #align(center)[
      #image("figures/slides/karnataka-village-2.png")
    ]
  ][
    Village \#2 of 75 (211 households)

    6 traits selected:

    - _caste_
    - _sub-caste_
    - _house ownership status_
    - _num rooms in house_
    - electricity (yes/no/subsidized)
    - occupation
    - sex
  ]
]

#slide[
  = Pilot studies in different villages select different traits
  #align(center)[
    #image("figures/slides/microfinance-selected-traits.png")
  ]
]

#new-section[Open questions]

#slide[
  = Work in progress: justifying network subsampling

  What if we

  + collect ARD counts $Y$ for 30\% of network, traits $W$ for 100\% of network,

  + impute latent positions $X$ for other 70\% of missing using traits.

  #v(2em)

  Collect ARD for all nodes: 30% of full network collection cost

  Collect ARD for 30% of nodes: 20% of full network collection cost
]

#slide[
  = What if you interested in features of networks other than RDPG parameters?


]

#slide[
  = Downstream inference with ARD estimates with a single network

  $T(A)$ a network statistic (e.g. clustering coefficient)

  + Compute $tilde(P) = tilde(U) breve(S) tilde(U)^top$

  + For $b = 1, ..., B$:

    + Simulate $A_(i j) ~ "Bernoulli"(tilde(P)_(i j))$

    + Compute $T(A)_b$

  + Take average of $T(A)_b$ and use average in downstream analysis

    #text(fill: gray, size: 0.8em)[
      \* Often analyzing at the network level rather than node-level

      \*\*Closely related to network bootstrapping of #cite(<levin2025>, form: "prose")
    ]
]

#slide[
  = Example: decreasing network density with microfinance access

  - 62 villages in Hyderabad: half receive access to microfinance

  - What impact does treatment have on network structure?

  #v(1em)

  #align(center)[
    `lm(clustering_coefficient ~ microcredit_available)`
  ]

  #table(
    columns: (12em, 7em, 7em, 7em),
    align: (left, right, right, right),
    stroke: none,
    inset: 10pt,

    [], [Full data], [ARD (Hoff)], [ARD (RDPG)],
    table.hline(stroke: 0.5pt),

    [Intercept], [0.4427], [0.4364], [0.475],
    [Micro-credit available], [-0.0655], [-0.0901], [-0.122],
    table.hline(stroke: 1pt),
  )

]

#slide[
  = Open questions

  - Is the relationship between covariates and network structure the same across different networks?

  - When does network bootstrapping/downstream inference work?

    - What are the tradeoffs between single-network and multiple-network experiments?
]

#slide[
  = Takeaways

  - Lots of economists want to collect ARD data

  - Economists don't know how to design ARD surveys

  - We proposed a way to estimate RDPG parameters with ARD data

  - Downstream inference using estimated parameters is an open problem
]

#slide[

  = Thank you! Questions? Comments?

  #toolbox.side-by-side(gutter: 3mm, columns: (1fr, 1fr))[

    We showed how to estimate RDPG parameters using Aggregated Relational Data and suggested ways to choose traits for ARD surveys

    #v(2em)

    #set list(marker: none)

    #align(left)[

      #set text(size: 0.8em)

      #list(
        [#box(image("figures/icons/bluesky.svg", height: 1em, fit: "contain"), baseline: 5pt) #h(0.5em) #link(
            "https://bsky.app/profile/alexpghayes.com",
          )[\@alexpghayes.com]],
        [#box(image("figures/icons/envelope.svg", height: 1em, fit: "contain"), baseline: 5pt) #h(0.5em) #link(
            "mailto:alexpgh@stanford.edu",
          )[alexpgh\@stanford.edu]],
        [#box(image("figures/icons/wordpress.svg", height: 1em, fit: "contain"), baseline: 5pt) #h(0.5em) #link(
            "https://www.alexpghayes.com",
          )[alexpghayes.com]],
        [#box(image("figures/icons/github.svg", height: 1em, fit: "contain"), baseline: 5pt) #h(0.5em) #link(
            "https://github.com/alexpghayes",
          )[github.com/alexpghayes]],
      )
    ]
  ][
    #image("figures/slides/simulations/sin-theta-last-slide.png")
  ]

  // #align(center)[
  //   #text(gray, size: 0.8em)[These slides are available at github.com/alexpghayes/2025-11-14-madison-networks]
  // ]
]




#slide[
  #bibliography("ard-trait-selection.bib", style: "apa")
]
