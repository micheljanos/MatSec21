breed [individuals individual]
breed [authorities authority]
undirected-link-breed  [connections connection]
undirected-link-breed [relations relation]

globals
[
  N                                   ;; the number of individuals
  Na                                  ;; the number of authority
  Np                                  ;; the number of friends
  u                                   ;; rate of interact-with-authority, with this term we can avoid that opinion is changed by more than u
  T                                   ;; sets the position of the threshold where positive influence turns into negative influence
  γ
  Ma                                  ;; number of links of authorities
  Cluster-coeff                       ;; clustering coefficient
  polarisation
  polar0
  opinion-list

]

turtles-own
[
  opinion
  Wij                                 ;; the influence weight of peers
  Wia                                 ;; the influence weight of authorities
  peerinfluence                       ;; the influence of peers
  authorityinfluence                  ;; the influence of authorities
  connected?
  myfriends
  myauthority
]

;;;------------------;;;
;;; SETUP PROCEDURES ;;;
;;;------------------;;;

to setup

  clear-all
  set-default-shape authorities "star"                             ;; create a number of authorities that deliver different information
  set N Number-of-individuals
  set Na Number-of-authority
  set Np network-degree
  set u rate-of-change
  set T posi/nega-threshold                                         ;; negative ifluence when t < 1; positive when t = 1
  set γ authority-weight                                              ;; possiblities of interacting with authorities
  set Ma Authority-reach
  set opinion-list []
  ask patches [set pcolor green - 1]
  create-authorities Na                                             ;; create Na hubs
  [
    setxy random-xcor random-ycor
    if Na = 2 [ask authority 0 [setxy 8 8] ask authority 1 [setxy -8 -8]]
    if Na = 3 [ask authority 0 [setxy 8 8] ask authority 1 [setxy 0 -8] ask authority 2 [setxy -10 8]]
    set size 2
    setup-AUopinions
  ]

  create-individuals N                                               ;; create normal agents
  [
    set shape "person"
    set size 1.2
    setxy random-xcor random-ycor
    setup-INopinions
    set color scale-color yellow opinion 0 1                         ;; Set color shades based on opinion values
    set label precision opinion 1                                    ;; label agents with their opinions
    set label-color red
    set Wij 0
    set Wia 0
    set peerinfluence 0
    set authorityinfluence 0
  ]
  setup-networks                                                   ;; build social networks between agents
  ask individuals [
    set connected? 0
    set myfriends link-neighbors with [who >= Na]
    set myauthority link-neighbors with [who < Na]
  ]
  set polarisation standard-deviation [opinion] of individuals

  reset-ticks
end

to setup-INopinions

  ; beta distribution
  if (Opinion-distribution = "Beta-model") [
    set opinion beta-distribution alpha-value beta-value
  ]
  ; bi-polarization
  if (Opinion-distribution = "Bimodal" ) [
    set opinion bimodal-opinion-random 10 2 2 10
  ]

end

to setup-AUopinions

  if Na = 1 [set opinion Audisagreement]
  if Na = 2 [ask authority 0 [set opinion (0.5 + 0.5 * Audisagreement)]
    ask authority 1 [set opinion (0.5 - 0.5 * Audisagreement)]]
  if Na > 2 [set opinion Audisagreement * who / (Na - 1)]          ;; max centralisation => evenly distribution of opinions
  If Auopinion-equal? = true [ask authorities [set opinion 1]]     ; set opinion random-normal-trunc AuOpinion 0.5 0 1     ;; normal distribution

end

;;;---------------;;;
;;; GO PROCEDURES ;;;
;;;---------------;;;

to go
  ;if ticks > 300 [stop]
  set opinion-list []
  ask individuals [
    updatewithpeers
    updatewithauthority
    update-opinion
    set color scale-color yellow opinion 0 1
    set label precision opinion 1
    set label-color red
  ]
  ; output opinions by orders
  foreach sort [who] of individuals [i -> set opinion-list lput [opinion] of turtle i opinion-list]
  ;  print opinion-list
  plot-results
  tick

end

;; affected by friends and authority simultaneously
to update-opinion

  ;set opinion opinion + u / (N + Na) * (peerinfluence + authorityinfluence)  ;; the influence of authority is too large
;  ifelse Na > 0
;  [set opinion opinion + (((1 - u) / N) * peerinfluence + (u / Na) * authorityinfluence)]
;  [set opinion opinion + peerinfluence / N]

 ; let Nia count myauthority
  let Nip count myfriends

  if (myauthority != 0 and Nip > 0) [set opinion opinion + u * (((1 - γ) / Nip) * peerinfluence + γ * authorityinfluence)]
  if (myauthority = 0 and Nip > 0) [set opinion opinion + u * peerinfluence / Nip]
  if (myauthority != 0 and Nip = 0) [set opinion opinion + u * authorityinfluence]

  if opinion < 0 [set opinion 0]
  if opinion > 1 [set opinion 1]

end

to updatewithpeers

  ; calculate social influence from peers

  if (count myfriends > 0)[
    ; talk with friends one by one
    let friends-order sort myfriends
    let dj [ ]                                                         ;; opinion difference list [di1, di2, di3]
    set Wij [ ]                                                        ;; weight list
    foreach friends-order [i -> set dj (lput (disagreement i self) dj) ]
    foreach dj [i1 -> ifelse (abs i1 <= T) [
      ; idv=1 => S=1 (linear)
      set Wij (lput (((T - abs i1) / T) ^ idv) Wij)
      ]
      [
        set Wij (lput (- (((abs i1 - T) / (1 - T)) ^ idv)) Wij)
      ]
    ]

    let peerinfluencelist (map [[item1 item2] -> item1 * item2] Wij dj)
    set peerinfluence sum peerinfluencelist
  ]

end

to updatewithauthority

  ; calculate social influence from authority

  if (count myauthority > 0)[
    let authority-order sort myauthority
    let da [ ]
    set Wia [ ]
    foreach authority-order [
      j -> set da (lput (disagreement j self) da)
    ]

    foreach da [
      j1 -> ifelse (abs j1 <= T)
      [
        set Wia (lput (((T - abs j1) / T) ^ (1 / pdi)) Wia)
      ]
      [
        set Wia (lput (- (((abs j1 - T) / (1 - T)) ^ (1 / pdi))) Wia)
      ]
    ]

    let authorityinfluencelist (map [[item1 item2] -> item1 * item2] Wia da)
    set authorityinfluence sum authorityinfluencelist
  ]

end

;;;-----------------;;;
;;; PLOT RESULTs ;;;
;;;-----------------;;;

to plot-results

  ; 1. plot clustering coefficient
  let actchoice 0
  let nrc 0
  let nrn 0
  ask turtles [
    set actchoice opinion
    ask link-neighbors [
      set nrn nrn + 1
      ; to gauge the consistency between the agent and their neighbors. clustering
      if abs (opinion - actchoice) < 0.2 [set nrc nrc + 1]]
  ]
  set Cluster-coeff nrc / nrn
  set-current-plot "Clustering"
  plot Cluster-coeff

  ; 2. plot social influence
  set-current-plot "Social-influence"
  set-current-plot-pen "peers"
  let ave-peerinf sum [peerinfluence] of individuals
  plot (1 - u) *  ave-peerinf
  set-current-plot-pen "Au"
  plot u * sum [authorityinfluence] of individuals

  ; 3. plot polarisation: standard deviation
  set polarisation standard-deviation [opinion] of individuals

;  let ave-opinion mean [opinion] of individuals
;  let temlist []
;  foreach [opinion] of individuals [jj -> set temlist (lput ((jj - ave-opinion) ^ 2) temlist)]
;  set polarisation (sum temlist) / (N - 1)
 ; if ticks = 1 [ set polar0 polarisation ]
;


end

;;;-----------------;;;
;;; Social networks ;;;
;;;-----------------;;;

to setup-networks

    ; set links between authority and individuals, called connections
  if Na > 0
    [while [count connections < Ma * 0.01 * N]
      [
        let non-connected individuals with [connected? != 1]
        ask one-of authorities
        [
          let choice0 (min-one-of non-connected [distance myself])
          if (choice0 != nobody)
          [ create-connection-with choice0
            ask choice0 [set connected? 1]
          ]
        ]
      ]
  ]

    ; set links among individuals, called relations
  let num-links (Np * N)
  while [count relations < num-links]
  [
    ask one-of individuals
    [
      let choice0 (min-one-of (other individuals with [not relation-neighbor? myself]) [distance myself])
      if choice0 != nobody [ create-relation-with choice0]
    ]
  ]
;  ask relations [set hidden? false]
  ifelse show-indv-links?
  [ask relations [set hidden? false]]
  [ask relations [set hidden? true]]

end

;;;-------------------;;;
;;; Report PROCEDURES ;;;
;;;-------------------;;;

to-report disagreement [a b]                                  ;; a is other agent, b is self

  let d [opinion] of a - [opinion] of b
  report d

end

to-report calculate-center [agentset]

  let x mean [xcor] of agentset
  let y mean [ycor] of agentset
  report list x y

end

to-report beta-distribution [alpha beta]

  let XX random-gamma alpha 1
  let YY random-gamma beta 1
  ifelse (XX + YY = 0) [report 0][report XX / (XX + YY)]

end

to-report bimodal-opinion-random [alpha1 beta1 alpha2 beta2]

  ;; alpha1 and beta1 are the shape parameters of the first Beta distribution, which control the position and shape of the first peak
  ;; alpha2 and beta2 are the shape parameters of the second Beta distribution, controlling the position and shape of the second peak.
  let y random-gamma alpha1 1
  let v random-gamma beta1 1
  let w random-gamma alpha2 1
  let x random-gamma beta2 1
  let mode1 y / (y + v)
  let mode2 w / (w + x)
  ifelse random-float 1 < 0.5 [
    report mode1
  ] [
    report mode2
  ]

end
@#$#@#$#@
GRAPHICS-WINDOW
263
10
708
456
-1
-1
12.5
1
10
1
1
1
0
0
0
1
-17
17
-17
17
1
1
1
ticks
30.0

BUTTON
15
11
86
44
NIL
setup
NIL
1
T
OBSERVER
NIL
NIL
NIL
NIL
1

SLIDER
36
85
211
118
Number-of-individuals
Number-of-individuals
0
500
200.0
10
1
NIL
HORIZONTAL

SLIDER
35
126
211
159
Network-degree
Network-degree
0
20
4.0
1
1
NIL
HORIZONTAL

BUTTON
93
12
165
45
NIL
go
NIL
1
T
OBSERVER
NIL
NIL
NIL
NIL
1

BUTTON
170
12
243
45
NIL
go
T
1
T
OBSERVER
NIL
NIL
NIL
NIL
1

PLOT
730
10
1085
226
Opinion Distribution
Opinion
NIL
0.0
1.05
0.0
1.05
true
false
"" ""
PENS
"opinion" 0.05 1 -2674135 true "" "histogram [opinion] of turtles"

SLIDER
33
197
209
230
Number-of-authority
Number-of-authority
0
20
2.0
1
1
NIL
HORIZONTAL

SLIDER
32
238
208
271
Authority-reach
Authority-reach
0
100
50.0
10
1
%
HORIZONTAL

SLIDER
220
502
379
535
posi/nega-threshold
posi/nega-threshold
0
1
1.0
0.1
1
NIL
HORIZONTAL

SLIDER
32
349
213
382
idv
idv
0
5
1.0
0.1
1
NIL
HORIZONTAL

SLIDER
32
391
213
424
pdi
pdi
0
5
1.0
0.1
1
NIL
HORIZONTAL

SLIDER
219
541
379
574
rate-of-change
rate-of-change
0
1
0.17
0.01
1
NIL
HORIZONTAL

TEXTBOX
35
59
185
77
Individuals:
12
0.0
1

TEXTBOX
30
175
180
193
Authority:
12
0.0
1

TEXTBOX
33
331
183
349
Cultural dimension
12
0.0
1

TEXTBOX
225
480
375
498
Global setting
12
0.0
1

SLIDER
30
283
209
316
Audisagreement
Audisagreement
0
1
1.0
0.05
1
NIL
HORIZONTAL

PLOT
731
417
990
567
Clustering
NIL
NIL
0.0
1.0
0.0
1.0
true
false
"" ""
PENS
"pen-0" 1.0 0 -16777216 true "" ""

TEXTBOX
388
508
415
526
T
12
0.0
1

SLIDER
32
541
212
574
beta-value
beta-value
0
10
1.0
0.5
1
NIL
HORIZONTAL

SLIDER
31
503
213
536
alpha-value
alpha-value
0
10
1.0
0.5
1
NIL
HORIZONTAL

TEXTBOX
33
432
183
450
Initial distribution
12
0.0
1

PLOT
988
417
1248
567
Social-influence
NIL
NIL
0.0
1.0
0.0
0.0
true
true
"" ""
PENS
"peers" 1.0 0 -13345367 true "" ""
"Au" 1.0 0 -955883 true "" ""

TEXTBOX
473
465
714
504
Note: The brighter the color of agents, the greater the opinion
12
0.0
1

PLOT
731
229
1087
412
Polarisation
NIL
NIL
0.0
10.0
0.0
0.1
true
false
"" ""
PENS
"pen1" 1.0 0 -16777216 true "" "plot polarisation"

CHOOSER
31
452
216
497
Opinion-distribution
Opinion-distribution
"Beta-model" "Bimodal"
0

MONITOR
731
566
920
611
Authority opinion
[opinion] of authorities
17
1
11

SWITCH
558
501
711
534
show-indv-links?
show-indv-links?
0
1
-1000

TEXTBOX
389
550
539
568
u: speed up
12
0.0
1

SWITCH
558
544
713
577
Auopinion-equal?
Auopinion-equal?
1
1
-1000

SLIDER
218
582
379
615
authority-weight
authority-weight
0
1
0.2
0.1
1
NIL
HORIZONTAL

@#$#@#$#@
## WHAT IS IT?

Culture plays a pivotal role in shaping collective level processes, with implications for public opinion on such as COVID-19 vaccination. This model simulates the opinion dynamics of COVID-19 vaccination to examine especially how culture and centralization contribute to the opinion polarisation. Drawing from Hofstede's cultural dimension theory, we theoretically examine the influence of two key dimensions of culture, individualism/collectivism and power distance, on opinion formation of individuals within a dynamic and evolving context. 

## HOW IT WORKS?

The central concept illustrated here is that individual opinions are shaped by multiple factors, including one's own opinion, friends in their social network, and authorities with powerful influence. Moreover, this opinion-forming process is also subject to cultures and the level of centralization within the system.

## HOW TO USE IT

Set "Number-of-individuals" to determine the size of sustainable individuals.

Set "Network-degree" to determine how many network neighbors an individual has, that is, the number of friends.

Set "Number-of-authority" to determine the size of opinion leaders/authorities.

"Authority-reach" quantifies the extent to which individuals can be influenced, dictated by the number of authority links.

"Audisagreement" represents the opinion difference between authorities.

"idv" determines the level of individualism.

"pdi" determines the level of power distance.

The chooser "Opinion-distribution" determines the initial opinion distribution.
"Beta-model" represents the beta distribution, while "Bimodal" measures bimodal distribution. Both work with the combination of "alpha-value" and "beta-value".

"posi/nega-threshold" determines whether the social influence is positive or negative.

"authority-weight" determines the chance to be influenced by authorities.

The button "Setup" is used to create a specific context in which a team runs according to the setting of parameters.

The button "Go" is referring to the whole decision-making process once.

The button "Go" (forever) is referring to the decision-making process continuously. In the process of continuous running, the characteristics of individuals are dynamically changing.
@#$#@#$#@
default
true
0
Polygon -7500403 true true 150 5 40 250 150 205 260 250

airplane
true
0
Polygon -7500403 true true 150 0 135 15 120 60 120 105 15 165 15 195 120 180 135 240 105 270 120 285 150 270 180 285 210 270 165 240 180 180 285 195 285 165 180 105 180 60 165 15

arrow
true
0
Polygon -7500403 true true 150 0 0 150 105 150 105 293 195 293 195 150 300 150

box
false
0
Polygon -7500403 true true 150 285 285 225 285 75 150 135
Polygon -7500403 true true 150 135 15 75 150 15 285 75
Polygon -7500403 true true 15 75 15 225 150 285 150 135
Line -16777216 false 150 285 150 135
Line -16777216 false 150 135 15 75
Line -16777216 false 150 135 285 75

bug
true
0
Circle -7500403 true true 96 182 108
Circle -7500403 true true 110 127 80
Circle -7500403 true true 110 75 80
Line -7500403 true 150 100 80 30
Line -7500403 true 150 100 220 30

butterfly
true
0
Polygon -7500403 true true 150 165 209 199 225 225 225 255 195 270 165 255 150 240
Polygon -7500403 true true 150 165 89 198 75 225 75 255 105 270 135 255 150 240
Polygon -7500403 true true 139 148 100 105 55 90 25 90 10 105 10 135 25 180 40 195 85 194 139 163
Polygon -7500403 true true 162 150 200 105 245 90 275 90 290 105 290 135 275 180 260 195 215 195 162 165
Polygon -16777216 true false 150 255 135 225 120 150 135 120 150 105 165 120 180 150 165 225
Circle -16777216 true false 135 90 30
Line -16777216 false 150 105 195 60
Line -16777216 false 150 105 105 60

car
false
0
Polygon -7500403 true true 300 180 279 164 261 144 240 135 226 132 213 106 203 84 185 63 159 50 135 50 75 60 0 150 0 165 0 225 300 225 300 180
Circle -16777216 true false 180 180 90
Circle -16777216 true false 30 180 90
Polygon -16777216 true false 162 80 132 78 134 135 209 135 194 105 189 96 180 89
Circle -7500403 true true 47 195 58
Circle -7500403 true true 195 195 58

circle
false
0
Circle -7500403 true true 0 0 300

circle 2
false
0
Circle -7500403 true true 0 0 300
Circle -16777216 true false 30 30 240

cow
false
0
Polygon -7500403 true true 200 193 197 249 179 249 177 196 166 187 140 189 93 191 78 179 72 211 49 209 48 181 37 149 25 120 25 89 45 72 103 84 179 75 198 76 252 64 272 81 293 103 285 121 255 121 242 118 224 167
Polygon -7500403 true true 73 210 86 251 62 249 48 208
Polygon -7500403 true true 25 114 16 195 9 204 23 213 25 200 39 123

cylinder
false
0
Circle -7500403 true true 0 0 300

dot
false
0
Circle -7500403 true true 90 90 120

face happy
false
0
Circle -7500403 true true 8 8 285
Circle -16777216 true false 60 75 60
Circle -16777216 true false 180 75 60
Polygon -16777216 true false 150 255 90 239 62 213 47 191 67 179 90 203 109 218 150 225 192 218 210 203 227 181 251 194 236 217 212 240

face neutral
false
0
Circle -7500403 true true 8 7 285
Circle -16777216 true false 60 75 60
Circle -16777216 true false 180 75 60
Rectangle -16777216 true false 60 195 240 225

face sad
false
0
Circle -7500403 true true 8 8 285
Circle -16777216 true false 60 75 60
Circle -16777216 true false 180 75 60
Polygon -16777216 true false 150 168 90 184 62 210 47 232 67 244 90 220 109 205 150 198 192 205 210 220 227 242 251 229 236 206 212 183

fish
false
0
Polygon -1 true false 44 131 21 87 15 86 0 120 15 150 0 180 13 214 20 212 45 166
Polygon -1 true false 135 195 119 235 95 218 76 210 46 204 60 165
Polygon -1 true false 75 45 83 77 71 103 86 114 166 78 135 60
Polygon -7500403 true true 30 136 151 77 226 81 280 119 292 146 292 160 287 170 270 195 195 210 151 212 30 166
Circle -16777216 true false 215 106 30

flag
false
0
Rectangle -7500403 true true 60 15 75 300
Polygon -7500403 true true 90 150 270 90 90 30
Line -7500403 true 75 135 90 135
Line -7500403 true 75 45 90 45

flower
false
0
Polygon -10899396 true false 135 120 165 165 180 210 180 240 150 300 165 300 195 240 195 195 165 135
Circle -7500403 true true 85 132 38
Circle -7500403 true true 130 147 38
Circle -7500403 true true 192 85 38
Circle -7500403 true true 85 40 38
Circle -7500403 true true 177 40 38
Circle -7500403 true true 177 132 38
Circle -7500403 true true 70 85 38
Circle -7500403 true true 130 25 38
Circle -7500403 true true 96 51 108
Circle -16777216 true false 113 68 74
Polygon -10899396 true false 189 233 219 188 249 173 279 188 234 218
Polygon -10899396 true false 180 255 150 210 105 210 75 240 135 240

house
false
0
Rectangle -7500403 true true 45 120 255 285
Rectangle -16777216 true false 120 210 180 285
Polygon -7500403 true true 15 120 150 15 285 120
Line -16777216 false 30 120 270 120

leaf
false
0
Polygon -7500403 true true 150 210 135 195 120 210 60 210 30 195 60 180 60 165 15 135 30 120 15 105 40 104 45 90 60 90 90 105 105 120 120 120 105 60 120 60 135 30 150 15 165 30 180 60 195 60 180 120 195 120 210 105 240 90 255 90 263 104 285 105 270 120 285 135 240 165 240 180 270 195 240 210 180 210 165 195
Polygon -7500403 true true 135 195 135 240 120 255 105 255 105 285 135 285 165 240 165 195

line
true
0
Line -7500403 true 150 0 150 300

line half
true
0
Line -7500403 true 150 0 150 150

pentagon
false
0
Polygon -7500403 true true 150 15 15 120 60 285 240 285 285 120

person
false
0
Circle -7500403 true true 110 5 80
Polygon -7500403 true true 105 90 120 195 90 285 105 300 135 300 150 225 165 300 195 300 210 285 180 195 195 90
Rectangle -7500403 true true 127 79 172 94
Polygon -7500403 true true 195 90 240 150 225 180 165 105
Polygon -7500403 true true 105 90 60 150 75 180 135 105

plant
false
0
Rectangle -7500403 true true 135 90 165 300
Polygon -7500403 true true 135 255 90 210 45 195 75 255 135 285
Polygon -7500403 true true 165 255 210 210 255 195 225 255 165 285
Polygon -7500403 true true 135 180 90 135 45 120 75 180 135 210
Polygon -7500403 true true 165 180 165 210 225 180 255 120 210 135
Polygon -7500403 true true 135 105 90 60 45 45 75 105 135 135
Polygon -7500403 true true 165 105 165 135 225 105 255 45 210 60
Polygon -7500403 true true 135 90 120 45 150 15 180 45 165 90

square
false
0
Rectangle -7500403 true true 30 30 270 270

square 2
false
0
Rectangle -7500403 true true 30 30 270 270
Rectangle -16777216 true false 60 60 240 240

star
false
0
Polygon -7500403 true true 151 1 185 108 298 108 207 175 242 282 151 216 59 282 94 175 3 108 116 108

target
false
0
Circle -7500403 true true 0 0 300
Circle -16777216 true false 30 30 240
Circle -7500403 true true 60 60 180
Circle -16777216 true false 90 90 120
Circle -7500403 true true 120 120 60

tree
false
0
Circle -7500403 true true 118 3 94
Rectangle -6459832 true false 120 195 180 300
Circle -7500403 true true 65 21 108
Circle -7500403 true true 116 41 127
Circle -7500403 true true 45 90 120
Circle -7500403 true true 104 74 152

triangle
false
0
Polygon -7500403 true true 150 30 15 255 285 255

triangle 2
false
0
Polygon -7500403 true true 150 30 15 255 285 255
Polygon -16777216 true false 151 99 225 223 75 224

truck
false
0
Rectangle -7500403 true true 4 45 195 187
Polygon -7500403 true true 296 193 296 150 259 134 244 104 208 104 207 194
Rectangle -1 true false 195 60 195 105
Polygon -16777216 true false 238 112 252 141 219 141 218 112
Circle -16777216 true false 234 174 42
Rectangle -7500403 true true 181 185 214 194
Circle -16777216 true false 144 174 42
Circle -16777216 true false 24 174 42
Circle -7500403 false true 24 174 42
Circle -7500403 false true 144 174 42
Circle -7500403 false true 234 174 42

turtle
true
0
Polygon -10899396 true false 215 204 240 233 246 254 228 266 215 252 193 210
Polygon -10899396 true false 195 90 225 75 245 75 260 89 269 108 261 124 240 105 225 105 210 105
Polygon -10899396 true false 105 90 75 75 55 75 40 89 31 108 39 124 60 105 75 105 90 105
Polygon -10899396 true false 132 85 134 64 107 51 108 17 150 2 192 18 192 52 169 65 172 87
Polygon -10899396 true false 85 204 60 233 54 254 72 266 85 252 107 210
Polygon -7500403 true true 119 75 179 75 209 101 224 135 220 225 175 261 128 261 81 224 74 135 88 99

wheel
false
0
Circle -7500403 true true 3 3 294
Circle -16777216 true false 30 30 240
Line -7500403 true 150 285 150 15
Line -7500403 true 15 150 285 150
Circle -7500403 true true 120 120 60
Line -7500403 true 216 40 79 269
Line -7500403 true 40 84 269 221
Line -7500403 true 40 216 269 79
Line -7500403 true 84 40 221 269

x
false
0
Polygon -7500403 true true 270 75 225 30 30 225 75 270
Polygon -7500403 true true 30 75 75 30 270 225 225 270
@#$#@#$#@
NetLogo 6.4.0
@#$#@#$#@
set number-of-groups 25
setup
assign-by-number
repeat 25 [ go ]
@#$#@#$#@
@#$#@#$#@
<experiments>
  <experiment name="idv only" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="AuOpinion">
      <value value="0"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="0"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="0"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.1"/>
      <value value="0.5"/>
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="cent-low-pdi" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="50"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Centralization?">
      <value value="&quot;Centralization&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.1"/>
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="cent-high-pdi" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="50"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Centralization?">
      <value value="&quot;Centralization&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.1"/>
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="cent-high-pdi (1)" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="50"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Centralization?">
      <value value="&quot;Centralization&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.1"/>
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="decent-idv-pdi" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="500"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.1"/>
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Centralization?">
      <value value="&quot;Decentralization&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.1"/>
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="opinion-differ" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Centralization?">
      <value value="&quot;Centralization&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.1"/>
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="9.3 polarization scenario" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="50"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.01"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Centralization?">
      <value value="&quot;Centralization&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="9.3 collectivism to polarization" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="500"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Centralization?">
      <value value="&quot;Decentralization&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.06"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="idv-only-Oct" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="500"/>
    <metric>[opinion] of individuals</metric>
    <metric>Cluster-coeff</metric>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
      <value value="1"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="pdi-idv" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.01"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.1"/>
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="50"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Centralisation">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.1"/>
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="decentralization - 2 hubs" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="500"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.05"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="pdi-one-hub Oct" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="500"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.01"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.3"/>
      <value value="1"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="links-one-hub Oct" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="500"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.01"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="norm and hubs links-Oct0" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="10"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.01"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="hub=2" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.02"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="hub=5" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="500"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.02"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="idv-pdi" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.01"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="hub=2-ivd-pdi" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.02"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="hub=3" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.02"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="hub=3-idv-pdi" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.02"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="hub=1 reach" repetitions="1" runMetricsEveryStep="false">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>polarisation</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="10"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.02"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <steppedValueSet variable="pdi" first="0.05" step="0.05" last="5"/>
    <steppedValueSet variable="num-authority-links" first="5" step="10" last="100"/>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="hub=2 disagreement" repetitions="1" runMetricsEveryStep="false">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>polarisation</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <steppedValueSet variable="Audisagreement" first="0" step="0.05" last="1"/>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.02"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <steppedValueSet variable="pdi" first="0.05" step="0.05" last="5"/>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="hub=3 Na" repetitions="1" runMetricsEveryStep="false">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>polarisation</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="AuOpinion">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.02"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.05"/>
      <value value="0.1"/>
      <value value="0.2"/>
      <value value="0.3"/>
      <value value="0.4"/>
      <value value="0.5"/>
      <value value="0.7"/>
      <value value="1"/>
      <value value="3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="3"/>
      <value value="4"/>
      <value value="5"/>
      <value value="6"/>
      <value value="7"/>
      <value value="8"/>
      <value value="9"/>
      <value value="10"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.05"/>
      <value value="0.1"/>
      <value value="0.2"/>
      <value value="0.3"/>
      <value value="0.4"/>
      <value value="0.5"/>
      <value value="0.7"/>
      <value value="1"/>
      <value value="3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="idv-full" repetitions="10" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Decentralisation">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.02"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <steppedValueSet variable="pdi" first="0.1" step="0.2" last="5"/>
    <enumeratedValueSet variable="num-authority-links">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="0"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E1-bimodel" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="0"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Bimodal&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
      <value value="1"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E2-pdi" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.3"/>
      <value value="1"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E2-pdi-idv" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E3.1-hub123-F5.15" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="10"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
      <value value="2"/>
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="40"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E3.1 polarisation-reach-F5.14" repetitions="10" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="1000"/>
    <metric>Polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
      <value value="2"/>
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="10"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="40"/>
      <value value="50"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E3.2 disagreement" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="0.3"/>
      <value value="0.7"/>
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E3.2 polarisation-hub357-F18" repetitions="20" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>Polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="3"/>
      <value value="5"/>
      <value value="7"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E3.3-2dimentions-F19" repetitions="5" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>polarisation</metric>
    <steppedValueSet variable="Audisagreement" first="0.1" step="0.05" last="1"/>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <steppedValueSet variable="Authority-reach" first="10" step="5" last="100"/>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E3.3-2dimentions-hub3-F21-22" repetitions="5" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <steppedValueSet variable="Number-of-authority" first="3" step="1" last="10"/>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <steppedValueSet variable="Authority-reach" first="10" step="5" last="100"/>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E4-2dimentions-hub2-F23" repetitions="5" sequentialRunOrder="false" runMetricsEveryStep="false">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>polarisation</metric>
    <steppedValueSet variable="Audisagreement" first="0.1" step="0.05" last="1"/>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <steppedValueSet variable="Authority-reach" first="10" step="5" last="100"/>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E4-2dimentions-hub3-F24" repetitions="5" runMetricsEveryStep="false">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <steppedValueSet variable="Number-of-authority" first="3" step="1" last="10"/>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <steppedValueSet variable="Authority-reach" first="10" step="5" last="100"/>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E1-idv only-random" repetitions="1" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>[opinion] of individuals</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="0"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
      <value value="1"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="50"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E1-polarisation-bimodal" repetitions="20" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="0"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
      <value value="1"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Bimodal&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="50"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E2-polarisation-pdi" repetitions="20" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="interact-with-authority">
      <value value="0.02"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.3"/>
      <value value="1"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E1-polarisation-random" repetitions="20" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="0"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
      <value value="1"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="50"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E2-pdi-polarisation" repetitions="20" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="0.3"/>
      <value value="1"/>
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="0.3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="E3.2 polarisation-F5.16" repetitions="20" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="0.3"/>
      <value value="0.7"/>
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="A1 polarisation reach F5.25" repetitions="5" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="1000"/>
    <metric>Polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
      <value value="2"/>
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="10"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="10"/>
      <value value="40"/>
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="A1 disagreement F26" repetitions="5" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="1000"/>
    <metric>polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="0.3"/>
      <value value="0.7"/>
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="A1 polarisation F27" repetitions="5" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="1000"/>
    <metric>Polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="3"/>
      <value value="5"/>
      <value value="7"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="false"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="A2 polarisation reach F28" repetitions="5" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="1000"/>
    <metric>Polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
      <value value="2"/>
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="10"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="4"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="10"/>
      <value value="40"/>
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="A4 Na" repetitions="10" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <timeLimit steps="300"/>
    <metric>Polarisation</metric>
    <enumeratedValueSet variable="Audisagreement">
      <value value="0.3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="authority-weight">
      <value value="0.2"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-individuals">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="pdi">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Number-of-authority">
      <value value="1"/>
      <value value="2"/>
      <value value="3"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="idv">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Auopinion-equal?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="beta-value">
      <value value="10"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="alpha-value">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Network-degree">
      <value value="0"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Opinion-distribution">
      <value value="&quot;Beta-model&quot;"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="show-indv-links?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="rate-of-change">
      <value value="0.1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Authority-reach">
      <value value="40"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="posi/nega-threshold">
      <value value="1"/>
    </enumeratedValueSet>
  </experiment>
</experiments>
@#$#@#$#@
@#$#@#$#@
default
0.0
-0.2 0 0.0 1.0
0.0 1 1.0 0.0
0.2 0 0.0 1.0
link direction
true
0
Line -7500403 true 150 150 90 180
Line -7500403 true 150 150 210 180
@#$#@#$#@
0
@#$#@#$#@
