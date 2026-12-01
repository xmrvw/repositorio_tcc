library(DiagrammeR)

grViz("

digraph desenho {

graph [
layout = dot,
rankdir = TB,
splines = ortho
]

node [
shape = rectangle,
style = 'rounded,filled',
fillcolor = white,
color = gray40,
fontname = Helvetica,
fontsize = 11
]

A [label='Problema de pesquisa

Em que medida a Agenda Teresina 2030
se traduz em transformações materiais efetivas?']

B [label='Desenho da pesquisa

Estudo de caso quantitativo

Unidade de análise:
Município de Teresina']

C1 [label='Fundamentação teórica']
C2 [label='Dimensões analíticas']
C3 [label='Estratégia analítica']

D1 [label='Agenda 2030
Smart Cities
Capacidade estatal']

D2 [label='Clima
Saneamento
Território
Demografia
Finanças']

D3 [label='Séries temporais
Estatística descritiva
Comparação entre dimensões']

E [label='Bases de dados

NASA POWER
SNIS
IBGE
MapBiomas
SICONFI']

F [label='Confronto entre
Agenda Teresina 2030
e evidências empíricas']

G [label='Avaliação crítica
da Agenda Teresina 2030']

A -> B

B -> C1
B -> C2
B -> C3

C1 -> D1
C2 -> D2
C3 -> D3

D1 -> E
D2 -> E
D3 -> E

E -> F
F -> G

}

")