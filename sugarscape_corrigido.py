# -*- coding: utf-8 -*-
"""
Sugarscape — versão CORRIGIDA (Episódio 4)
Corrige os 5 problemas identificados no Episódio 3:
  1. Regrowth imediato do açúcar (Immediate Growback)
  2. Vizinhança em cruz (von Neumann), não quadrada (Moore)
  3. Ordem de execução embaralhada a cada tick
  4. Empates resolvidos por sorteio aleatório
  5. Gini calculado apenas sobre agentes vivos
"""

import numpy as np
import matplotlib.pyplot as plt

GRID_SIZE = 50
N_AGENTS_INICIAL = 400
N_TICKS = 100

np.random.seed(42)

def criar_paisagem_acucar(size):
    sugar_max = np.zeros((size, size))
    picos = [(size * 0.7, size * 0.7), (size * 0.25, size * 0.25)]
    for (cx, cy) in picos:
        for x in range(size):
            for y in range(size):
                dist2 = (x - cx) ** 2 + (y - cy) ** 2
                sugar_max[x, y] += 4 * np.exp(-dist2 / (2 * (size * 0.15) ** 2))
    return sugar_max

sugar_max = criar_paisagem_acucar(GRID_SIZE)
sugar_atual = sugar_max.copy()


class Agente:
    def __init__(self, x, y):
        self.x = x
        self.y = y
        self.visao = np.random.randint(1, 7)
        self.metabolismo = np.random.randint(1, 5)
        self.riqueza = np.random.randint(5, 26)
        self.vivo = True

    def celulas_visiveis(self, size):
        # CORREÇÃO 2: vizinhança em cruz (von Neumann), 4 direções cardeais
        celulas = [(self.x, self.y)]
        for d in range(1, self.visao + 1):
            for (dx, dy) in [(-d, 0), (d, 0), (0, d), (0, -d)]:
                nx, ny = self.x + dx, self.y + dy
                if 0 <= nx < size and 0 <= ny < size:
                    celulas.append((nx, ny))
        return celulas

    def mover_e_colher(self, sugar_atual, size):
        candidatos = self.celulas_visiveis(size)
        valores = [sugar_atual[c[0], c[1]] for c in candidatos]
        maximo = max(valores)

        # CORREÇÃO 4: sorteia aleatoriamente entre células empatadas no máximo
        empatados = [c for c, v in zip(candidatos, valores) if v == maximo]
        melhor = empatados[np.random.randint(len(empatados))]

        self.x, self.y = melhor
        colheita = sugar_atual[self.x, self.y]
        sugar_atual[self.x, self.y] = 0
        self.riqueza += colheita - self.metabolismo

        if self.riqueza <= 0:
            self.vivo = False


agentes = []
posicoes_usadas = set()
while len(agentes) < N_AGENTS_INICIAL:
    x, y = np.random.randint(0, GRID_SIZE), np.random.randint(0, GRID_SIZE)
    if (x, y) not in posicoes_usadas:
        posicoes_usadas.add((x, y))
        agentes.append(Agente(x, y))


def gini(valores):
    # CORREÇÃO 5: espera receber SÓ riqueza de agentes vivos (ver chamada abaixo)
    x = np.sort(np.array(valores, dtype=float))
    n = len(x)
    if n == 0 or x.sum() == 0:
        return 0.0
    indices = np.arange(1, n + 1)
    return (2 * np.sum(indices * x) - (n + 1) * np.sum(x)) / (n * np.sum(x))


historico_populacao = []
historico_gini = []

for tick in range(N_TICKS):

    # CORREÇÃO 3: ordem de execução embaralhada a cada tick
    ordem = np.random.permutation(agentes)
    for agente in ordem:
        if agente.vivo:
            agente.mover_e_colher(sugar_atual, GRID_SIZE)

    # CORREÇÃO 1: regrowth imediato — açúcar volta ao máximo a cada tick
    sugar_atual = sugar_max.copy()

    populacao_viva = [a for a in agentes if a.vivo]
    historico_populacao.append(len(populacao_viva))

    # CORREÇÃO 5: Gini calculado só sobre agentes vivos
    riquezas_vivos = [a.riqueza for a in populacao_viva]
    historico_gini.append(gini(riquezas_vivos))

print(f"População final (corrigido): {historico_populacao[-1]}")
print(f"Gini final (corrigido): {historico_gini[-1]:.3f}")

np.save("/home/claude/pop_correto.npy", np.array(historico_populacao))
np.save("/home/claude/gini_correto.npy", np.array(historico_gini))
