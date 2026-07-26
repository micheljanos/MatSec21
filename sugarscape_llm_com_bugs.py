# -*- coding: utf-8 -*-
"""
Sugarscape — versão "gerada pelo LLM" (Episódio 3)
Este código RODA sem erro e PARECE correto — mas contém 5 problemas
conceituais discutidos no artigo. Cada um está marcado com # BUG N.

NÃO use este código como referência — ele existe para fins didáticos,
mostrando exatamente o tipo de erro que passa despercebido quando se
"implementa" um modelo sem "formulá-lo" primeiro.
"""

import numpy as np
import matplotlib.pyplot as plt

# ------------------------------------------------------------------
# Configuração da grade e da paisagem de açúcar
# ------------------------------------------------------------------
GRID_SIZE = 50
N_AGENTS_INICIAL = 400
N_TICKS = 100

np.random.seed(42)

def criar_paisagem_acucar(size):
    """Cria a grade com dois picos de açúcar (gaussianas)."""
    sugar_max = np.zeros((size, size))
    picos = [(size * 0.7, size * 0.7), (size * 0.25, size * 0.25)]
    for (cx, cy) in picos:
        for x in range(size):
            for y in range(size):
                dist2 = (x - cx) ** 2 + (y - cy) ** 2
                sugar_max[x, y] += 4 * np.exp(-dist2 / (2 * (size * 0.15) ** 2))
    return sugar_max

sugar_max = criar_paisagem_acucar(GRID_SIZE)          # capacidade máxima de cada célula
sugar_atual = sugar_max.copy()                        # açúcar disponível agora


# ------------------------------------------------------------------
# Agente
# ------------------------------------------------------------------
class Agente:
    def __init__(self, x, y):
        self.x = x
        self.y = y
        self.visao = np.random.randint(1, 7)          # 1 a 6
        self.metabolismo = np.random.randint(1, 5)    # 1 a 4
        self.riqueza = np.random.randint(5, 26)        # riqueza inicial
        self.vivo = True

    def celulas_visiveis(self, size):
        """
        BUG 2: implementa vizinhança quadrada (Moore), não a cruz
        (von Neumann) do Sugarscape original. Deveria olhar só nas
        4 direções cardeais até `self.visao` passos.
        """
        celulas = []
        for dx in range(-self.visao, self.visao + 1):
            for dy in range(-self.visao, self.visao + 1):
                nx, ny = self.x + dx, self.y + dy
                if 0 <= nx < size and 0 <= ny < size:
                    celulas.append((nx, ny))
        return celulas

    def mover_e_colher(self, sugar_atual, size):
        candidatos = self.celulas_visiveis(size)

        # BUG 4: em caso de empate, sempre escolhe o primeiro da lista
        # (favorece sistematicamente uma direção). Deveria sortear
        # aleatoriamente entre os empatados.
        melhor = max(candidatos, key=lambda c: sugar_atual[c[0], c[1]])

        self.x, self.y = melhor
        colheita = sugar_atual[self.x, self.y]
        sugar_atual[self.x, self.y] = 0                # colhe tudo da célula
        self.riqueza += colheita - self.metabolismo

        if self.riqueza <= 0:
            self.vivo = False


# ------------------------------------------------------------------
# Inicialização da população
# ------------------------------------------------------------------
agentes = []
posicoes_usadas = set()
while len(agentes) < N_AGENTS_INICIAL:
    x, y = np.random.randint(0, GRID_SIZE), np.random.randint(0, GRID_SIZE)
    if (x, y) not in posicoes_usadas:
        posicoes_usadas.add((x, y))
        agentes.append(Agente(x, y))


# ------------------------------------------------------------------
# Métricas
# ------------------------------------------------------------------
def gini(valores):
    """
    BUG 5: recebe a lista de riqueza de TODOS os agentes, inclusive
    os mortos (riqueza <= 0). Deveria calcular apenas sobre os
    agentes vivos — mortos não fazem parte da população, e incluí-los
    infla artificialmente a desigualdade medida.
    """
    x = np.sort(np.array(valores, dtype=float))
    n = len(x)
    if n == 0 or x.sum() == 0:
        return 0.0
    indices = np.arange(1, n + 1)
    return (2 * np.sum(indices * x) - (n + 1) * np.sum(x)) / (n * np.sum(x))


# ------------------------------------------------------------------
# Loop principal da simulação
# ------------------------------------------------------------------
historico_populacao = []
historico_gini = []

for tick in range(N_TICKS):

    # BUG 3: ordem de execução sempre a mesma (0, 1, 2, ..., N-1).
    # Deveria embaralhar a ordem dos agentes a cada tick, para não
    # dar vantagem sistemática de "mover primeiro" a índices baixos.
    for agente in agentes:
        if agente.vivo:
            agente.mover_e_colher(sugar_atual, GRID_SIZE)

    # BUG 1: não existe regrowth. O açúcar colhido nunca volta.
    # Na versão "Immediate Growback" do Sugarscape, cada célula
    # deveria retornar ao seu valor máximo (sugar_max) a cada tick.
    # (linha de regrowth ausente aqui — propositalmente, para
    #  ilustrar o erro)

    populacao_viva = [a for a in agentes if a.vivo]
    historico_populacao.append(len(populacao_viva))

    riquezas_todos = [a.riqueza for a in agentes]        # BUG 5 em ação
    historico_gini.append(gini(riquezas_todos))

    if len(populacao_viva) == 0:
        print(f"População extinta no tick {tick}.")
        break


# ------------------------------------------------------------------
# Gráficos
# ------------------------------------------------------------------
fig, axes = plt.subplots(1, 2, figsize=(12, 4.5), dpi=150)

axes[0].plot(historico_populacao, color="#c0392b", linewidth=2)
axes[0].set_title("População ao longo do tempo\n(código do LLM)")
axes[0].set_xlabel("Tick")
axes[0].set_ylabel("Agentes vivos")
axes[0].grid(alpha=0.3)

axes[1].plot(historico_gini, color="#1F3864", linewidth=2)
axes[1].set_title("Gini ao longo do tempo\n(calculado sobre TODOS os agentes — BUG 5)")
axes[1].set_xlabel("Tick")
axes[1].set_ylabel("Coeficiente de Gini")
axes[1].grid(alpha=0.3)

plt.tight_layout()
plt.savefig("/mnt/user-data/outputs/sugarscape_llm_com_bugs.png", dpi=150, bbox_inches="tight")
print("Figura salva.")
print(f"População final: {historico_populacao[-1]}")
print(f"Gini final (com bug): {historico_gini[-1]:.3f}")
