# Análise Exploratória de Dados — Desempenho Escolar em Língua Portuguesa (`student-por.csv`)

Trabalho Prático da disciplina **Análise Exploratória de Dados** do Curso de Bacharelado em Estatística da **Universidade Federal do Amazonas (UFAM)**.

## Objetivo e Escopo

Este repositório contém o código-fonte reprodutível em **R** e **Quarto** e a versão renderizada em **HTML** de uma análise exploratória estritamente descritiva do conjunto de dados `student-por.csv` (*Student Performance Data Set*, [UCI Machine Learning Repository](https://archive.ics.uci.edu/dataset/320/student+performance)), composto por **649 estudantes** de duas escolas secundárias portuguesas — **Gabriel Pereira (GP)** e **Mousinho da Silveira (MS)** — na disciplina de Língua Portuguesa.

O relatório abrange integralmente as sete etapas metodológicas exigidas pela disciplina:

1. Conhecimento, classificação e auditoria de qualidade dos dados;
2. Análise exploratória univariada da nota final (`G3`);
3. Associação entre duas variáveis qualitativas (`school` e `address`);
4. Associação entre duas variáveis quantitativas (`G1` e `G3`);
5. Associação entre variável qualitativa e quantitativa (`school` e `G3`), incluindo decomposição descritiva da variância ($R^2$ com divisores $n$ e $n_j$);
6. Exploração multivariada de `age`, `absences`, `G1`, `G2` e `G3` (escalas, padronização, correlações, gráficos multivariados e distâncias euclidianas);
7. Síntese integrada e Declaração de uso de Inteligência Artificial.

> **Nota metodológica:** o trabalho possui natureza estritamente descritiva e exploratória, sem emprego de testes de hipóteses, valores-$p$, intervalos de confiança, interpretações causais ou extrapolações populacionais.

## Estrutura do Repositório

```text
.
├── index.qmd          # Código-fonte principal do relatório em Quarto + R
├── index.html         # Relatório final renderizado (autocontido) para GitHub Pages
├── student-por.csv    # Base de dados oficial utilizada (649 registros, 33 variáveis)
├── _quarto.yml        # Configuração do projeto Quarto
├── header-assets.html # Fontes (Space Grotesk / JetBrains Mono) e controles interativos
├── styles.css         # Folha de estilos Obsidian & Lime (glassmorphism) do relatório HTML
├── .nojekyll          # Configuração para publicação limpa no GitHub Pages
├── .gitignore         # Arquivos temporários ignorados no versionamento
└── README.md          # Documentação do projeto
```

## Como Reproduzir Localmente

### Pré-requisitos

- **R** ($\ge 4.1$) com os pacotes: `dplyr`, `tidyr`, `ggplot2`, `scales`, `knitr`, `rmarkdown` e `tibble`;
- **Quarto CLI** ($\ge 1.4$).

### Execução

No diretório raiz do repositório, execute:

```bash
quarto render index.qmd
```

O comando executa todos os blocos de código em R sobre `student-por.csv` e gera o arquivo autocontido `index.html`.

## Publicação no GitHub Pages

1. Crie um **repositório público** no GitHub e envie os arquivos deste diretório (excluindo pastas temporárias como `.quarto/`, já listadas no `.gitignore`).
2. No repositório no GitHub, acesse **Settings → Pages**.
3. Em **Build and deployment**, selecione:
   - **Source:** `Deploy from a branch`
   - **Branch:** `main` (ou `master`) e pasta **`/ (root)`**
4. Salve e aguarde a publicação automática. A página ficará acessível em:

   `https://<seu-usuario>.github.io/<nome-do-repositorio>/`

## Página Publicada

- **Relatório Web (GitHub Pages):** `[Inserir link após ativar o GitHub Pages]`

## Autoria

- Igor Leonardo de Paiva Oliveira; Wallace dos Santos Alves Junior e Heitor Gabriel Barroso Bentes — Bacharelado em Estatística, UFAM.
