# Guia de estilo dos scripts

Segue o [tidyverse style guide](https://style.tidyverse.org/) e o livro
*R for Data Science*, que é o padrão da maioria dos cursos de R.

## Estrutura de cada script

1. **Cabeçalho**: pergunta que o script responde, modelo (se houver), entradas,
   saídas e opções (variáveis de ambiente).
2. **Pacotes e parâmetros**: `library()` no topo; constantes em MAIÚSCULAS
   (`ANO_DA_LEI`, `ANOS_POS`), nunca números soltos no meio do código.
3. **Seções** marcadas com `# Título ----`, que aparecem no índice do RStudio
   (Ctrl+Shift+O): Dados, Funções, Estimação, Tabelas, Figuras.
4. Cada seção começa com um comentário dizendo *o que* ela faz e, quando não é
   óbvio, *por quê*.

## Código

- Nomes em `snake_case`, em português e descritivos: `painel`, `modelo`,
  `populacao`; nada de `d`, `m`, `cp`, `pt`.
- Uma instrução por linha; sem `;`.
- Manipulação de dados com **dplyr/tidyr** e o pipe `|>`: `filter()`,
  `mutate()`, `group_by() |> summarise()`, `left_join()`, `pivot_longer()`.
- **Exceção:** os scripts que leem microdados grandes (SINASC, Censo, PNADC
  completa) usam `data.table`, que gasta muito menos memória e tempo. Nesses
  scripts, o cabeçalho avisa.
- Modelos com `fixest` (`feols`, `fepois`), como já é o padrão em econometria
  aplicada.
- Funções só quando o mesmo passo se repete; cada uma faz uma coisa e tem um
  comentário com o que recebe e o que devolve.
- Repetição sobre uma lista com `purrr::map()` ou um `for` simples.
- Tabelas gravadas com `readr::write_csv()`; figuras com `salvar_figura()`.

## Peças comuns

| Arquivo | O que tem |
|---|---|
| `00_setup.R` | pacotes, caminhos, helpers gerais |
| `util_figuras.R` | `tema_artigo()`, `salvar_figura()` |
| `util_inferencia.R` | pesos de Webb, efeito mínimo detectável, bootstrap de escore |
| `util_rc.R` | `carregar_rc()`, `pop_feminina()` |
| `util_sinasc.R` | idade pelo calendário, RD local, Wald dos degraus, wild bootstrap |
| `util_censo.R` | parquet de 2000, células, ajuste LPM/Poisson, contrastes |
| `conferir_saidas.R` | compara as tabelas de `outputs/` com uma cópia anterior |

## Armadilha do dplyr

Dentro de `mutate()`, uma coluna recém-criada passa a valer para as expressões
seguintes. Em `mutate(tabela, modelo = "B", n = modelo$n_individuos)`, o
segundo `modelo` já é a coluna de texto, não o ajuste. Guarde o valor antes
(`n <- ajuste$n_individuos`) ou dê ao objeto um nome que não vire coluna.

## Armadilha do data.table

Dentro de `tabela[...]`, um nome é procurado primeiro entre as colunas. Se uma
função tem um argumento com o mesmo nome de uma coluna (`desfecho`, `ano`,
`idade`), `tabela[desfecho == desfecho]` compara a coluna com ela mesma e
devolve todas as linhas, sem erro. Dê aos argumentos nomes que não sejam
colunas (`y`, `ano_escolhido`) ou filtre com `tabela$coluna == valor`.
