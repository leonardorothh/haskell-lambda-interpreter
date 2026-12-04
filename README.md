# Interpretador do Cálculo Lambda Tipado com Listas

Trabalho final de Linguagens de Programação (UFFS, 2026-2).

## Como executar

    happy Parser.y                              # gera Parser.hs
    runghc Main.hs < exemplos/07_lista_acesso.lc
    echo 'head (tail [1, 2, 3])' | runghc Main.hs

Para ver a execução passo a passo, no `ghci Main.hs`:

    mapM_ print (execute (parser (lexer "(1 + 2) * (3 + 4)")))

## A linguagem

| Recurso | Sintaxe |
|---|---|
| Aritméticos | `+ - * /` (divisão inteira) |
| Relacionais | `== != < > <= >=` (entre inteiros) |
| Booleanos | `true false && \|\| !` |
| Condicional | `if c then a else b` |
| Lambda | `\x : Int -> x + 1` |
| Aplicação | `f a b` |
| Let | `let x = 1 in x + x` |
| Tipos | `Int`, `Bool`, `A -> B`, `[A]` |
| Lista vazia | `nil Int` |
| Construção | `1 :: 2 :: nil Int` ou `[1, 2]` |
| Operações em listas | `head l`, `tail l`, `isEmpty l` |
| Comentário | `-- até o fim da linha` |

Tipos de função ou de lista na anotação de um lambda: `\f : (Int -> Int) -> f 1`
e `\l : [Int] -> head l`. Os parênteses são necessários porque `->` também
separa o parâmetro do corpo.

Números negativos são escritos como subtração: `0 - 5`.

## Funcionalidade escolhida: listas

Listas são homogêneas: todos os elementos têm o mesmo tipo.

### Léxica (`Lexer.hs`)
Novos tokens: `nil`, `::`, `head`, `tail`, `isEmpty`, `[`, `]` e `,`.
O lexer testa os símbolos de dois caracteres antes dos de um (`::` antes de `:`).
Palavras são lidas por inteiro e só depois comparadas com as reservadas, então
`nil2` é uma variável.

### Sintática (`Parser.y`)
- `::` é associativo à direita: `1 :: 2 :: nil Int` é `1 :: (2 :: nil Int)`.
- `::` liga mais fraco que a aritmética: `1 + 1 :: l` é `(1 + 1) :: l`.
- `head`, `tail` e `isEmpty` ligam como uma aplicação de função.
- `[e1, e2]` é açúcar sintático: vira `Cons e1 (Cons e2 ListEnd)`.

Novos nós da AST: `Nil Ty`, `Cons`, `ListEnd`, `Head`, `Tail`, `IsEmpty`.
`nil` precisa do tipo porque uma lista vazia não tem elemento de onde deduzi-lo.
Já uma lista literal tem ao menos um elemento, por isso `ListEnd` não precisa
de anotação.

### Tipagem (`TypeChecker.hs`)

| Expressão | Premissas | Tipo |
|---|---|---|
| `nil T` | | `[T]` |
| `h :: t` | `h : T`, `t : [T]` | `[T]` |
| `head l` | `l : [T]` | `T` |
| `tail l` | `l : [T]` | `[T]` |
| `isEmpty l` | `l : [T]` | `Bool` |

### Semântica (`Interpreter.hs`)
Pequeno passo. Uma lista é um valor quando todos os elementos são valores.
`Cons` avalia primeiro a cabeça e depois a cauda.

    head (v1 :: v2)    -> v1
    tail (v1 :: v2)    -> v2
    isEmpty (nil T)    -> true
    isEmpty (v1 :: v2) -> false

## Decisões gerais

- **Estratégia de avaliação:** ordem normal. O argumento é substituído sem ser
  avaliado antes, e `let` segue a mesma regra. Assim, `(\x : Int -> 7) (1 / 0)`
  resulta em `7`. Um argumento usado duas vezes é avaliado duas vezes.
- **Captura de variáveis:** não ocorre, porque só programas fechados são
  avaliados e nunca se reduz dentro de um lambda.
- **Erros de execução:** divisão por zero e `head`/`tail` de lista vazia passam
  na checagem de tipos e são reportados durante a execução.
- **Limitação:** sem recursão (`fix`), não há como percorrer uma lista de
  tamanho qualquer.

## Exemplos

A pasta `exemplos/` tem um programa por recurso. A linha `-- esperado:` de cada
arquivo mostra o resultado.
