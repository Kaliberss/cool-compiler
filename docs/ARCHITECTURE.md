# Arquitetura do Compilador COOL

Documento de visão geral do compilador, com ênfase na **geração de código**
(`Gen.hs`), que é o maior e mais complexo módulo do projeto.

O compilador é escrito em Haskell (≈ 2.800 linhas) e gera **LLVM IR** como texto,
que é então montado e linkado com `clang`:

```
fonte.cl
   │  Lexer.lexer                String → Either LexErro [Token]
   ▼
[Token] (cada um com Posicao)
   │  Parser.parseProgram        Megaparsec sobre o fluxo de tokens
   ▼
Program Posicao                 AST não tipada
   │  Semantic.semanticAnalysis  2 passadas, erros acumulados
   ▼
[Class TypeInfo] + ClassEnv + MethodEnv + AttrEnv
   │  Gen.generateIR             emissão direta de texto (ReaderT/State)
   ▼
texto LLVM IR  →  <fonte>.cl.ll
   │  clang (apenas libc)
   ▼
executável nativo
```

Cada etapa produz um artefato independente e testável, e a suíte em `testes/`
exercita todas as fronteiras.

## Módulos

| Módulo | Linhas | Papel |
|---|---:|---|
| `Lexer.hs` | 157 | analisador léxico manual |
| `Parser.hs` | 358 | gramática em Megaparsec + recuperação de erros |
| `AST.hs` | 70 | AST parametrizada pela anotação |
| `Semantic.hs` | 645 | verificação em 2 passadas → AST tipada |
| `Gen.hs` | 1488 | backend LLVM IR |
| `Utils.hs` | 49 | formatação de erros de sintaxe |
| `Main.hs` | 43 | driver (lê arquivo, encadeia fases, escreve `.ll`) |

## A AST: um tipo, duas instanciações

`AST.hs` é parametrizada na anotação: `Expr a`, `Class a`, `Feature a`, etc.

- **Fase não tipada**: `a = Posicao` — todo nó sabe de onde veio.
- **Fase tipada**: `a = TypeInfo = (Posicao, String)` — todo nó carrega de onde
  veio e qual seu tipo estático.

A análise semântica é, portanto, uma reescrita que preserva a estrutura
(`Expr Posicao → Expr TypeInfo`). O gerador de código faz *pattern matching*
sobre `Expr TypeInfo` e nunca precisa recalcular tipos.

## Análise léxica (`Lexer.hs`)

Scanner escrito à mão:

- `tokenizar :: String → Posicao → Either LexErro [Token]`; a posição avança
  caractere a caractere (`avancaPos`).
- `TipoToken` é um enum plano que carrega payloads (`TokenID`, `TokenTypeID`,
  `TokenInt`, `TokenString`) além de palavras-chave e operadores.
- Comentários `(* ... *)` **aninhados** (contador de profundidade), strings com
  escapes (`consumirString`, erro em EOF dentro da string), e a regra clássica
  de COOL: identificador iniciado por maiúscula vira `TokenTypeID`.
- `=>` e `<-` são reconhecidos antes de `=` e `<` (ordem das cláusulas de
  `matchSimbolo`).
- Erros são posicionados; a primeira falha interrompe a lexação.

## Análise sintática (`Parser.hs`)

- O fluxo de tokens é o stream do Megaparsec; entrada
  `parse (parseProgram <* eof) arquivo tokens`.
- **Gramática de expressões** via `makeExprParser` + `operatorTable`, codificando
  a precedência de COOL: cadeias postfix de despacho (`e.m(...)`, `e@C.m(...)`)
  no topo, depois `~`/`isvoid`, `*`/`/`, `+`/`-`, comparações, `not`.
  A atribuição (`x <- e`) é parseada separadamente com `try` para não ser
  confundida com a comparação `=`.
- Regras declarativas para classes, features, métodos, `let` e `case`, espelhando
  os construtores da AST.
- **Recuperação de erros**: `recovery`/`syncToSemicolon` registra o erro e pula
  até o próximo `;` (features são lidas com
  `manyTill recovery (lookAhead '}')`). Por isso uma única execução reporta
  **todos** os erros de sintaxe, não só o primeiro.
- Diagnósticos formatados em `Utils.formatAllErrors`:
  `Foram encontrados N erros`, cada um com `Erro em Linha X, coluna Y` e os
  tokens recebido/esperado.

## Análise semântica (`Semantic.hs`)

**Passada 1 — construção de ambientes** (`wrapPass1`, sem expressões):

- Constrói `ClassEnv` (classe → pai), `MethodEnv` (classe → método → assinatura)
  e `AttrEnv` (classe → atributo → tipo), semeados por `baseClassEnv` e
  `baseMethodEnv` (Object/IO/Int/String/Bool com `abort`, `type_name`, `copy`,
  `out_*`, `in_*`, `length`, `concat`, `substr`; `copy` e `out_*` retornam
  `SELF_TYPE`).
- Valida: pais indefinidos, **ciclos de herança** (reportados com o caminho
  completo), herança de `Int`/`String`/`Bool`, redeclaração de atributos e a
  existência de `Main.main() : Object` sem parâmetros.
- Os erros desta passada são **acumulados**; a passada 2 ainda executa.

**Passada 2 — tipagem** (`wrapPass2`):

- Mônada: `TypeCheck a = ReaderT Env (State [String])` — `Env` contém
  `classEnv`, `methodEnv`, `objectEnv` e `currentClass`; o estado é a lista de
  erros em crescimento.
- Reescreve cada nó para `Expr TypeInfo`, verificando: subtipagem
  (`isSubtype`, caminhando a hierarquia), regras de `SELF_TYPE`
  (`SELF_TYPE ⊑ T` sse `currentClass ⊑ T`; `SELF_TYPE` declarado como retorno
  ou em `new` resolve contra o tipo do receptor), conformidade de
  aridade/argumentos/retorno de chamadas com busca herdada
  (`findMethodWithOwner`), escopo de atributos e `let` com sombreamento,
  compatibilidade de atribuição, regras de operandos Int/Bool, tipagem de `=`,
  tipagem dos ramos de `case` com `findLowestAncestor` para o tipo de junção,
  e tipagem de `if`/`while`/bloco.
- Saída: `TypedProgram = ([Class TypeInfo], ClassEnv, MethodEnv, AttrEnv)` —
  exatamente as entradas da geração de código.

---

# Geração de código (`Gen.hs`)

## Visão geral

A geração é uma **tradução recursiva direta** sobre `Expr TypeInfo`, sem IR
intermediária. Cada nó emite texto LLVM IR imediatamente, encadeando um estado
mutável (contadores de nomes, buffers de saída) e um ambiente somente-leitura.

```haskell
type CodeGen a = ReaderT CodeGenEnv (State CodeGenState) a
```

- **`CodeGenEnv`** — tudo que pode ser calculado *antes* da emissão, construído
  uma única vez em `buildCodeGenEnv`:
  - ambientes herdados da análise semântica (`classEnv`, `methodEnv`, `attrEnv`);
  - `classAsts`/`classOrder` — features em ordem de declaração, classes base
    primeiro;
  - `classTags` — tags atribuídas em pré-ordem DFS; garante que os descendentes
    de uma classe formam um intervalo contíguo `[lo,hi]` (`classSpans`);
  - `methodSlots` — layout de vtables: slots do pai herdados por nome,
    sobrescritas reutilizam o slot, métodos novos são anexados;
  - `attrSlots` — layout de objetos: atributos anexados após os do pai, em
    `24 + 8k`;
  - `objectSizes` — tamanho do `malloc` por classe
    (`headerSize + 8·nº de atributos`; classes básicas fixas);
  - `locals`/`currentCls` — contexto mutável por função (sombreável via
    `local`).
- **`CodeGenState`** — mecânica de emissão:
  - `regCount`/`labelCount`/`strCount` → nomes únicos `%hint.N` / `label.N`
    (`freshReg`, `freshLabel`);
  - **dois buffers**: `globalBuffer` (nível de módulo: tipos, constantes,
    runtime) e `irBuffer` (funções), ambos acumulados em ordem reversa para
    anexação O(1) e unidos em `assembleIR`;
  - `stringConsts` — interning de literais: os bytes de cada literal são
    emitidos uma única vez como `@.str.N`;
  - `currentFunction`/`currentBlock` — controle de bloco usado por
    `emitLabelBlock`, para que os `phi` citem predecessores reais.

## Modelo de objetos e convenção de chamada

Todo valor COOL é um **objeto na heap** com o mesmo cabeçalho:

```
offset 0   i64 tag
offset 8   i64 size
offset 16  ptr tabela de despacho
offset 24  payload...
```

| Tipo | Payload |
|---|---|
| `Int` | `i32` em 24 |
| `Bool` | `i8` em 24 |
| `String` | `i32` comprimento em 24, `ptr` dados em 32 |
| classe do usuário | atributos `ptr` em `24 + 8k` |

Consequências:

- **Todo valor é `ptr`** — essa é a convenção de chamada: métodos são
  `ptr (ptr self, ptr args...) -> ptr`, sem casos especiais de ABI.
- **Despacho dinâmico**: carrega o ponteiro de tabela no cabeçalho (offset 16),
  calcula `getelementptr ptr, tabela, slot` e faz chamada indireta. O slot é
  calculado estaticamente a partir do tipo estático do receptor (ou de
  `currentCls` para `SELF_TYPE`).
- **Despacho estático** `e@C.m(...)`: chamada direta ao símbolo
  `@<dono>.m`, onde o dono é a classe que declara o método.
- **Igualdade**: valor para `Int`/`Bool` (unbox + `icmp`) e `String`
  (`strcmp`); identidade de ponteiro para os demais; curto-circuito para
  operandos que podem ser void.
- **`case`**: compara a tag do escrutínio com a tag de cada tipo de ramo, em
  ordem de código-fonte; sem correspondência → `@Object.abort`.

## Layout do módulo (7 fases)

`generateIR` executa, nesta ordem:

| Fase | Emite |
|---|---|
| `emitPreamble` | tipos `%Header`/`%StrBox`, declarações externas (`malloc`, `free`, `printf`, `scanf`, `sscanf`, `fgets`, `strcmp`, `strlen`, `exit`, `llvm.memcpy`), `@stdin` |
| `emitClassNamesAndProtos` | caixas de nome `@.tn.<C>` (constante no formato de String com tag, comprimento e bytes do nome), `@.tag_names` e `@.new_tbl` **ordenados por tag**, protótipos `@.proto.Int/Bool/String` (valores padrão compartilhados) |
| `emitDispatchTables` | `@.disp.<C>` — arrays planos de ponteiros de função, um por classe |
| `emitBuiltins` | runtime em IR: `Object.abort/type_name/copy`, `IO.out_string/out_int/in_string/in_int`, `String.length/concat/substr` |
| `emitConstructors` | `@.ctor.init.<C>` / `@.ctor.new.<C>` por classe |
| `emitUserMethods` | `define ptr @<C>.<m>(ptr %self, ptr %arg...)` para cada método do usuário |
| `emitMain` | `@main`: constrói `Main`, chama `Main.main`, retorna 0 |

O namespace `@.ctor.*` é reservado: classes do usuário podem declarar métodos
chamados `init`/`new`, então os construtores não podem colidir com símbolos do
usuário.

## Construtores e inicialização

Para cada classe `C` são emitidas duas funções:

- `@.ctor.init.<C>(self)` — grava os valores padrão/expressões de inicialização
  dos atributos **declarados em `C`** (não dos ancestrais), em ordem de
  declaração. Para `Int`/`Bool`/`String` também inicializa o payload
  (`0`, `false`, `""`). Expressões de inicialização são avaliadas com `self`
  disponível.
- `@.ctor.new.<C>()` — `malloc(size)`, grava o cabeçalho (tag, size, tabela de
  despacho) e chama `@.ctor.init` de cada ancestral **na ordem base → derivada**:

```llvm
define ptr @.ctor.new.Main() {
entry:
  %obj = call ptr @malloc(i64 64)
  ; tag, size, dispatch...
  call ptr @.ctor.init.Object(ptr %obj)
  call ptr @.ctor.init.IO(ptr %obj)
  call ptr @.ctor.init.Board(ptr %obj)
  call ptr @.ctor.init.CellularAutomaton(ptr %obj)
  call ptr @.ctor.init.Main(ptr %obj)
  ret ptr %obj
}
```

Assim, inicializadores rodam **ancestrais primeiro, depois a própria classe, em
ordem de declaração** — a semântica exigida pelo manual.

## Tradução de expressões

`emitExpr` é um grande *pattern match* sobre `Expr TypeInfo`. Padrões recorrentes:

- **`Value { valTy, valReg }`** — pequena estrutura para falar de "um registrador
  `ptr`" ou "uma condição `i1`" de forma uniforme.
- **Controle de fluxo emite blocos explicitamente** (`emitLabelBlock`) e une com
  `phi` — `if`, `while` e `case` seguem o mesmo desenho: avaliar → `br`
  condicional → emitir os dois braços → `br` para o bloco de junção → `phi`.
  `getBlock` registra o predecessor *real* para o `phi`.
- **Variáveis**:
  - `LocArg` — formais e variáveis de `case`: o registrador **é** o ponteiro do
    objeto (imutável);
  - `LocSlot` — `let` mutáveis: um `alloca` guarda o ponteiro, com
    `load`/`store` através dele.
  - `resolveVar` procura em locais, depois `self`, depois slots de atributo;
    `writeVar` grava em slot local ou em atributo de `self`.
- **`let` sem inicializador**: tipos de classe → `null`; `Int`/`Bool`/`String` →
  os objetos `@.proto.*` compartilhados (padrões COOL: `0`, `false`, `""` —
  **não** void).
- **Constantes**: `Int`/`Bool` chamam o construtor e gravam o payload;
  `String` chama `@.ctor.new.String` e aponta os dados para o literal
  internado.
- **Aritmética**: `unboxInt` nos dois lados, operação `i32` e `boxInt` do
  resultado. `Div` tem verificação de divisor zero.
- **Comparações**: unbox + `icmp` + `boxBool`.
- **`IsVoid`**: `icmp eq ptr, null` + `boxBool`.

## Despacho e herança

As vtables são **prefix-alinhadas**: a tabela de uma subclasse começa com os
slots do pai, na mesma ordem; sobrescritas mantêm o slot herdado. Isso permite
que um sítio de chamada compilado contra o tipo estático `T` carregue
`vtable[slot]` e ainda assim acerte a sobrescrita em qualquer subtipo.

```llvm
; e.m(...) com tipo estático T
%disp.p  = getelementptr inbounds i8, ptr %recv, i64 16
%disp    = load ptr, ptr %disp.p
%fslot.p = getelementptr inbounds ptr, ptr %disp, i64 <slot>
%f       = load ptr, ptr %fslot.p
%r       = call ptr %f(ptr %recv, ...)
```

`new SELF_TYPE` usa a tabela dinâmica `@.new_tbl`, indexada pela tag do próprio
`self` — o construtor correto é escolhido em tempo de execução.

## Runtime embutido

O runtime é emitido **dentro de cada `.ll`** (não há arquivo de runtime
separado), o que torna a saída autocontida: um único `clang arquivo.cl.ll` basta.
Ele cobre:

- métodos básicos de `Object` (`abort` imprime a classe dinâmica e sai com
  código 1; `type_name` consulta `@.tag_names`; `copy` copia pelo campo `size`);
- E/S de `IO` (`out_string`/`out_int` via `printf`; `in_int` via
  `fgets` + `sscanf`; `in_string` via `fgets` com remoção do `\n`);
- operações de `String` (`length`, `concat`, `substr`).

## Guardas de runtime

Três famílias de verificação evitam falhas de segmentação em programas que
passam na análise semântica mas falham em tempo de execução:

1. **Despacho sobre void** — antes de carregar a vtable, testa-se o receptor
   contra `null`; se for void, imprime `Dispatch on void.` e sai com código 1.
   A verificação é **omitida** quando o receptor é comprovadamente não nulo
   (`self` ou resultado de `new`), para não inchar chamadas comuns.
2. **`case` sobre void** — mesmo teste no escrutínio antes de ler a tag;
   imprime `Case on void.`.
3. **Divisão por zero** — `Div` testa o divisor e imprime `Division by zero.`.

Além disso, `=` com operandos possivelmente void faz curto-circuito para
comparação de ponteiros: `void = void` é verdadeiro, `void` contra qualquer
objeto é falso, e nenhum operando é desreferenciado.

Mensagens e comportamento seguem a semântica do manual, com textos definidos
pelo próprio compilador (o runtime de referência usa redação ligeiramente
diferente); isso está documentado em `testes/README.md`.

## Decisões de projeto e tradeoffs

1. **Sem IR intermediária** — emissão de texto é mais simples de depurar (o
   próprio `.ll` é o artefato) e adequada à escala do projeto. Custos: controle
   manual de blocos e ausência de passes de otimização.
2. **Tudo na heap, uniformemente** — ABI uniforme e layout pronto para coletor
   de lixo; custo: uma alocação por literal/operação.
3. **Runtime embutido em cada módulo** — saída autocontida, sem etapa de link
   extra; custo: centenas de linhas constantes de "boilerplate" por arquivo.
4. **Vtables prefix-alinhadas + tags DFS contíguas** — tornam despacho e testes
   de tipo O(1) e simples.
5. **Sem coletor de lixo** — alocações nunca são liberadas (trabalho futuro).

## Armadilhas encontradas (lições de validação)

Duas classes de bug só apareceram ao exercitar caminhos nunca testados:

- **Semântica de GEP**: `getelementptr [N x ptr], ptr @tab, i64 i, i32 0`
  avança `i` *arrays inteiros* (48 bytes cada), não elementos. O correto é
  `i64 0, i64 i` (primeiro índice percorre arrays, segundo percorre elementos).
  Afetava `type_name`, `abort` e `new SELF_TYPE`.
- **Ordenação de tabelas indexadas por tag**: `@.tag_names`/`@.new_tbl` devem
  ser emitidas em ordem de **tag**, não de nome de classe.

Ambos foram encontrados por testes de runtime (ver `testes/README.md`).

## Pontos de extensão

- `emitBuiltins` — adicionar funções de runtime sem tocar na geração de
  expressões.
- `emitVoidAbortCheck` — padrão para novas guardas de runtime.
- `classSpans` — já calculado; pode transformar cadeias de `case` em testes de
  intervalo.
- `emitPreamble` + declarações externas — primeiro passo para um runtime
  separado.

## Trabalho futuro

- **Coletor de lixo** — há exatamente cinco sítios de `malloc` (`@.ctor.new.*`,
  `Object.copy`, `in_string`, `concat`, `substr`) e nenhum `free`. Um coletor
  precisaria de: (a) rotear as alocações por um alocador próprio; (b) descoberta
  de raízes (pilha sombreada precisa, ou varredura conservadora de pilha e
  registradores); (c) mapa tag → campos-ponteiro para varredura precisa (as
  tabelas de tags já dão essa informação); (d) tratamento de buffers de string
  sem cabeçalho (prefixo de comprimento ou não-coletados); (e) política para
  áreas estáticas (`@.str.*`, `@.tn.*`, `@.proto.*` nunca são movidos). O campo
  `size` do cabeçalho pode servir de ponteiro de encaminhamento num coletor por
  cópia.
- Limite de profundidade de pilha e verificação de aritmética sobre void.
- Runtime separado (`runtime.bc` linkado ao módulo do programa).

# Tratamento de erros

Três formatos distintos, consumidos pela suíte de testes:

| Fase | Formato |
|---|---|
| Léxica | `Erro no Lexer: ...` (primeiro erro interrompe) |
| Sintática | `Foram encontrados N erros:` + bloco por erro (recuperação permite vários) |
| Semântica | linhas iniciadas por `-` (uma por erro), acumuladas nas duas passadas |

# Testes

`testes/run_tests.sh` roda:

- `errors/` — programas com erros; cada um tem `<nome>.cl.errors` com a
  **quantidade** esperada de diagnósticos (o harness conta linhas `-Linha` da
  análise semântica e `Erro em Linha` do parser);
- `valid/` — programas válidos, avaliados em três níveis: **codegen** (o `.ll` é
  emitido), **assemble** (compila com `llvm-as`/`clang`) e **output** (a saída
  coincide com o golden).

Os goldens e sua proveniência estão documentados em `testes/README.md`,
incluindo a regra de ouro: *re-verifique a derivação manual antes de assumir que
o compilador está errado*.

# Build

- `cabal build` dentro do devshell do flake (`nix develop`).
- Toolchain: GHC 9.10.3 e LLVM 19.
- O devshell desabilita *hardening* do Nix e silencia avisos de argumentos não
  usados do clang (`NIX_CFLAGS_COMPILE`), mantendo o build sem ruído.
