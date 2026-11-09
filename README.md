# Compilador de COOL
Um compilador para a linguagem de programação COOL (Classroom Object Oriented Language), feito em Haskell.

Esse projeto está sendo realizado como parte da disciplina de Compiladores na *UFF*.

## Fases do projeto

* __Fase 1: Analisador Léxico__ ✔
* __Fase 2: Analisador Sintático__ ✔
* __Fase 3: Analisador Semântico__ ✔
* __Fase 4: Geração de Código__ ✔

## Dependências
* GHC
* Cabal
* Nix usando flakes (Opcional, mas recomendado: instala as dependências acima automaticamente)

## Utilização

Para utilizar o compilador, usando Nix:
```bash
git clone https://github.com/Kaliberss/cool-compiler.git
cd cool-compiler
nix run . local/do/arquivo.cl
```

Para criar um ambiente de desenvolvimento com as ferramentas necessárias, usando Nix:

```bash
nix develop
```
Dentro do devshell (ou com as dependências instaladas globalmente), para compilar e executar:

```bash
cabal build
cabal run . local/do/arquivo.cl
```

O compilador executa as quatro fases do projeto: se o programa passou pela análise semântica, emite um arquivo `arquivo.cl.ll` com **LLVM IR** gerado a partir da AST tipada. Para gerar um executável com o binário compilado, é necessário possuir o LLVM (o devshell do Nix já o fornece):

```bash
llvm-as --opaque-pointers arquivo.cl.ll
clang arquivo.cl.bc -o programa
./programa
```

## Testes

O diretório `testes/` contém uma suíte de testes (`run_tests.sh`) com:

* `errors/` — programas com erros sintáticos ou semânticos; cada um tem um arquivo `<nome>.errors` com a quantidade de erros esperada.
* `valid/` — programas válidos; cada um tem um golden `<nome>.expected` com a saída correta (verificada manualmente conforme a semântica do manual do Aiken), além de um `<nome>.stdin` opcional.

Para rodar a suíte (requer `cabal build` já concluído):

```bash
cd testes
./run_tests.sh
```

Os testes válidos são avaliados em três níveis: **codegen** (o `.ll` é emitido), **assemble** (o binário compila com `llvm-as` + `clang`) e **output** (a saída do programa coincide com o golden).

