# Atalhos para build e testes.
#
# Variáveis opcionais (valem para todos os alvos test*):
#   M     filtra os testes pelo caminho (--match), ex.: M="0 vira 255"
#   SEED  fixa a seed do QuickCheck,              ex.: SEED=42
#   N     casos por propriedade (padrão: 100),     ex.: N=1000
#   ARGS  outras opções do hspec,                  ex.: ARGS="--pretty --times"
#
# Exemplos:
#   make test M="/Brainfck.ProgramState/" SEED=42
#   make test-fast M=decrementData
#   make test-watch M=Interpreter

STACK ?= stack
TEST_COMPONENT := brainfck-interpreter:test:brainfck-interpreter-test
FAILURE_REPORT := .hspec-failures

M ?=
SEED ?=
N ?=
ARGS ?=

HSPEC_ARGS = $(if $(M),--match "$(M)") \
             $(if $(SEED),--seed $(SEED)) \
             $(if $(N),--qc-max-success $(N)) \
             $(ARGS)

# $(call hspec,<opções extras>)
hspec = $(STACK) test --ta '$(strip $(HSPEC_ARGS) $(1))'

.DEFAULT_GOAL := help

.PHONY: help build test test-fast test-failed test-rerun test-watch ghci-test clean-failures

help: ## Mostra esta ajuda
	@grep -E '^[a-zA-Z_-]+:.*## ' $(MAKEFILE_LIST) | \
		awk 'BEGIN {FS = ":.*## "}; {printf "  \033[36m%-15s\033[0m %s\n", $$1, $$2}'
	@echo
	@echo "  Variáveis: M=<padrão> SEED=<n> N=<casos> ARGS=<opções hspec>"

build: ## Compila o projeto
	$(STACK) build

test: ## Roda os testes
	$(call hspec)

test-fast: ## Para na primeira falha e formata melhor os valores
	$(call hspec,--fail-fast --pretty)

test-failed: ## Mostra só os testes que falharam
	$(call hspec,--format failed-examples --pretty)

test-rerun: ## Roda só o que falhou da última vez (tudo, quando voltar a passar)
	$(call hspec,--failure-report $(FAILURE_REPORT) --rerun --rerun-all-on-success)

test-watch: ## Roda os testes a cada arquivo salvo
	$(STACK) test --file-watch --ta '$(strip $(HSPEC_ARGS))'

ghci-test: ## Abre o GHCi com a suíte de testes (use :main e :r)
	$(STACK) ghci $(TEST_COMPONENT)

clean-failures: ## Apaga o relatório de falhas do test-rerun
	rm -f $(FAILURE_REPORT)
