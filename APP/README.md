# SWAT–CE-QUAL-W2

Aplicativo desenvolvido em R Shiny para apoiar o acoplamento de dados do
SWAT com o CE-QUAL-W2, executar simulações, calcular métricas de desempenho
e realizar otimizações de parâmetros.

## Funcionalidades

- Leitura e preparação de resultados do SWAT.
- Seleção de um arquivo de controle `.npt` do CE-QUAL-W2.
- Simulações hidrodinâmicas e de qualidade da água.
- Execução padrão ou dividida em janelas de monitoramento.
- Cálculo de RMSE, MAE, Bias, NSE, KGE e Skill de Persistência.
- Otimização multiobjetivo com MOPSO-CD.
- Cenarização de afluências e engenharia reversa de vazão.
- Geração de gráficos e cópia organizada dos resultados.
- Monitoramento do processo do CE-QUAL-W2, com volta automática ao modo BAT.
- Encerramento automático do modelo quando um erro é detectado.
- Recusa de simulações que não chegam ao dia final (TMEND).
- Penalização de execuções inválidas durante a otimização.
- Proteção para arquivos abertos ou bloqueados no Windows.

## Requisitos

O aplicativo foi preparado para execução no Windows.

- R 4.5 ou versão compatível.
- PowerShell disponível no sistema.
- Permissão para executar os programas do CE-QUAL-W2.
- Acesso à internet na primeira instalação dos pacotes do R.

Os executáveis esperados na pasta `bin` são:

- `W2Pre3.7.exe`
- `w2_3.7_64.exe`

Antes de redistribuí-los, verifique as condições de licença do CE-QUAL-W2.

## Instalação

1. Baixe ou clone este repositório.
2. Abra o R na pasta do projeto.
3. Instale as dependências executando:

```r
source("loadPackages.R")
```

Os pacotes serão instalados em `R-library`, dentro do próprio projeto.
O pacote `mopsocd` é instalado a partir de:

```text
packages/mopsocd_0.5.1.tar.gz
```

## Execução

Pelo R:

```r
source("run_app.R")
```

Pelo PowerShell, a partir da pasta do projeto:

```powershell
Rscript .\run_app.R
```

O aplicativo usa uma porta livre escolhida automaticamente e mostra o
endereço no console (por exemplo, `http://127.0.0.1:5123`). Para fixar uma
porta, defina-a antes de iniciar:

```r
options(shiny.port = 4891)
source("run_app.R")
```

## Preparação dos dados do CE-QUAL-W2

No aplicativo, selecione diretamente o arquivo de controle `.npt`. A pasta
que contém esse arquivo passa a ser considerada o diretório da simulação.

Essa pasta deve conter os arquivos referenciados pelo arquivo de controle,
como batimetria, séries de entrada e demais dados exigidos pelo CE-QUAL-W2.

Também deve existir uma planilha de dados observados com o padrão:

```text
dados_obs_<sigla>.xlsx
```

A planilha deve possuir uma aba com o mesmo nome:

```text
dados_obs_<sigla>
```

Exemplo para o reservatório Edson Queiroz:

```text
Arquivo: dados_obs_edq.xlsx
Aba:     dados_obs_edq
```

Antes de simular, o aplicativo confere se o arquivo de controle tem os
cartões que ele altera (`TIME CON`, `INIT CND`, `TSR SEG`, `BTH FILE` com o
arquivo de batimetria presente na pasta, `CST ICON` com as linhas PO4, DO e
ALG1, e os cartões específicos de cada tipo) e informa o que estiver
faltando. Nos tipos 1 e 2 também é necessário o arquivo `wscR.prn`, usado
como modelo para gravar o `wsc.prn`.

### Escala dos parâmetros

A tabela de limites da tela, os arquivos de parâmetros da aba Simulação e os
resultados da otimização (`parametros_otm.csv`, `pareto_resultados.csv`)
usam sempre a escala real dos parâmetros (por exemplo, WSC entre 0,3 e 1,0,
faixa baseada no manual do CE-QUAL-W2: 0,5–0,9 para locais abrigados e 1,0
para terreno aberto).
Apenas o otimizador trabalha internamente com alguns parâmetros multiplicados
(WSC ×10, EXH2O ×100, taxas de algas e SOD ×10, AHSP ×100).

## Simulação

O fluxo de uma simulação é:

1. Leitura e validação dos arquivos de entrada.
2. Preparação dos arquivos utilizados pelo CE-QUAL-W2.
3. Execução opcional do pré-processador.
4. Execução monitorada do CE-QUAL-W2.
5. Leitura dos arquivos de resultado.
6. Cálculo das métricas.
7. Geração de gráficos e cópia dos resultados.

Observado e simulado são comparados pelo dia juliano (JDAY). A clorofila-a
simulada (µg/L) é obtida do ALG1 do modelo (mg/L) dividido pelo ACHLA do
cartão `ALG STOI`, quando a saída não traz o derivado CHLA.

Se o CE-QUAL-W2 falhar ou não chegar ao dia final, as métricas daquele
conjunto de parâmetros ficam em branco (NA) em `metricas.csv`, com o motivo
na coluna `falha`, e os arquivos da pasta não são usados.

No modo por janelas, o processo é repetido para cada intervalo definido
pelos dados de monitoramento. Os resultados são gravados na subpasta
`Janela`. Cada janela começa com a cota e a temperatura observadas na
campanha inicial; no tipo 3, também com o fósforo, o OD e a clorofila
(convertida em ALG1 pelo ACHLA) dessa campanha, quando disponíveis.

## Otimização

A otimização utiliza o pacote MOPSO-CD com `opt = 0`, correspondente à
minimização.

Na tabela de limites, a caixa "Otimizar" (marcada por padrão) define quais
parâmetros entram na otimização. Desmarcado, o parâmetro fica fixo no
"Valor fixo", que vem preenchido com o valor atual do `.npt` selecionado
(AFW/BFW/CFW do HEAT EXCH, AX/DX/CBHE do HYD COEF, EXH2O/BETA do EX COEF,
taxas de algas do ALGAL RATE, SOD do S DEMAND), do `wscR.prn` (WSC) e do
`shade.prn` da pasta (SHADE). O valor pode ser editado (aceita vírgula
decimal). O otimizador busca só os parâmetros marcados, e os arquivos
`parametros_otm.csv` e `pareto_resultados.csv` continuam com todas as
colunas, com os fixos no valor escolhido.

### Acompanhamento da otimização

Cada otimização cria a pasta
`<pasta do .npt>/otimizacao/<AAAA-MM-DD_HHhMM>_tipo<N>/`, atualizada a cada
avaliação:

- `configuracao.txt`: tipo, objetivos, população, gerações, limites e
  parâmetros fixos;
- `avaliacoes.csv`: uma linha por avaliação (número, geração, hora, duração,
  parâmetros na escala real, funções objetivo e situação: válida ou
  penalizada, com o motivo);
- `pareto_atual.csv`: soluções não dominadas até o momento;
- `progresso.png`: gráfico com a evolução de cada função objetivo (melhor
  valor acumulado em vermelho, penalizadas em laranja) e o Pareto atual;
- `pareto_final.csv`: o Pareto devolvido pelo MOPSO-CD, ao terminar.

Os CSV usam ponto e vírgula e vírgula decimal (abrem direto no Excel). Se um
deles estiver aberto no Excel, a gravação é adiada para a avaliação
seguinte, sem interromper a otimização. Quando o app roda no RStudio, o
gráfico também aparece na aba Plots a cada avaliação.

Para permitir a maximização de NSE e Skill, os valores válidos dessas
métricas são multiplicados por `-1` antes de serem entregues ao algoritmo.

Execuções inválidas recebem a penalidade:

```text
1e+06
```

A penalidade é aplicada quando:

- O CE-QUAL-W2 gera `W2Errordump.opt`.
- O processo termina com erro.
- A simulação para antes do dia final (TMEND), por exemplo quando a janela
  do modelo é fechada.
- Os arquivos de resultado não são atualizados.
- Os resultados não podem ser lidos ou são inválidos.
- Uma métrica retorna `NA`, `Inf` ou `-Inf`.

Após a penalização, a otimização continua com o próximo conjunto de
parâmetros.

## Monitoramento do CE-QUAL-W2

Simulação, Otimização e Cenarização executam o modelo da mesma forma. O
script `scripts/executar_cequal_monitorado.ps1` acompanha cada execução:

- Detecta um novo `W2Errordump.opt` e encerra o modelo.
- Verifica se o modelo continua trabalhando: conta como progresso tanto a
  atualização dos arquivos de saída quanto o uso de CPU pelo W2 (pelo menos
  meio núcleo a cada 10 s). O W2 guarda as saídas em memória e grava em
  blocos, então os arquivos podem ficar minutos sem mudar com o modelo
  rodando normalmente. Se não houver nem uma coisa nem outra além do limite
  de inatividade (aba CEQUAL, padrão de 300 segundos), o modelo é
  considerado travado e é encerrado.
- Impõe um limite máximo de 6 horas para uma única execução.
- Impede o uso de resultados antigos como se fossem da execução atual.

Se o monitor não conseguir iniciar o modelo (por exemplo, PowerShell
bloqueado), o aplicativo executa o CE-QUAL-W2 pelo modo BAT automaticamente
e avisa na tela.

Depois de qualquer execução sem erro, o aplicativo confere se o FLOWBAL e a
série temporal (TSR) chegaram ao dia final (TMEND) do `w2_con.npt`. O
CE-QUAL-W2 grava apenas parte das saídas quando é interrompido, então uma
execução incompleta é recusada.

O aplicativo também lê o `w2.wrn` da execução. O W2 pode continuar rodando
depois de um erro de volume grande (por exemplo, nível abaixo da camada de
superfície) e terminar com o balanço de água errado. Se o maior "volume
error" passar de 1 hm³ (option `flowqual.limite_erro_volume`, em m³), a
execução é penalizada na Otimização; na Simulação e na Cenarização os
resultados são mostrados com um aviso. Avisos menores ficam só no log.

Os detalhes da última execução são registrados em:

```text
execucao_cequal.log
```

## Arquivos bloqueados

No Windows, arquivos abertos no Excel ou em outro programa podem ficar
bloqueados.

Em leitura ou gravação, o aplicativo interrompe a operação e informa qual
arquivo está bloqueado. Feche o arquivo e inicie novamente a operação.

## Conversão dos dados do SWAT

Na aba SWAT, as cargas diárias (kg) são convertidas em concentrações (g/m³)
dividindo pela vazão do dia. Nos dias com vazão zero, repete-se a última
concentração válida do mesmo braço (ou 0, se ainda não houver nenhuma). A
clorofila é convertida em algas com o ACHLA do arquivo `.npt` selecionado na
aba CEQUAL. Os valores são gravados com até 5 casas decimais, dentro das 8
colunas usadas pelo CE-QUAL-W2.

## Cenarização

O cenário deve conter os arquivos de vazão, temperatura e concentração de
cada braço com os nomes mostrados na prévia (por exemplo,
`FLOW_OUTcms_br1_S1.prn`). Se algum estiver faltando, a execução é
interrompida com a lista dos arquivos ausentes. Apenas o `w2_con.npt` do
cenário e esses arquivos são copiados para a pasta base.

## Estrutura principal

```text
.
├── app_swat_cequal.R
├── loadPackages.R
├── R/
│   ├── contexto_simulacao.R
│   ├── FUNC_simalation_calibration_otimizacao_CEQUALW2.R
│   ├── io_seguro.R
│   ├── ReadFile_cio_SWAT.R
│   ├── ReadFile_Rch_SWAT.R
│   └── engenharia_reversa/
├── scripts/
│   ├── executar_cequal_monitorado.ps1
│   ├── selecionar_arquivo_npt_windows.ps1
│   └── selecionar_pasta_windows.ps1
├── packages/
│   └── mopsocd_0.5.1.tar.gz
├── run_app.R
├── bin/
│   ├── W2Pre3.7.exe
│   └── w2_3.7_64.exe
└── exemplo/
    └── EDQ_2016_2025/        (açude Edson Queiroz, 2016–2025: entradas do
                               CE-QUAL-W2, dados observados, cenários de
                               referência e análise de sensibilidade;
                               ver exemplo/EDQ_2016_2025/README.md)
```

## Arquivos que não devem ser publicados

Dados locais, bibliotecas instaladas e resultados não devem fazer parte do
repositório. Recomenda-se incluir no `.gitignore`:

```gitignore
Reservatorios/
R-library/
.Rhistory
.RData
.Rproj.user/
Rplots.pdf
*.log
resultados_tipo*/
Resultados_tipo*/
```

O `.gitignore` do projeto já inclui essas entradas e os arquivos locais da
revisão (`_backup_revisao/`, `_testes_referencia/`, `testes_revisao_etapa*.R`).

## Engenharia Reversa

Os componentes da Engenharia Reversa estao separados por responsabilidade:

```text
R/engenharia_reversa/
|-- core.R
|-- dados.R
|-- api.R
|-- cequal_exportacao.R
`-- shiny.R
```

A base utilizada em tempo de execucao permanece em
`dados_engenharia_reversa/`. Para reconstruir essa base a partir dos arquivos
mestres, use a ferramenta administrativa:

```powershell
Rscript .\scripts\engenharia_reversa\preparar_base_engenharia_reversa.R DIR_ORIGEM DIR_DESTINO
```

Esse script nao e carregado durante a execucao normal do aplicativo.

## Arquivos legados

Copias antigas que nao participam da execucao foram preservadas em:

```text
arquivo/
|-- duplicatas_raiz/
|   |-- FUNC_simalation_calibration_otimizacao_CEQUALW2.R
|   `-- ReadFile_cio_SWAT.R
`-- legado/
    |-- app_swat_cequal-NOTEBOOK-DC.R
    `-- -NOTEBOOK-DC.Rhistory
```

As versoes ativas dos dois scripts duplicados ficam em `R/`. A pasta
`Reservatorios/` nao faz parte desta reorganizacao.

## Problemas comuns

### O aplicativo não encontra o arquivo `.npt`

Selecione novamente o arquivo de controle pelo botão do aplicativo. Não é
necessário renomeá-lo para `w2_conR.npt`.

### Uma planilha não pode ser aberta

Feche o arquivo no Excel e verifique se ele está disponível localmente,
especialmente quando estiver armazenado no OneDrive.

### O CE-QUAL-W2 apresentou erro

Consulte:

```text
W2Errordump.opt
w2.err
execucao_cequal.log
```

Em uma otimização, a execução inválida será penalizada e o processamento
continuará.

### Avisos sobre pacotes compilados em outra versão do R

Esses avisos normalmente não impedem a execução. Para removê-los, reinstale
os pacotes utilizando a mesma versão do R instalada no computador.

## Privacidade

Não publique planilhas, arquivos de reservatórios, resultados ou outros
dados que contenham informações restritas. A pasta `Reservatorios` deve
permanecer somente no computador do usuário, salvo quando houver autorização
expressa para sua distribuição.
