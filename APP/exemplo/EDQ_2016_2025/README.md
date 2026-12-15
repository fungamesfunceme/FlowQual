# Exemplo: açude Edson Queiroz (2016–2025)

Modelo CE-QUAL-W2 do açude Edson Queiroz (bacia do Acaraú, Ceará), com a
batimetria `bath2016-1.prn` (76 segmentos × 42 camadas). As séries são
avaliadas no segmento 49, próximo à barragem, onde fica o ponto de
monitoramento EDQ-01. O período das simulações de referência é de 01/01/2016
a 31/12/2020 (JDAY 1 a 1827).

## Conteúdo

### Raiz: arquivos de entrada do exemplo

Cenário de engenharia reversa com matéria orgânica, com os parâmetros da
avaliação 84 (o mesmo de `Resultados_tipo1/t3_aval84_ER_MO`).

| Arquivo | Conteúdo |
|---|---|
| `w2_con.npt` | arquivo de controle do CE-QUAL-W2 |
| `bath2016-1.prn` | batimetria |
| `Met_EDQ_2016_2025_ERA5vento.prn` | meteorologia (vento do ERA5) |
| `Qin1/2_Edson_Queiroz_2016_2025.prn` | vazões afluentes (engenharia reversa) |
| `Qout1/2_Edson_Queiroz_2016_2025.prn` | vazões efluentes |
| `Tin1/2_EDQ_2016_2025.prn` | temperaturas afluentes |
| `CIN_BR1.prn`, `CIN_BR2.prn` | concentrações afluentes (PO4, LDOM, LPOM, algas e OD) |
| `graph.npt`, `shade.prn`, `wsc.prn` | gráficos, sombreamento e coeficiente de vento |
| `parametros_tipo1.csv`, `parametros_tipo3.csv` | parâmetros para as simulações dos tipos 1 e 3 |
| `dados_obs_edq.xlsx` | dados observados (cota, temperatura, fósforo, clorofila-a, OD) |
| `Perfis_edq.xlsx` e `dados_perfil/` | perfis verticais medidos (consolidados e arquivos originais) |
| `output.rch.zip`, `file.cio` | saída do SWAT usada pelo módulo SWAT do app (descompacte o `output.rch.zip` antes de usar) |

### `Resultados_tipo1/`: cenários de referência do relatório

- `t3_aval84_ER_MO`: entradas de engenharia reversa.
- `t3_aval84_SWAT_MO`: entradas do SWAT (`qin`, `tin` e `cin` gerados pelo
  módulo SWAT do app, com a matéria orgânica calculada a partir do ORGP).

Cada pasta contém os arquivos de entrada e as saídas `tsr_1_SEG49.OPT`,
`WL.OPT` e `FLOWBAL.OPT`, além de uma figura com os resultados.

### `sensibilidade_SWAT_MO/`: análise de sensibilidade

`Anexo_analise_sensibilidade_SWAT.zip` contém os 30 cenários da análise de
sensibilidade das entradas do SWAT (entradas e saídas principais), os
scripts de execução e a pasta `_analise` com as séries, os perfis extraídos,
as tabelas e as figuras do relatório. Veja o `LEIAME.txt` dentro do zip.

## Arquivos não incluídos

As saídas `cpl_1.opt`, `spr_1.opt` e `snp.opt` não foram incluídas por serem
muito grandes (centenas de MB por simulação); são geradas novamente ao rodar
o modelo.
