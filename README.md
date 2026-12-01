# Aplicação IC — V0

Aplicação Shiny para visualizar as edificações da UFBA e calcular indicadores de acessibilidade por caminhada, carro e BUZUFBA + caminhada com `r5r`.

## Estrutura

- `ui.R` e `server.R`: inicialização da aplicação;
- `R/`: configuração, carregamento dos dados, rede R5, cálculos de acessibilidade e itinerários, e interface do servidor;
- `data/edif_ufba.gpkg`: edificações UFBA fornecidas no projeto;
- `data/network/`: arquivo OSM e arquivo GTFS usado pelo `r5r`;
- `outputs/`: resultados exportados no futuro.

A interface permite também escolher uma origem, um destino e traçar um itinerário de caminhada ou carro; o itinerário de ônibus aparece quando houver GTFS.

A aba **Experimentos GeoReDUS** reúne dois protótipos de visualização baseados nas camadas **Partidas por Hora** e **Tempos de viagem**. Partidas por hora conta os embarques programados nas paradas de cada hexágono na hora escolhida, considerando os serviços ativos na próxima terça-feira e permitindo filtrar as linhas B1–B5; a tabela mantém os totais individuais por parada. Em Tempos de viagem, o usuário escolhe uma parada e um horário; o R5 estima o tempo até os centros de uma malha hexagonal e colore cada hexágono por essa estimativa. A tabela lista as paradas alcançadas dentro do limite escolhido. A estimativa considera BUZUFBA e caminhada. Esses painéis são experimentais e não alteram os indicadores da análise principal.

## Executar

Instale as dependências em R:

```r
install.packages(c("shiny", "shinydashboard", "sf", "dplyr", "tidyr", "ggplot2", "leaflet", "viridisLite", "r5r"))
```

Abra `v0.Rproj` no RStudio e execute:

```r
shiny::runApp(".")
```

Também é possível iniciar a partir da pasta `projetinho` com `shiny::runApp("aplicação_IC/v0")`. O comando `shiny::runApp("v0")` só funciona quando a pasta de trabalho já é `aplicação_IC`.

O app localiza o JDK 21 instalado pelo `rJavaEnv` no Windows e configura a memória do Java ao iniciar a sessão. Se a sessão R já tiver iniciado outra JVM, reinicie-a antes de abrir o app. Na primeira execução, o `r5r` pode baixar o motor R5 e montar a rede a partir do PBF; isso pode levar alguns minutos. A rede R5 fica em memória durante toda a sessão Shiny, sendo compartilhada pelos cálculos de indicadores e de rotas. Se o PBF ou algum GTFS mudar, o app encerra a rede em memória e a reconstrói; ao fechar a sessão, libera a rede.

## Dados da rede

O arquivo OSM fornecido está em `data/network/planet_-38.536_-13.012_8de0f768.osm.pbf`. Ele permite calcular rotas de caminhada e de carro. O mapa usa o fundo claro Stadia Alidade Smooth; em execução local (`localhost`), o provedor permite acesso sem chave de API e exige a atribuição apresentada no mapa.

O GTFS em `data/network/buzufba_gtfs.zip` fornece horários, viagens, linhas e pontos de parada do ônibus. O app lê as paradas (`stops.txt`) e formas das linhas (`shapes.txt`) para desenhá-las no mapa, e associa as formas aos nomes das linhas usando `trips.txt` e `routes.txt`. No mapa principal, paradas e linhas começam desligadas; cada linha B1 a B5 tem seu próprio controle e cor. A escala da variável do mapa pode ser alternada entre Viridis, Magma e Inferno. O `r5r` combina o GTFS com a rede de ruas do OSM para estimar esperas, baldeações e tempos de transporte coletivo, incluindo caminhada até e desde as paradas. Para caminhada e carro, o GTFS não é usado: o `r5r` calcula esses trajetos sobre o OSM. Os arquivos GTFS são descobertos na pasta da rede quando o app inicia; a opção de ônibus aparece quando há um arquivo `.zip` disponível.

### Trocar o GTFS no futuro

A tela de upload ainda não está implementada. Para aceitar outro feed depois, a aplicação pode receber um `.zip`, validá-lo (arquivos obrigatórios, colunas, datas de vigência e referências entre viagens, linhas e paradas) e só então substituir o feed ativo. A substituição deve ocorrer como uma operação única, para a sessão nunca ler um arquivo pela metade. Como a chave de cache da rede inclui tamanho e data de alteração dos arquivos OSM/GTFS, a próxima solicitação detectará a troca, encerrará a rede R5 antiga e montará outra. A interface também deve recarregar paradas e linhas do feed aprovado. Assim, o upload poderá ser adicionado como uma etapa de entrada de dados sem misturar validação, mapa e cálculos.

## Indicadores

O painel lateral permite escolher oportunidades (edificações, centros de convivência, refeitórios e bibliotecas), limiares (15, 30, 45 e 60 minutos) e modo de viagem. O cálculo guarda todas as categorias e os quatro limiares para o modo selecionado, então os filtros de oportunidades e tempo atualizam a tabela e os gráficos sem remontar a rede R5. A variável do mapa pode ser escolhida entre as métricas desse modo. As categorias iniciais de RU e bibliotecas são definidas em `DEFAULT_BUILDING_CATEGORIES`; elas são cumulativas com edifícios de aula (por exemplo, PAC e São Lázaro podem ser aula e RU). Centro de convivência está disponível como oportunidade desde o início, sem edificações marcadas por padrão. Na aba **Oportunidades**, clique no ponto de uma edificação para abrir a janela com as categorias cumulativas; a lista abaixo do mapa agrupa as edificações marcadas por oportunidade e permite editar cada uma. As alterações valem somente na sessão. Os gráficos resumem a distribuição por edificação e usam facetas em grade: limiares de tempo nas linhas e oportunidades nas colunas. A terça-feira de referência é a próxima terça, às 10:40 no horário de Salvador.

O corpo principal tem uma aba com o mapa acima dos gráficos e outra com a tabela. Clique em qualquer contagem da tabela para ver os destinos daquela categoria alcançados a partir da edificação da linha e o tempo total estimado até cada destino. O primeiro clique calcula os tempos entre essa origem e os pontos de destino; eles ficam em memória na sessão para abrir rapidamente outros limites e categorias da mesma origem e modo.

A aba **Oportunidades** calcula pela rede R5 quantas edificações alcançam ao menos uma oportunidade de cada tipo em 5, 10, 15, 25, 30 e 45 minutos. O cálculo usa o modo selecionado no painel lateral e a partida de terça-feira às 10:40. As categorias editadas valem somente durante a sessão.

Os arquivos de rotas existentes no app anterior registram deslocamentos `WALK`; por isso, não são usados como trajetos do BUZUFBA.
