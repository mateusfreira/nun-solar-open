# NunSolar (código aberto)

*[Read in English](README.md)*

> [!WARNING]
> **Este projeto é "vibe coded".** A maior parte do código foi escrita com assistentes de programação por IA e não foi revisada linha por linha. Ele conversa com equipamentos de verdade: inversores, baterias, controladores de carga e tomadas inteligentes. Leia e confira o que ele faz antes de usar na sua instalação, principalmente automações que ligam ou desligam aparelhos ou mudam configurações de bateria ou carregador. O uso é por sua conta e risco (veja a [licença MIT](LICENSE)).
>
> Para instalações fora do comum ou situações críticas, você pode falar com o autor sobre uma consultoria: [Mateus Freira](https://github.com/mateusfreira). Este é um projeto pessoal, então não há garantia de horário disponível; ajudo com prazer quando der. Para bugs e dúvidas, abra uma [issue](https://github.com/mateusfreira/nun-solar-open/issues).

Um painel que roda no seu próprio servidor, para uma casa off-grid ou com energia solar:
- fluxo de energia ao vivo e as baterias;
- seus aparelhos, com regras de automação e alertas (Telegram, webhooks);
- câmeras, ao vivo e com eventos;
- painéis que você manda para a TV;
- segurança: detectores de gás e de fumaça Tuya (cada alarme do registro de eventos na nuvem, mesmo um curto) e todas as temperaturas, com alertas no Telegram em um clique;
- retorno do investimento: quanto os equipamentos custaram, quanto a casa já economizou e quando eles se pagam (pelo histórico de um inversor Felicity);
- uma biblioteca de manuais dos equipamentos, para tirar dúvidas.

* **Frontend:** [Elm](https://elm-lang.org) (`frontend/`), com uma pequena ponte em JavaScript.
* **Backend:** Rust (`backend/`): API HTTP (axum), banco SQLite, motor de regras e conectores dos aparelhos.
* **Atualização ao vivo:** [NunDB](https://github.com/mateusfreira/nun-db). O servidor grava cada nova leitura e cada evento no NunDB, e o navegador acompanha essas chaves com um usuário só de leitura. Toda vez que inicia, o NunSolar cria o que precisa no NunDB (banco, um usuário de escrita e um só de leitura, permissões); não há nada para configurar à mão.

## Telas

*Da casa simulada de demonstração (`NUNSOLAR_DEMO=1`), sem dados reais.*

![Fluxo de energia: sol, inversores, baterias e EcoFlow, ao vivo](docs/screenshots/energy-flow.jpg)

| Painel central | Mapa dos aparelhos |
|:---:|:---:|
| ![Painel central: números ao vivo sobre a ilustração da propriedade](docs/screenshots/central-dashboard.jpg) | ![Mapa dos aparelhos: arraste os aparelhos para a casa](docs/screenshots/device-map.jpg) |
| **Painel na TV** | **Planejador off-grid** |
| ![Painel na TV: números grandes para a TV da parede](docs/screenshots/tv-dashboard.jpg) | ![Planejador off-grid: das contas de luz ao sistema completo](docs/screenshots/offgrid-planner.jpg) |

## Vídeos

| [![NunSolar: o app](docs/videos/app.jpg)](https://youtu.be/zjAc64WRm8k) | [![DevTools + IA: tirando os dados do inversor](docs/videos/devtools.jpg)](https://youtu.be/xHCzgjEG6DQ) | [![Planejador off-grid](docs/videos/offgrid-planner.jpg)](https://youtu.be/V0h2OcL7SMs) |
|:---:|:---:|:---:|
| **[Criei com IA o APP que controla minha CASA OFF-GRID](https://youtu.be/zjAc64WRm8k)**<br>O app: o que ele faz e como eu uso em casa (8/12/2026) | **[O vídeo que a Felicity Solar não quer que você veja](https://youtu.be/xHCzgjEG6DQ)**<br>Para devs: como tirei os dados do inversor com DevTools + IA (10/12/2026) | **[Quanto custa deixar a CASA TODA off-grid?](https://youtu.be/V0h2OcL7SMs)**<br>O simulador off-grid grátis e de código aberto ([experimente](https://blog.freira.dev/nunsolar-site/offgrid/)) (15/12/2026) |

## Começo rápido (Docker)

Você precisa de:
- **Docker com o Compose** (Docker Desktop, OrbStack, ou Docker Engine no Linux). Funciona em x86-64 e ARM (Apple Silicon, Raspberry Pi 4/5).
- **Cerca de 6 GB livres em disco e 2 GB de RAM** para a primeira compilação, que compila o servidor em Rust e leva de 5 a 15 minutos. O app rodando precisa de bem menos (menos de 100 MB de RAM).

```sh
git clone https://github.com/mateusfreira/nun-solar-open.git
cd nun-solar-open
docker compose up -d --build
```

Abra <http://localhost:3001>. Uma instalação nova abre em **Getting started** (Primeiros passos). Ali você conecta seus aparelhos, ou experimenta antes uma casa simulada; a demonstração nunca mexe nos seus dados reais.

Isso sobe três contêineres:
- **nunsolar**, o app, na porta 3001;
- **nun-db**, a atualização ao vivo, na porta 3012;
- **go2rtc**, o vídeo das câmeras, sem porta própria: o navegador recebe o vídeo pelo NunSolar.

Comandos úteis:

```sh
docker compose logs -f nunsolar         # acompanhar o log do app
docker compose ps                       # o que está rodando
docker compose down                     # parar (seus dados ficam)
git pull && docker compose up -d --build   # atualizar para a versão mais nova
```

Seus dados ficam no volume do Docker `nunsolar-data` (o banco SQLite). O NunDB só repassa os valores ao vivo e é recriado a cada início, então não há nada nele para guardar. Para fazer backup, copie o banco para fora: `docker compose cp nunsolar:/data/nunsolar.db ./nunsolar-backup.db`.

### Outras portas

Se a porta 3001 ou 3012 já estiver em uso na sua máquina:

```sh
NUNSOLAR_PORT=8080 NUNDB_PORT=3013 docker compose up -d --build
```

### Abrindo o NunSolar de outro computador ou do celular

O navegador fala com duas portas do servidor: o app (3001) e o NunDB (3012), que traz a atualização ao vivo. As duas precisam estar acessíveis (confira o firewall do servidor), e o NunSolar precisa dizer ao navegador onde está o NunDB:

```sh
NUNDB_PUBLIC_URL=ws://192.168.1.50:3012 docker compose up -d --build
```

Troque `192.168.1.50` pelo endereço do seu servidor. Se o NunDB não for alcançado, as páginas abrem e se atualizam a cada 30 segundos, mas nada se mexe ao vivo.

Para acessar de fora de casa, prefira uma VPN como o [Tailscale](https://tailscale.com) em vez de abrir portas para a internet. O NunSolar não tem login próprio. Se colocar o NunSolar atrás de um proxy reverso com HTTPS, passe o NunDB pelo proxy também e use `NUNDB_PUBLIC_URL=wss://…`, porque uma página em HTTPS não pode abrir uma conexão `ws://` simples.

### Experimentar uma casa simulada

Para rodar o servidor inteiro como uma casa simulada, já com todos os aparelhos (para demonstrar ou desenvolver):

```sh
NUNSOLAR_DEMO=1 NUNSOLAR_DEMO_SEED=full docker compose up -d --build
```

Sem `NUNSOLAR_DEMO_SEED=full` a casa simulada começa vazia, e você adiciona os aparelhos simulados em Primeiros passos.

## Câmeras

Câmeras Intelbras e qualquer câmera que fale ONVIF/RTSP funcionam com o go2rtc que já vem junto:

1. Em **Primeiros passos** (ou **Aparelhos → Adicionar**), escolha **Intelbras / câmera ONVIF**.
2. Informe o IP da câmera, o usuário (normalmente `admin`) e a senha. A **busca** também encontra câmeras na rede.
3. A câmera aparece na página **Câmeras** com uma foto e o vídeo ao vivo.

Bom saber:
- **A câmera precisa ser alcançável a partir da máquina do Docker** nas portas 80 (HTTP, fotos) e 554 (RTSP, vídeo).
- **No macOS** (Docker Desktop ou OrbStack), libere o app do Docker em **Ajustes do Sistema → Privacidade e Segurança → Rede Local**. Sem isso os contêineres não alcançam as câmeras da sua rede.
- **Senha errada bloqueia.** Câmeras Intelbras e outras baseadas em Dahua bloqueiam um cliente por cerca de 30 minutos depois de algumas tentativas erradas. Se a foto der "401" com a senha certa, espere e tente de novo.
- **Câmeras Google Nest** precisam de um projeto Google Device Access (uma taxa única de US$ 5 cobrada pelo Google). Coloque os dados dele em **Configurações → Google Nest** e use **Conectar**.

## Opcional: baterias por Bluetooth (XiaoXiang / JBD)

Baterias cujo BMS você lê com o app de celular "XiaoXiang" (placas JBD) são lidas por Bluetooth por um pequeno contêiner auxiliar. **Só em servidores Linux**: o auxiliar usa o BlueZ do servidor, e o Docker Desktop e o OrbStack no macOS ou Windows não têm Bluetooth para dar a ele.

No servidor, o Bluetooth precisa estar ligado (`systemctl is-active bluetooth`, `bluetoothctl power on`). Depois acrescente o segundo arquivo:

```sh
docker compose -f docker-compose.yml -f docker-compose.bluetooth.yml up -d --build
```

Adicione as baterias em **Primeiros passos → Baterias XiaoXiang**: ele procura baterias por perto. O auxiliar só **lê**: não muda nenhuma configuração do BMS nem liga ou desliga as saídas. Uma bateria aceita uma conexão Bluetooth por vez, então feche o app do celular enquanto o NunSolar lê.

Sem o auxiliar, essas baterias mostram "This server has no Bluetooth helper".

## Opcional: um modelo de IA local (Ollama)

Estas funções usam um modelo de linguagem:
- o **Perguntar** da Biblioteca Offgrid;
- os **contadores das câmeras** (por exemplo, contar ovos no ninho).

Elas podem usar o Claude (coloque sua chave da Anthropic em **Configurações**) ou um modelo que roda na sua própria máquina. Para ter um modelo local, acrescente o arquivo do Ollama ao mesmo comando:

```sh
docker compose -f docker-compose.yml -f docker-compose.ollama.yml up -d --build
```

Isso acrescenta um contêiner do [Ollama](https://ollama.com), baixa o modelo na primeira vez e aponta o NunSolar para ele. **Precisa de cerca de 8 GB a mais em disco:** a imagem do Ollama tem vários GB (traz as bibliotecas de placa de vídeo), mais o modelo.

O modelo padrão é o `qwen2.5vl:3b`, um modelo pequeno que também lê imagens (cerca de 3 GB para baixar, uma vez só). Para escolher outro:

```sh
OLLAMA_MODEL=qwen2.5:7b docker compose -f docker-compose.yml -f docker-compose.ollama.yml up -d
```

- **Velocidade:** modelos pequenos rodam bem na CPU, só que devagar: uma contagem de câmera pode levar cerca de um minuto. Com uma placa de vídeo NVIDIA, descomente o bloco `deploy` em `docker-compose.ollama.yml`.
- **Configurações valem mais:** os valores salvos na página de Configurações (`ollama_url`, `ollama_model`, …) têm prioridade sobre as variáveis de ambiente.
- **Já tem o Ollama em outra máquina?** Não use este arquivo: coloque o endereço dele em **Configurações → Assistant & Library LLM** (por exemplo `http://meu-servidor:11434`).

Dá para combinar os arquivos opcionais: `-f docker-compose.yml -f docker-compose.bluetooth.yml -f docker-compose.ollama.yml`.

## Configuração

Todo valor tem um padrão. Com Docker, defina-os no terminal antes do `docker compose up`, ou num arquivo `.env` ao lado do `docker-compose.yml`. Sem Docker, use variáveis de ambiente ou um arquivo `nunsolar.toml` (copie o `nunsolar.example.toml`; aponte para ele com `NUNSOLAR_CONFIG`). Variáveis de ambiente valem mais que o arquivo.

Senhas dos aparelhos, alertas e afins são configurados no próprio app (**Primeiros passos**, **Aparelhos**, **Configurações**) e ficam no banco.

| Variável | Padrão | O que é |
|---|---|---|
| `NUNSOLAR_PORT` | `3001` | Só no Docker: a porta em que o app é publicado |
| `NUNDB_PORT` | `3012` | Só no Docker: a porta em que o NunDB é publicado |
| `PORT` | `3001` | Porta HTTP dentro do contêiner / sem Docker |
| `DB_PATH` | `data/nunsolar.db` | Banco SQLite. Deixe num disco local: num compartilhamento de rede (SMB/NFS) toda consulta fica lenta |
| `TIMEZONE` | `America/Sao_Paulo` | Fuso horário das regras e gráficos |
| `NUNDB_URL` | `ws://127.0.0.1:3012` | NunDB, como o servidor o alcança |
| `NUNDB_PUBLIC_URL` | igual a `NUNDB_URL` | NunDB, como o navegador o alcança |
| `NUNDB_ADMIN_USER` / `NUNDB_ADMIN_PASSWORD` | `nun` / `nun-pwd` | Login de administrador do NunDB (usado ao iniciar para criar o banco e os usuários). **Troque estes.** |
| `NUNSOLAR_DEMO` | desligado | `1` = o servidor inteiro é uma casa simulada |
| `NUNSOLAR_DEMO_SEED` | vazio | `full` = a casa simulada já começa com todos os aparelhos |
| `NUNSOLAR_READ_ONLY` | desligado | `1` = só para olhar: não lê os aparelhos, não roda regras, não aceita comandos (para explorar uma cópia do banco de uma casa real) |
| `GO2RTC_URL` | `http://127.0.0.1:1984` | API do go2rtc (vídeo das câmeras) |
| `JBD_BRIDGE_URL` | `http://127.0.0.1:8477` | O auxiliar de Bluetooth; vazio = nenhum |
| `OLLAMA_URL` / `OLLAMA_MODEL` | `http://localhost:11434` / `qwen2.5vl:3b` | Modelo de IA local |
| `LLM_PROVIDER` | `claude` | `ollama` = a Biblioteca e os contadores usam o modelo local |
| `ANTHROPIC_API_KEY` | | Claude, para a Biblioteca e os contadores |

## Aparelhos suportados

- **Solar e armazenamento:** inversores Felicity Solar (Modbus/Solarman local ou nuvem FSolar), estações de energia EcoFlow (chaves da API de desenvolvedor da EcoFlow), controladores de carga SRNE (nuvem SRNE), BMS XiaoXiang/JBD por Bluetooth.
- **Casa:** tomadas e sensores inteligentes Tuya (local ou nuvem), ar-condicionado TCL (nuvem TCL Home).
- **Câmeras:** Intelbras / qualquer câmera ONVIF (via go2rtc), câmeras Google Nest.
- **Mais:** impressoras 3D Bambu Lab (rede local), carros BYD (por uma ponte no celular).

Cada um é adicionado em **Primeiros passos**, que pede o que aquela marca precisa e explica onde achar.

## Como os coletores funcionam

Cada aparelho ganha o seu **coletor**: uma pequena tarefa em segundo plano que lê aquele aparelho e transforma o que ele informa num lote de leituras. Alguns coletores consultam em intervalos, outros mantêm uma conexão aberta e recebem avisos; os dois mandam os lotes do mesmo jeito.

```text
  Seus aparelhos e nuvens
  (inversor, EcoFlow, SRNE, Tuya, BMS, câmeras…)
        │  consulta em intervalos (HTTP, Modbus, protocolos de rede local)
        │  ou recebe avisos (MQTT, eventos ONVIF, Pub/Sub)
        ▼
 ┌──────────────────────────────┐   uma tarefa por aparelho; se falhar, é
 │  Coletor  (um por aparelho)  │   reiniciada com espera crescente (30 s → 10 min),
 │  crates/collectors/<marca>   │   e o status mostra o motivo (Primeiros passos,
 └──────────────┬───────────────┘   /api/system/status)
                │ ReadingBatch { deviceId, timestamp,
                │                readings: [ {metricName, value, unit} ] }
                ▼
 ┌──────────────────────────────┐
 │  Entrada (App::on_reading)   │
 │  1. confere o lote           │
 │  2. guarda ─────────────────────────►  SQLite  (histórico, gráficos, regras)
 │  3. publica ────────────────────────►  NunDB   chave  nunsolar.readings.<deviceId>
 │  4. marca "visto por último" │                     │
 │  5. leituras derivadas       │                     │ acompanhada com um
 │     (ex.: estimativa do      │                     │ usuário só de leitura
 │      banco de baterias) → 1  │                     ▼
 └──────────────────────────────┘          Navegador (Elm): as páginas mudam ao vivo
                                            (+ uma consulta a cada 30 s, por garantia)

 ┌──────────────────────────────┐
 │  Motor de regras (a cada 5 s)│   lê os valores mais recentes do SQLite,
 │  QUANDO … FAÇA …             │   decide quais regras disparam (intervalos,
 └──────────────┬───────────────┘   conflitos) e executa as ações
                │
                ├──► comando ──► conector ──► seu aparelho (ex.: ligar uma tomada)
                ├──► Telegram / webhook
                └──► evento ──► SQLite + NunDB  nunsolar.events.last ──► página Eventos

 Os botões do painel fazem o mesmo caminho: navegador → /api/devices/<id>/command → conector → aparelho.
```

- **Ao adicionar um aparelho** (Primeiros passos ou Aparelhos) o coletor dele começa na hora. Editar ou apagar o aparelho reinicia ou para o coletor.
- **Modo demonstração:** todo coletor é simulado e lê da casa simulada, então nada real é contactado.
- **Modo só leitura** (`NUNSOLAR_READ_ONLY=1`): nenhum coletor, regra ou comando roda.
- **Novas marcas:** uma marca nova é um crate em `backend/crates/collectors/`, ligado em `backend/crates/server/src/connectors.rs`.

## Problemas comuns

- **Um aparelho não mostra dados:** abra **Primeiros passos**; cada marca mostra o status do coletor e o último erro. `docker compose logs -f nunsolar` mostra o mesmo com mais detalhes.
- **As páginas abrem mas nada se mexe ao vivo:** o navegador não alcança o NunDB. Confira o `NUNDB_PUBLIC_URL` e se a porta dele está aberta (veja "Abrindo o NunSolar de outro computador").
- **A compilação para com "no space left on device":** libere espaço em disco (`docker system prune` apaga imagens antigas e o cache de compilação) e compile de novo.
- **Câmeras sem vídeo:** confira se o `docker compose ps` mostra o `go2rtc` e se a máquina do Docker alcança a câmera (`ping <ip-da-câmera>`). No macOS, veja a permissão de **Rede Local** acima.

## Desenvolvimento

Você precisa de Rust (estável), Node.js 20+ e do NunDB.

```sh
# NunDB (ou: cargo install nun-db, depois: NUN_USER=nun NUN_PWD=nun-pwd nun-db start)
docker run -d -p 3012:3012 -e NUN_USER=nun -e NUN_PWD=nun-pwd mateusfreira/nun-db

# Frontend
cd frontend && npm install --ignore-scripts && npm run build && cd ..

# Backend, como uma casa simulada
cd backend
NUNSOLAR_DEMO=1 NUNSOLAR_DEMO_SEED=full NUNSOLAR_FRONTEND_DIR=../frontend/dist DB_PATH=../data/demo.db cargo run
```

Abra <http://localhost:3001>. Para ter vídeo das câmeras no desenvolvimento, rode o go2rtc também (`docker run -d --network host alexxit/go2rtc:1.9.15` no Linux, ou o [executável](https://github.com/AlexxIT/go2rtc/releases)).

### Organização
- `frontend/src/Main.elm`: a casca do app.
- `frontend/src/Pages/*`: um módulo por página.
- `frontend/js/`: a ponte com o navegador (NunDB, players de vídeo).
- `backend/crates/server`: a API HTTP, o gerenciador de coletores e a demonstração.
- `backend/crates/collectors/*`: um crate por conector de aparelho (o `jbd` também tem o auxiliar de Bluetooth, `jbd-bridge`).
- `backend/crates/{core,store,live,rules,demo}`: tipos compartilhados, SQLite, atualização ao vivo pelo NunDB, motor de regras e a casa simulada.

### Testes

```sh
cd backend && cargo test --workspace     # Rust (o teste de integração com o NunDB precisa do `nun-db` no PATH)
cd frontend && npx elm-test              # Elm
```

## Agradecimentos

Pessoas que melhoraram o NunSolar com suas sugestões:
- **carlossimoescampos1**: perguntou o que significam "100% fora da rede" e os 3 dias de bateria no planejador off-grid, que agora explica os dois.

## Licença

MIT
