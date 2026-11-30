# NunSolar (código aberto)

*[Read in English](README.md)*

> [!WARNING]
> **Este projeto é "vibe coded".** A maior parte do código foi escrita com assistentes de programação por IA e não foi revisada linha por linha. Ele conversa com equipamentos de verdade: inversores, baterias, controladores de carga e tomadas inteligentes. Leia e confira o que ele faz antes de usar na sua instalação, principalmente automações que ligam ou desligam aparelhos ou mudam configurações de bateria ou carregador. O uso é por sua conta e risco (veja a [licença MIT](LICENSE)).
>
> Para instalações fora do comum ou situações críticas, você pode falar com o autor sobre uma consultoria: [Mateus Freira](https://github.com/mateusfreira). Este é um projeto pessoal, então não há garantia de horário disponível; ajudo com prazer quando der. Para bugs e dúvidas, abra uma [issue](https://github.com/mateusfreira/nun-solar-open/issues).

Um painel que roda no seu próprio servidor, para uma casa off-grid ou com energia solar:
- fluxo de energia ao vivo e as baterias;
- seus aparelhos, com regras de automação e alertas;
- câmeras;
- painéis que você manda para a TV;
- uma biblioteca de manuais dos equipamentos, para tirar dúvidas;
- uma assistente opcional, por voz ou chat.

* **Frontend:** [Elm](https://elm-lang.org) (`frontend/`), com uma pequena ponte em JavaScript.
* **Backend:** Rust (`backend/`): API HTTP (axum), banco SQLite, motor de regras e conectores dos aparelhos.
* **Atualização ao vivo:** [NunDB](https://github.com/mateusfreira/nun-db). O servidor grava cada nova leitura e cada evento no NunDB, e o navegador acompanha essas chaves com um usuário só de leitura. Toda vez que inicia, o NunSolar cria o que precisa no NunDB (banco, um usuário de escrita e um só de leitura, permissões); não há nada para configurar à mão.

## Começo rápido (Docker)

Você precisa do Docker com o Compose. Um comando sobe o NunDB e o NunSolar:

```sh
docker compose up -d --build
```

Abra <http://localhost:3001>. Uma instalação nova abre em **Getting started** (Primeiros passos). Ali você conecta seus aparelhos, ou experimenta antes uma casa simulada; a demonstração nunca mexe nos seus dados reais.

Para rodar o servidor inteiro como uma casa simulada (para demonstrar ou desenvolver):

```sh
NUNSOLAR_DEMO=1 docker compose up -d --build
```

Vai abrir o NunSolar de outro computador? O navegador se conecta direto ao NunDB, então diga onde ele está:

```sh
NUNDB_PUBLIC_URL=ws://<esta-máquina>:3012 docker compose up -d --build
```

Para parar: `docker compose down`. Seus dados ficam nos volumes do Docker `nunsolar-data` e `nundb-data`.

### Opcional: um modelo de IA local (Ollama)

Isto usa um modelo de linguagem:
- o **Perguntar** da Biblioteca Offgrid;
- os **contadores das câmeras** (por exemplo, contar ovos no ninho);
- a **assistente Freira**.

Eles podem usar o Claude (coloque sua chave da Anthropic em Configurações) ou um modelo que roda na sua própria máquina. Para ter um modelo local, acrescente o segundo arquivo ao mesmo comando:

```sh
docker compose -f docker-compose.yml -f docker-compose.ollama.yml up -d --build
```

Isso acrescenta um contêiner do [Ollama](https://ollama.com), baixa o modelo na primeira vez (alguns GB, uma vez só) e aponta o NunSolar para ele.

O modelo padrão é o `qwen2.5vl:3b`, um modelo pequeno que também lê imagens. Para escolher outro:

```sh
OLLAMA_MODEL=qwen2.5:7b docker compose -f docker-compose.yml -f docker-compose.ollama.yml up -d
```

- **Velocidade:** modelos pequenos rodam bem na CPU, só que devagar: uma contagem de câmera pode levar cerca de um minuto. Com uma placa de vídeo NVIDIA, descomente o bloco `deploy` em `docker-compose.ollama.yml`.
- **Configurações valem mais:** os valores salvos na página de Configurações (`ollama_url`, `ollama_model`, …) têm prioridade sobre as variáveis de ambiente.
- **Já tem o Ollama em outra máquina?** Não use o arquivo extra: coloque o endereço dele em Configurações → Assistente (por exemplo `http://meu-servidor:11434`).

## Configuração

Todo valor tem um padrão. Defina-os como variáveis de ambiente ou num arquivo `nunsolar.toml` (copie o `nunsolar.example.toml`; aponte para ele com `NUNSOLAR_CONFIG`). Variáveis de ambiente valem mais que o arquivo. Senhas dos aparelhos, alertas e afins são configurados no próprio app (Configurações, Aparelhos) e ficam no banco.

| Variável | Padrão | O que é |
|---|---|---|
| `PORT` | `3001` | Porta HTTP |
| `DB_PATH` | `data/nunsolar.db` | Banco SQLite. Deixe num disco local: num compartilhamento de rede (SMB/NFS) toda consulta fica lenta |
| `TIMEZONE` | `America/Sao_Paulo` | Fuso horário das regras e gráficos |
| `NUNDB_URL` | `ws://127.0.0.1:3012` | NunDB, como o servidor o alcança |
| `NUNDB_PUBLIC_URL` | igual a `NUNDB_URL` | NunDB, como o navegador o alcança |
| `NUNDB_ADMIN_USER` / `NUNDB_ADMIN_PASSWORD` | `nun` / `nun-pwd` | Login de administrador do NunDB (usado ao iniciar para criar o banco e os usuários). **Troque estes.** |
| `NUNSOLAR_DEMO` | desligado | `1` = o servidor inteiro é uma casa simulada |
| `NUNSOLAR_READ_ONLY` | desligado | `1` = só para olhar: não lê os aparelhos, não roda regras, não aceita comandos (para explorar uma cópia do banco de uma casa real) |
| `OLLAMA_URL` / `OLLAMA_MODEL` | `http://localhost:11434` / `qwen2.5vl:3b` | Modelo de IA local |
| `LLM_PROVIDER` | `claude` | `ollama` = a Biblioteca e os contadores usam o modelo local |
| `ANTHROPIC_API_KEY` | | Claude, para a Biblioteca, os contadores e a assistente |

## Aparelhos suportados

- **Solar e armazenamento:** inversores Felicity Solar (Modbus/Solarman local ou nuvem FSolar), estações de energia EcoFlow, controladores de carga SRNE, BMS XiaoXiang/JBD por Bluetooth.
- **Casa:** tomadas e sensores inteligentes Tuya (local ou nuvem), ar-condicionado TCL.
- **Câmeras:** Intelbras / qualquer câmera ONVIF (via go2rtc), câmeras Google Nest.
- **Mais:** impressoras 3D Bambu Lab, carros BYD (por uma ponte no celular), impressoras de etiqueta Bluetooth.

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

## Desenvolvimento

```sh
# NunDB (ou: cargo install nun-db, depois: NUN_USER=nun NUN_PWD=nun-pwd nun-db start)
docker run -d -p 3012:3012 -e NUN_USER=nun -e NUN_PWD=nun-pwd mateusfreira/nun-db

# Frontend
cd frontend && npm install && npm run build && cd ..

# Backend, como uma casa simulada
cd backend
NUNSOLAR_DEMO=1 NUNSOLAR_DEMO_SEED=full NUNSOLAR_FRONTEND_DIR=../frontend/dist DB_PATH=../data/demo.db cargo run
```

### Organização
- `frontend/src/Main.elm`: a casca do app.
- `frontend/src/Pages/*`: um módulo por página.
- `frontend/js/`: a ponte com o navegador (NunDB, players de vídeo, microfone).
- `backend/crates/server`: a API HTTP, o gerenciador de coletores e a demonstração.
- `backend/crates/collectors/*`: um crate por conector de aparelho.
- `backend/crates/{core,store,live,rules,demo}`: tipos compartilhados, SQLite, atualização ao vivo pelo NunDB, motor de regras e a casa simulada.

### Testes

```sh
cd backend && cargo test --workspace     # Rust (o teste de integração com o NunDB precisa do `nun-db` no PATH)
cd frontend && npx elm-test              # Elm
```

## Licença

MIT
