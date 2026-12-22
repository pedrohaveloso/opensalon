# OpenSalon

Um sistema de agendamento para salões de beleza, feito em Haskell/IHP, com o banco PostgreSQL.

Uma instalação do sistema pode atender um salão, com configurações customizáveis para tema de cores, nome, imagens, serviços etc. O sistema conta com clientes, usuários que agendam serviços; profissionais, que são os trabalhadores do salão e que podem ver suas próprias agendas; e um administrador, que é o dono do salão e pode gerenciar as demais configurações.

## Imagens do sistema:

Área do cliente:

![Página inicial do site](docs/images/home.jpg)

![Tela de agendamento com serviços](docs/images/booking.jpg)

Admin:

![Painel inicial](docs/images/dashboard.jpg)

![Faturamento por dia](docs/images/performance.jpg)

Profissional:

![Agenda da semana](docs/images/schedule.jpg)

## Servidor rodando

O projeto está rodando com ambiente de demonstração no servidor https://74-50-95-117.sslip.io, com o servidor de e-mail em https://74-50-95-117.sslip.io:8025. Você pode acessar por lá com os usuários de demonstração para visualizar o sistema.

## Rodar com Docker

Para rodar usando Docker, rode o comando abaixo dentro da pasta do projeto:

```bash
docker compose up
```

O site vai abrir em http://localhost:8000, utilizando dados de demonstração. Os e-mails enviados caem na caixa local em http://localhost:8025. Três contas padrão de demonstração são criadas, com a senha `demonstracao`:

| Perfil        | E-mail                 |
| ------------- | ---------------------- |
| Administrador | `leila@opensalon.test` |
| Profissional  | `caio@opensalon.test`  |
| Cliente       | `bruna@opensalon.test` |

## Desenvolvimento

Para desenvolver, usei Nix com flakes e direnv. Para usar, libere o direnv na pasta do projeto:

```bash
direnv allow
```

Depois, suba o projeto:

```bash
devenv up
```

Em outro terminal, crie o banco e as tabelas e carregue os dados de demonstração (se quiser):

```bash
make db
run-script Application/Script/LoadDemoData.hs
```

Caso não queira usar os de demonstração, você precisará criar um administrador, já que o banco virá zerado, para isso, rode o comando:

```bash
ADMIN_EMAIL=email@email.com ADMIN_PASSWORD='senha' run-script Application/Script/CreateDefaultAdmin.hs
```

### Arquitetura

- `Application/`: regras de negócio, schema, migrações e comandos.
- `Web/`: rotas, controllers, telas, formulários, e-mails etc.
- `Test/`: testes unitários e de integração.

### Testes

```bash
nix flake check --impure
```
