# PokeHelper Yesod — Planejador de Breeding & Reruns Hub

## 1. Descrição do Projeto
Aplicação web monolítica desenvolvida em **Haskell** com o framework **Yesod** para auxiliar jogadores de **PokeMMO** no planejamento de árvores de **Breeding competitivo (2x31 a 5x31/6x31)** e no controle de **Gym Reruns, Trainer Reruns e Farms de XP**. O sistema calcula custos de cruzamentos (Power Items/Everstone), registra sessões de farm e atualiza automaticamente o saldo em Pokeyen do treinador.

## 2. Tecnologias Utilizadas
- **Linguagem:** Haskell (GHC)
- **Framework Web:** Yesod (`yesod`, `yesod-core`, `yesod-form`, `yesod-persistent`)
- **Templates:** Shakespearean Templates (`Hamlet` e `Cassius`)
- **Banco de Dados:** SQLite com ORM `Persistent`
- **Consumo de API / JSON:** `http-conduit` e `aeson`
- **Build Tool:** Stack

## 3. Instruções de Execução
1. Instale o **Haskell Stack** (`stack`).
2. Clone o repositório e entre na pasta do projeto:
   ```bash
   git clone [https://github.com/CaioAlegre/PokeHelper_yesod.git](https://github.com/CaioAlegre/PokeHelper_yesod.git)
   cd PokeHelper_yesod