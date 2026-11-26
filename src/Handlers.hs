{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes       #-}
{-# LANGUAGE TemplateHaskell   #-}

module Handlers where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (getCurrentTime)
import Database.Persist
import Text.Read (readMaybe)
import Yesod

import Foundation
import Models
import PokeApi

-- ==========================================
-- DASHBOARD INICIAL
-- ==========================================
getHomeR :: Handler Html
getHomeR = do
    qtdTreinadores <- runDB $ count ([] :: [Filter Treinador])
    qtdEspecies    <- runDB $ count ([] :: [Filter EspecieCache])
    qtdProjetos    <- runDB $ count ([] :: [Filter ProjetoBreeding])
    qtdSessoes     <- runDB $ count ([] :: [Filter SessaoFarm])
    defaultLayout $ do
        setTitle "Painel Geral"
        [whamlet|
            <h1>PokeMMO Companion (Yesod + SQLite + PokéAPI)
            <p>Ferramenta de apoio para planejar árvores de <strong>Breeding (2x31 a 5x31)</strong>, controlar custos com Power Items/Everstone e registrar <strong>Gym Reruns e Farms de XP</strong>.
            <table>
                <thead>
                    <tr>
                        <th>Módulo
                        <th>Registros no Banco
                        <th>Ação
                <tbody>
                    <tr>
                        <td>Treinadores
                        <td>#{qtdTreinadores}
                        <td><a href=@{TreinadoresR}>Gerenciar Treinadores
                    <tr>
                        <td>Espécies em Cache (PokéAPI)
                        <td>#{qtdEspecies}
                        <td><a href=@{EspeciesR}>Consultar PokéAPI
                    <tr>
                        <td>Projetos de Breeding
                        <td>#{qtdProjetos}
                        <td><a href=@{BreedingR}>Planejar Cruzamentos
                    <tr>
                        <td>Sessões de Rerun / Farm XP
                        <td>#{qtdSessoes}
                        <td><a href=@{SessoesR}>Registrar Farm
        |]

-- ==========================================
-- 1. CRUD TREINADORES (CREATE, READ, UPDATE, DELETE)
-- ==========================================
getTreinadoresR :: Handler Html
getTreinadoresR = do
    treinadores <- runDB $ selectList [] [Asc TreinadorNome]
    defaultLayout $ do
        setTitle "Treinadores"
        [whamlet|
            <h1>Treinadores PokeMMO
            <form method=post action=@{TreinadoresR} .form-grid>
                <input type=text name=nome placeholder="Nick no jogo" required>
                <select name=regiaoPrincipal required>
                    <option value="Unova">Unova
                    <option value="Sinnoh">Sinnoh
                    <option value="Hoenn">Hoenn
                    <option value="Kanto">Kanto
                    <option value="Johto">Johto
                <input type=number name=saldoPokeyen placeholder="Saldo inicial ($ Pokeyen)" required>
                <button type=submit>Cadastrar Treinador

            <table>
                <thead>
                    <tr>
                        <th>Nick
                        <th>Região Principal
                        <th>Saldo Atual ($)
                        <th>Status
                        <th>Ações
                <tbody>
                    $forall Entity tid t <- treinadores
                        <tr>
                            <td><strong>#{treinadorNome t}</strong>
                            <td>#{treinadorRegiaoPrincipal t}
                            <td>$ #{treinadorSaldoPokeyen t}
                            <td>#{if treinadorAtivo t then ("Ativo" :: Text) else "Inativo"}
                            <td>
                                <a href=@{TreinadorEditR tid}>Editar
                                |
                                <form method=post action=@{TreinadorDeleteR tid} style="display:inline;">
                                    <button type=submit .danger>Excluir
        |]

postTreinadoresR :: Handler Html
postTreinadoresR = do
    nome <- T.strip <$> runInputPost (ireq textField "nome")
    regiao <- T.strip <$> runInputPost (ireq textField "regiaoPrincipal")
    saldoTxt <- runInputPost (ireq textField "saldoPokeyen")
    case readMaybe (T.unpack saldoTxt) :: Maybe Int of
        Nothing -> setMessage "Erro: Saldo inválido."
        Just saldo | saldo < 0 -> setMessage "Erro: Saldo inicial não pode ser negativo."
        Just saldo -> do
            mExiste <- runDB $ getBy (UniqueTreinadorNome nome)
            case mExiste of
                Just _ -> setMessage "Erro: Já existe um treinador com este nick."
                Nothing -> do
                    _ <- runDB $ insert $ Treinador nome regiao saldo True
                    setMessage "Treinador cadastrado com sucesso!"
    redirect TreinadoresR

getTreinadorEditR :: TreinadorId -> Handler Html
getTreinadorEditR tid = do
    t <- runDB $ get404 tid
    defaultLayout $ do
        setTitle "Editar Treinador"
        [whamlet|
            <h1>Editar Treinador: #{treinadorNome t}
            <form method=post action=@{TreinadorEditR tid} .form-grid>
                <input type=text name=nome value=#{treinadorNome t} required>
                <input type=text name=regiaoPrincipal value=#{treinadorRegiaoPrincipal t} required>
                <input type=number name=saldoPokeyen value=#{treinadorSaldoPokeyen t} required>
                <select name=ativo>
                    <option value="true" :treinadorAtivo t:selected>Ativo
                    <option value="false" :not (treinadorAtivo t):selected>Inativo
                <button type=submit>Salvar Alterações
            <p><a href=@{TreinadoresR}>Voltar
        |]

postTreinadorEditR :: TreinadorId -> Handler Html
postTreinadorEditR tid = do
    _ <- runDB $ get404 tid
    nome <- T.strip <$> runInputPost (ireq textField "nome")
    regiao <- T.strip <$> runInputPost (ireq textField "regiaoPrincipal")
    saldoTxt <- runInputPost (ireq textField "saldoPokeyen")
    ativoTxt <- runInputPost (ireq textField "ativo")
    case readMaybe (T.unpack saldoTxt) :: Maybe Int of
        Nothing -> setMessage "Erro: Saldo inválido."
        Just saldo -> do
            runDB $ update tid
                [ TreinadorNome =. nome
                , TreinadorRegiaoPrincipal =. regiao
                , TreinadorSaldoPokeyen =. saldo
                , TreinadorAtivo =. (ativoTxt == "true")
                ]
            setMessage "Dados do treinador atualizados!"
    redirect TreinadoresR

postTreinadorDeleteR :: TreinadorId -> Handler Html
postTreinadorDeleteR tid = do
    vinculos <- runDB $ count [ProjetoBreedingTreinadorId ==. tid]
    if vinculos > 0
        then setMessage "Não é possível excluir: treinador possui projetos de breeding ativos."
        else do
            runDB $ delete tid
            setMessage "Treinador removido."
    redirect TreinadoresR

-- ==========================================
-- 2. ESPÉCIES & CONSUMO DA POKÉAPI (EGG GROUPS)
-- ==========================================
getEspeciesR :: Handler Html
getEspeciesR = do
    especies <- runDB $ selectList [] [Asc EspecieCacheNumeroPokedex]
    defaultLayout $ do
        setTitle "Espécies (PokéAPI)"
        [whamlet|
            <h1>Consulta de Espécies e Egg Groups (API Externa: PokéAPI)
            <p>Digite o nome do Pokémon em inglês (ex: <strong>garchomp</strong>, <strong>starmie</strong>, <strong>conkeldurr</strong>, <strong>scizor</strong>) para importar Tipos, Sprite e <strong>Grupos de Ovo (Egg Groups)</strong> para o breeding.
            <form method=post action=@{EspeciesR} .form-grid>
                <input type=text name=nomePokemon placeholder="Nome do Pokémon (ex: garchomp)" required>
                <button type=submit>Buscar na PokéAPI e Salvar

            <table>
                <thead>
                    <tr>
                        <th>Sprite
                        <th>#Dex
                        <th>Espécie
                        <th>Tipos
                        <th>Egg Groups (Compatibilidade Breeding)
                <tbody>
                    $forall Entity _ e <- especies
                        <tr>
                            <td>
                                $maybe url <- especieCacheSpriteUrl e
                                    <img src=#{url} alt=#{especieCacheNome e} width=56 height=56>
                            <td>##{especieCacheNumeroPokedex e}
                            <td><strong>#{T.toTitle (especieCacheNome e)}</strong>
                            <td>
                                <span .badge>#{especieCacheTipo1 e}
                                $maybe t2 <- especieCacheTipo2 e
                                    <span .badge>#{t2}
                            <td>
                                <span .badge>#{especieCacheGrupoOvo1 e}
                                $maybe g2 <- especieCacheGrupoOvo2 e
                                    <span .badge>#{g2}
        |]

postEspeciesR :: Handler Html
postEspeciesR = do
    nome <- T.toLower . T.strip <$> runInputPost (ireq textField "nomePokemon")
    mExistente <- runDB $ getBy (UniqueEspecieNome nome)
    case mExistente of
        Just _ -> setMessage "Esta espécie já está salva no cache local!"
        Nothing -> do
            res <- liftIO $ buscarDadosPokemon nome
            case res of
                Left err -> setMessage $ toHtml err
                Right d -> do
                    _ <- runDB $ insert $ EspecieCache
                        (apiNumeroPokedex d)
                        (apiNome d)
                        (apiTipo1 d)
                        (apiTipo2 d)
                        (apiGrupoOvo1 d)
                        (apiGrupoOvo2 d)
                        (apiSpriteUrl d)
                    setMessage $ toHtml ("Espécie '" <> apiNome d <> "' importada com sucesso da PokéAPI (Egg Group: " <> apiGrupoOvo1 d <> ")!")
    redirect EspeciesR

-- ==========================================
-- 3. PLANEJADOR DE BREEDING + ETAPAS (CRUD)
-- ==========================================
getBreedingR :: Handler Html
getBreedingR = do
    treinadores <- runDB $ selectList [] [Asc TreinadorNome]
    especies <- runDB $ selectList [] [Asc EspecieCacheNome]
    projetos <- runDB $ selectList [] [Desc ProjetoBreedingId]
    defaultLayout $ do
        setTitle "Planejador de Breeding"
        [whamlet|
            <h1>Projetos de Breeding (2x31 a 5x31 / 6x31)
            <form method=post action=@{BreedingR} .form-grid>
                <select name=treinadorId required>
                    <option value="">Treinador...
                    $forall Entity tid t <- treinadores
                        <option value=#{fromSqlKey tid}>#{treinadorNome t}
                <select name=especieId required>
                    <option value="">Espécie (importada da PokéAPI)...
                    $forall Entity eid e <- especies
                        <option value=#{fromSqlKey eid}>#{T.toTitle (especieCacheNome e)} (#{especieCacheGrupoOvo1 e})
                <input type=text name=naturezaAlvo placeholder="Natureza (ex: Jolly / Timid)" required>
                <input type=text name=ivsAlvo placeholder="IVs Alvo (ex: 31/31/31/x/31/31)" required>
                <input type=number name=orcamentoEstimado placeholder="Orçamento ($ Pokeyen)" required>
                <button type=submit>Criar Projeto de Breeding

            <table>
                <thead>
                    <tr>
                        <th>ID
                        <th>Natureza
                        <th>IVs Alvo
                        <th>Orçamento ($)
                        <th>Gasto Atual ($)
                        <th>Status
                        <th>Ações
                <tbody>
                    $forall Entity pid p <- projetos
                        <tr>
                            <td>##{fromSqlKey pid}
                            <td>#{projetoBreedingNaturezaAlvo p}
                            <td><strong>#{projetoBreedingIvsAlvo p}</strong>
                            <td>$ #{projetoBreedingOrcamentoEstimado p}
                            <td>$ #{projetoBreedingCustoAtual p}
                            <td>#{projetoBreedingStatus p}
                            <td>
                                <a href=@{BreedingDetalheR pid}>Árvore / Etapas
                                |
                                <form method=post action=@{BreedingDeleteR pid} style="display:inline;">
                                    <button type=submit .danger>Excluir
        |]

postBreedingR :: Handler Html
postBreedingR = do
    tidRaw <- runInputPost (ireq intField "treinadorId")
    eidRaw <- runInputPost (ireq intField "especieId")
    nat <- T.strip <$> runInputPost (ireq textField "naturezaAlvo")
    ivs <- T.strip <$> runInputPost (ireq textField "ivsAlvo")
    orcTxt <- runInputPost (ireq textField "orcamentoEstimado")
    let tid = toSqlKey (fromIntegral tidRaw) :: TreinadorId
    let eid = toSqlKey (fromIntegral eidRaw) :: EspecieCacheId
    case readMaybe (T.unpack orcTxt) :: Maybe Int of
        Nothing -> setMessage "Erro: Orçamento inválido."
        Just orc | orc <= 0 -> setMessage "Erro: Orçamento deve ser positivo."
        Just orc -> do
            _ <- runDB $ insert $ ProjetoBreeding tid eid nat ivs orc 0 "Em Planejamento"
            setMessage "Projeto de Breeding criado! Adicione os cruzamentos da árvore."
    redirect BreedingR

getBreedingDetalheR :: ProjetoBreedingId -> Handler Html
getBreedingDetalheR pid = do
    proj <- runDB $ get404 pid
    especie <- runDB $ get404 (projetoBreedingEspecieId proj)
    etapas <- runDB $ selectList [EtapaBreedingProjetoId ==. pid] [Asc EtapaBreedingId]
    defaultLayout $ do
        setTitle "Árvore de Breeding"
        [whamlet|
            <h1>Breeding: #{T.toTitle (especieCacheNome especie)} (#{projetoBreedingIvsAlvo proj})
            <p>
                <strong>Egg Groups (PokéAPI):</strong> #{especieCacheGrupoOvo1 especie}
                $maybe g2 <- especieCacheGrupoOvo2 especie
                    / #{g2}
                | <strong>Natureza:</strong> #{projetoBreedingNaturezaAlvo proj}
                | <strong>Gasto:</strong> $ #{projetoBreedingCustoAtual proj} / $ #{projetoBreedingOrcamentoEstimado proj}

            <h3>Adicionar Cruzamento (Etapa da Árvore)
            <form method=post action=@{BreedingDetalheR pid} .form-grid>
                <input type=text name=geracao placeholder="Etapa (ex: 1x31 + 1x31 -> 2x31)" required>
                <input type=text name=paiDescricao placeholder="Pai (ex: Gible 31 Atk)" required>
                <input type=text name=maeDescricao placeholder="Mãe (ex: Gible 31 Spe)" required>
                <input type=text name=itemUsado placeholder="Itens (ex: Power Bracer + Power Anklet)" required>
                <input type=number name=custoPokeyen placeholder="Custo Itens + Sexo ($)" required>
                <button type=submit>Adicionar Cruzamento

            <table>
                <thead>
                    <tr>
                        <th>Etapa
                        <th>Pai
                        <th>Mãe
                        <th>Itens Usados
                        <th>Custo ($)
                        <th>Status
                <tbody>
                    $forall Entity etId et <- etapas
                        <tr>
                            <td>#{etapaBreedingGeracao et}
                            <td>#{etapaBreedingPaiDescricao et}
                            <td>#{etapaBreedingMaeDescricao et}
                            <td>#{etapaBreedingItemUsado et}
                            <td>$ #{etapaBreedingCustoPokeyen et}
                            <td>
                                $if etapaBreedingConcluida et
                                    <span .badge>Cruzamento Concluído
                                $else
                                    <form method=post action=@{EtapaConcluirR etId}>
                                        <button type=submit .success>Concluir & Debitar Saldo
            <p><a href=@{BreedingR}>Voltar aos Projetos
        |]

postBreedingDetalheR :: ProjetoBreedingId -> Handler Html
postBreedingDetalheR pid = do
    _ <- runDB $ get404 pid
    ger <- T.strip <$> runInputPost (ireq textField "geracao")
    pai <- T.strip <$> runInputPost (ireq textField "paiDescricao")
    mae <- T.strip <$> runInputPost (ireq textField "maeDescricao")
    item <- T.strip <$> runInputPost (ireq textField "itemUsado")
    custoTxt <- runInputPost (ireq textField "custoPokeyen")
    case readMaybe (T.unpack custoTxt) :: Maybe Int of
        Nothing -> setMessage "Erro: Custo inválido."
        Just custo | custo < 0 -> setMessage "Erro: Custo não pode ser negativo."
        Just custo -> do
            runDB $ do
                _ <- insert $ EtapaBreeding pid ger pai mae item custo False
                update pid [ProjetoBreedingCustoAtual +=. custo, ProjetoBreedingStatus =. "Em Andamento"]
            setMessage "Cruzamento adicionado e custo somado ao projeto!"
    redirect (BreedingDetalheR pid)

postEtapaConcluirR :: EtapaBreedingId -> Handler Html
postEtapaConcluirR etId = do
    et <- runDB $ get404 etId
    let pid = etapaBreedingProjetoId et
    proj <- runDB $ get404 pid
    if etapaBreedingConcluida et
        then setMessage "Esta etapa já foi concluída."
        else do
            runDB $ do
                update etId [EtapaBreedingConcluida =. True]
                update (projetoBreedingTreinadorId proj) [TreinadorSaldoPokeyen -=. etapaBreedingCustoPokeyen et]
            setMessage "Cruzamento concluído e valor debitado do saldo do treinador!"
    redirect (BreedingDetalheR pid)

postBreedingDeleteR :: ProjetoBreedingId -> Handler Html
postBreedingDeleteR pid = do
    runDB $ do
        deleteWhere [EtapaBreedingProjetoId ==. pid]
        delete pid
    setMessage "Projeto de breeding excluído."
    redirect BreedingR

-- ==========================================
-- 4. ROTAS DE FARM, EQUIPES RERUN E SESSÕES
-- ==========================================
getRotasR :: Handler Html
getRotasR = do
    rotas <- runDB $ selectList [] [Asc RotaFarmNome]
    defaultLayout $ do
        setTitle "Rotas de Farm e Reruns"
        [whamlet|
            <h1>Rotas de Gym Rerun, Trainer Rerun e Farm de XP
            <form method=post action=@{RotasR} .form-grid>
                <input type=text name=nome placeholder="Nome (ex: Gym Rerun Unova + Sinnoh)" required>
                <input type=text name=regiao placeholder="Região (ex: Multi-Região / Unova)" required>
                <select name=tipoFarm required>
                    <option value="Gym Rerun (Pokeyen)">Gym Rerun (Pokeyen)
                    <option value="Trainer Rerun">Trainer Rerun
                    <option value="Horda 5x (Farm XP)">Horda 5x (Farm XP)
                    <option value="Pay Day / Pickup">Pay Day / Pickup
                <input type=number name=duracaoMinutos placeholder="Duração (min)" required>
                <input type=number name=recompensaMediaPokeyen placeholder="Lucro Médio ($)" required>
                <input type=number name=xpEstimado placeholder="XP Estimado" required>
                <button type=submit>Cadastrar Rota

            <table>
                <thead>
                    <tr>
                        <th>Rota
                        <th>Região
                        <th>Tipo
                        <th>Duração
                        <th>Lucro Médio ($)
                        <th>XP Estimado
                <tbody>
                    $forall Entity _ r <- rotas
                        <tr>
                            <td><strong>#{rotaFarmNome r}</strong>
                            <td>#{rotaFarmRegiao r}
                            <td>#{rotaFarmTipoFarm r}
                            <td>#{rotaFarmDuracaoMinutos r} min
                            <td>$ #{rotaFarmRecompensaMediaPokeyen r}
                            <td>#{rotaFarmXpEstimado r} XP
        |]

postRotasR :: Handler Html
postRotasR = do
    nome <- T.strip <$> runInputPost (ireq textField "nome")
    reg <- T.strip <$> runInputPost (ireq textField "regiao")
    tipo <- T.strip <$> runInputPost (ireq textField "tipoFarm")
    durTxt <- runInputPost (ireq textField "duracaoMinutos")
    lucroTxt <- runInputPost (ireq textField "recompensaMediaPokeyen")
    xpTxt <- runInputPost (ireq textField "xpEstimado")
    case (readMaybe (T.unpack durTxt), readMaybe (T.unpack lucroTxt), readMaybe (T.unpack xpTxt)) of
        (Just dur, Just lucro, Just xp) | dur > 0 && lucro >= 0 && xp >= 0 -> do
            _ <- runDB $ insert $ RotaFarm nome reg tipo dur lucro xp
            setMessage "Rota de farm cadastrada!"
        _ -> setMessage "Erro: Verifique os valores numéricos de duração, lucro e XP."
    redirect RotasR

getEquipesR :: Handler Html
getEquipesR = do
    treinadores <- runDB $ selectList [] [Asc TreinadorNome]
    equipes <- runDB $ selectList [] [Asc EquipeRerunNomeEquipe]
    defaultLayout $ do
        setTitle "Equipes de Rerun"
        [whamlet|
            <h1>Equipes de Rerun & Farm
            <form method=post action=@{EquipesR} .form-grid>
                <select name=treinadorId required>
                    <option value="">Treinador...
                    $forall Entity tid t <- treinadores
                        <option value=#{fromSqlKey tid}>#{treinadorNome t}
                <input type=text name=nomeEquipe placeholder="Nome (ex: Double Typhlosion)" required>
                <input type=text name=pokemonPrincipal placeholder="Lead (ex: Typhlosion + Torkoal)" required>
                <input type=text name=itemSegurado placeholder="Item (ex: Choice Specs / Amulet Coin)" required>
                <input type=text name=observacoes placeholder="Estratégia (ex: Eruption Spam)" required>
                <button type=submit>Cadastrar Equipe

            <table>
                <thead>
                    <tr>
                        <th>Equipe
                        <th>Lead Principal
                        <th>Item Segurado
                        <th>Estratégia
                <tbody>
                    $forall Entity _ eq <- equipes
                        <tr>
                            <td><strong>#{equipeRerunNomeEquipe eq}</strong>
                            <td>#{equipeRerunPokemonPrincipal eq}
                            <td>#{equipeRerunItemSegurado eq}
                            <td>#{equipeRerunObservacoes eq}
        |]

postEquipesR :: Handler Html
postEquipesR = do
    tidRaw <- runInputPost (ireq intField "treinadorId")
    nome <- T.strip <$> runInputPost (ireq textField "nomeEquipe")
    poke <- T.strip <$> runInputPost (ireq textField "pokemonPrincipal")
    item <- T.strip <$> runInputPost (ireq textField "itemSegurado")
    obs <- T.strip <$> runInputPost (ireq textField "observacoes")
    let tid = toSqlKey (fromIntegral tidRaw) :: TreinadorId
    _ <- runDB $ insert $ EquipeRerun tid nome poke item obs
    setMessage "Equipe de rerun salva!"
    redirect EquipesR

getSessoesR :: Handler Html
getSessoesR = do
    treinadores <- runDB $ selectList [] [Asc TreinadorNome]
    rotas <- runDB $ selectList [] [Asc RotaFarmNome]
    equipes <- runDB $ selectList [] [Asc EquipeRerunNomeEquipe]
    sessoes <- runDB $ selectList [] [Desc SessaoFarmId]
    defaultLayout $ do
        setTitle "Sessões de Farm"
        [whamlet|
            <h1>Registro de Sessões de Farm (Atualiza Saldo do Treinador)
            <form method=post action=@{SessoesR} .form-grid>
                <select name=treinadorId required>
                    <option value="">Treinador...
                    $forall Entity tid t <- treinadores
                        <option value=#{fromSqlKey tid}>#{treinadorNome t} ($ #{treinadorSaldoPokeyen t})
                <select name=rotaId required>
                    <option value="">Rota Executada...
                    $forall Entity rid r <- rotas
                        <option value=#{fromSqlKey rid}>#{rotaFarmNome r}
                <select name=equipeId required>
                    <option value="">Equipe Utilizada...
                    $forall Entity eqId eq <- equipes
                        <option value=#{fromSqlKey eqId}>#{equipeRerunNomeEquipe eq}
                <input type=number name=pokeyenObtido placeholder="Pokeyen Obtido ($)" required>
                <input type=number name=xpObtido placeholder="XP Ganho" required>
                <select name=amuletCoinAtivo>
                    <option value="true">Com Amulet Coin / Riches Charm
                    <option value="false">Sem Bônus de Dinheiro
                <button type=submit>Registrar Sessão

            <table>
                <thead>
                    <tr>
                        <th>ID
                        <th>Pokeyen Obtido ($)
                        <th>XP Ganho
                        <th>Amulet Coin?
                        <th>Data (UTC)
                        <th>Ações
                <tbody>
                    $forall Entity sid s <- sessoes
                        <tr>
                            <td>##{fromSqlKey sid}
                            <td>+ $ #{sessaoFarmPokeyenObtido s}
                            <td>+ #{sessaoFarmXpObtido s} XP
                            <td>#{if sessaoFarmAmuletCoinAtivo s then ("Sim" :: Text) else "Não"}
                            <td>#{show (sessaoFarmDataExecucao s)}
                            <td>
                                <form method=post action=@{SessaoDeleteR sid}>
                                    <button type=submit .danger>Excluir
        |]

postSessoesR :: Handler Html
postSessoesR = do
    tidRaw <- runInputPost (ireq intField "treinadorId")
    ridRaw <- runInputPost (ireq intField "rotaId")
    eqIdRaw <- runInputPost (ireq intField "equipeId")
    pokeTxt <- runInputPost (ireq textField "pokeyenObtido")
    xpTxt <- runInputPost (ireq textField "xpObtido")
    amuletTxt <- runInputPost (ireq textField "amuletCoinAtivo")
    let tid = toSqlKey (fromIntegral tidRaw) :: TreinadorId
    let rid = toSqlKey (fromIntegral ridRaw) :: RotaFarmId
    let eqId = toSqlKey (fromIntegral eqIdRaw) :: EquipeRerunId
    case (readMaybe (T.unpack pokeTxt), readMaybe (T.unpack xpTxt)) of
        (Just poke, Just xp) | poke >= 0 && xp >= 0 -> do
            now <- liftIO getCurrentTime
            runDB $ do
                _ <- insert $ SessaoFarm tid rid eqId poke xp (amuletTxt == "true") now
                update tid [TreinadorSaldoPokeyen +=. poke]
            setMessage "Sessão registrada e lucro adicionado ao saldo do treinador!"
        _ -> setMessage "Erro: Pokeyen e XP devem ser valores válidos."
    redirect SessoesR

postSessaoDeleteR :: SessaoFarmId -> Handler Html
postSessaoDeleteR sid = do
    s <- runDB $ get404 sid
    runDB $ do
        update (sessaoFarmTreinadorId s) [TreinadorSaldoPokeyen -=. sessaoFarmPokeyenObtido s]
        delete sid
    setMessage "Sessão excluída e valor estornado do saldo."
    redirect SessoesR