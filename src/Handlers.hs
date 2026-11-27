{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes       #-}
{-# LANGUAGE TemplateHaskell   #-}

module Handlers where

import Database.Persist.Sql (fromSqlKey, toSqlKey)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (getCurrentTime)
import Database.Persist
import Text.Read (readMaybe)
import Yesod
import Control.Monad (forM_, when)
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
            <h1>PokeMMO Companion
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
                        <td>Pokedex (PokéAPI)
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
                            <td>
                                $if treinadorAtivo t
                                    <span .badge .badge-ativo>Ativo
                                $else
                                    <span .badge .badge-inativo>Inativo
                                <td>
                                    <div .acoes-linha>
                                        <a href=@{TreinadorEditR tid}>Editar
                                        <span>|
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
-- 2. ESPÉCIES & POKÉDEX (GEN 1–5)
-- ==========================================
textoEggGroup :: EspecieCache -> Text
textoEggGroup e = case especieCacheGrupoOvo2 e of
    Nothing -> especieCacheGrupoOvo1 e
    Just g2 -> especieCacheGrupoOvo1 e <> " / " <> g2

urlSprite3d :: Int -> Text
urlSprite3d n =
    "https://raw.githubusercontent.com/PokeAPI/sprites/master/sprites/pokemon/other/home/"
        <> T.pack (show n)
        <> ".png"

getEspeciesR :: Handler Html
getEspeciesR = do
    especiesRaw <- runDB $ selectList [] [Asc EspecieCacheNumeroPokedex]
    forM_ especiesRaw $ \(Entity eid e) -> do
        let g1Norm = normalizarEggGroup (especieCacheGrupoOvo1 e)
            g2Norm = fmap normalizarEggGroup (especieCacheGrupoOvo2 e)
        when (g1Norm /= especieCacheGrupoOvo1 e || g2Norm /= especieCacheGrupoOvo2 e) $
            runDB $ update eid
                [ EspecieCacheGrupoOvo1 =. g1Norm
                , EspecieCacheGrupoOvo2 =. g2Norm
                ]
    especies <- runDB $ selectList [] [Asc EspecieCacheNumeroPokedex]
    let visiveis = [ (eid, e) | Entity eid e <- especies, especieCacheNumeroPokedex e <= 649 ]
    defaultLayout $ do
        setTitle "Pokedex (Gen 1-5)"
        [whamlet|
            <h1>Pokedex & Egg Groups (Gen 1-5)
            <div .pokedex-shell>
                <div .pokedex-header-bar>
                    <span .pokedex-badge-region>National Pokedex (Gen 1-5)
                    <div .pokedex-search-wrap>
                        <input type=text id="especie-filtro" placeholder="Buscar na Pokedex (ex: Pikachu)..." autocomplete="off">
                        <span .pokedex-search-icon>Buscar
                    <button type=button id="btn-modo-sprite" data-modo="2d">Sprite 2D

                <form method=post action=@{EspeciesR} id="form-add-especie" .pokedex-import-bar>
                    <div .autocomplete-box style="flex:1;">
                        <input type=text id="nova-especie-input" name=nomePokemon placeholder="Adicionar especie em ingles (ex: pikachu, charmander, garchomp)..." autocomplete="off" required>
                        <div id="nova-especie-sugestoes" .sugestoes-lista>
                    <button type=submit .success>+ Adicionar Especie

                <div id="especies-grid" .pokemmo-dex-grid>
                    $forall (eid, e) <- visiveis
                        <div .pokemmo-slot title="#{T.toTitle (especieCacheNome e)} - #{textoEggGroup e}" data-sprite2d=#{fromMaybe "" (especieCacheSpriteUrl e)} data-sprite3d=#{urlSprite3d (especieCacheNumeroPokedex e)}>
                            <form method=post action=@{EspecieDeleteR eid} .slot-delete-form>
                                <button type=submit title="Remover">x
                            <img .pokemmo-slot-img src=#{fromMaybe "" (especieCacheSpriteUrl e)} alt=#{especieCacheNome e}>
                            <span .pokemmo-slot-num>#{formatarDex (especieCacheNumeroPokedex e)}
                            <span .pokemmo-slot-name>#{T.toTitle (especieCacheNome e)}
                            <span .pokemmo-slot-egg>#{textoEggGroup e}
        |]
        toWidget [julius|
            const inputEsp = document.getElementById("especie-filtro");
            const btnModo = document.getElementById("btn-modo-sprite");
            const gridEsp = document.getElementById("especies-grid");

            function atualizarImagensModo() {
                if (!btnModo || !gridEsp) return;
                const modo = btnModo.dataset.modo;
                btnModo.textContent = modo === "3d" ? "Modo: 3D" : "Sprite 2D";
                gridEsp.querySelectorAll(".pokemmo-slot").forEach((slot) => {
                    const img = slot.querySelector(".pokemmo-slot-img");
                    if (!img) return;
                    img.src = modo === "3d" ? slot.dataset.sprite3d : slot.dataset.sprite2d;
                });
            }

            if (btnModo) {
                btnModo.addEventListener("click", () => {
                    btnModo.dataset.modo = btnModo.dataset.modo === "3d" ? "2d" : "3d";
                    atualizarImagensModo();
                });
            }

            if (inputEsp && gridEsp) {
                inputEsp.addEventListener("input", async () => {
                    const q = inputEsp.value.trim();
                    const modo = btnModo ? btnModo.dataset.modo : "2d";
                    const url = q
                        ? `/api/especies/buscar?q=${encodeURIComponent(q)}`
                        : `/api/especies/buscar`;

                    const resp = await fetch(url);
                    if (!resp.ok) return;
                    const data = await resp.json();
                    const itens = data.resultados || [];

                    gridEsp.innerHTML = itens.map((item) => {
                        const imgSrc = modo === "3d" ? item.sprite3d : item.sprite2d;
                        const eggTxt = item.grupo2 ? `${item.grupo1} / ${item.grupo2}` : item.grupo1;
                        return `
                            <div class="pokemmo-slot" title="${item.nome} - ${eggTxt}" data-sprite2d="${item.sprite2d}" data-sprite3d="${item.sprite3d}">
                                <form method="post" action="/especies/${item.id}/excluir" class="slot-delete-form">
                                    <button type="submit" title="Remover">x</button>
                                </form>
                                <img class="pokemmo-slot-img" src="${imgSrc}" alt="${item.nome}">
                                <span class="pokemmo-slot-num">${item.dexFmt}</span>
                                <span class="pokemmo-slot-name">${item.nome}</span>
                                <span class="pokemmo-slot-egg">${eggTxt}</span>
                            </div>
                        `;
                    }).join("");
                });
            }

            const inputNova = document.getElementById("nova-especie-input");
            const boxSug = document.getElementById("nova-especie-sugestoes");
            const formAdd = document.getElementById("form-add-especie");

            if (inputNova && boxSug && formAdd) {
                let timerSug = null;
                inputNova.addEventListener("input", () => {
                    clearTimeout(timerSug);
                    const q = inputNova.value.trim();
                    if (q.length < 2) {
                        boxSug.innerHTML = "";
                        boxSug.style.display = "none";
                        return;
                    }
                    timerSug = setTimeout(async () => {
                        const resp = await fetch(`/api/especies/sugerir?q=${encodeURIComponent(q)}`);
                        if (!resp.ok) return;
                        const data = await resp.json();
                        const lista = data.sugestoes || [];
                        if (lista.length === 0) {
                            boxSug.innerHTML = "";
                            boxSug.style.display = "none";
                            return;
                        }
                        boxSug.innerHTML = lista.map((p) => `
                            <div class="sugestao-item" data-nome="${p.nome}" style="display:flex;align-items:center;gap:8px;padding:6px 10px;cursor:pointer;">
                                <img src="${p.sprite2d}" width="32" height="32" style="image-rendering:pixelated;">
                                <span><strong>#${p.dexFmt}</strong> ${p.nomeFmt}</span>
                            </div>
                        `).join("");
                        boxSug.style.display = "block";

                        boxSug.querySelectorAll(".sugestao-item").forEach((el) => {
                            el.addEventListener("click", () => {
                                inputNova.value = el.dataset.nome;
                                boxSug.style.display = "none";
                                formAdd.submit();
                            });
                        });
                    }, 220);
                });
            }
        |]

postEspeciesR :: Handler Html
postEspeciesR = do
    nome <- T.toLower . T.strip <$> runInputPost (ireq textField "nomePokemon")
    mExistente <- runDB $ getBy (UniqueEspecieNome nome)
    case mExistente of
        Just _ -> setMessage "Esta espécie já está salva!"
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

postEspecieDeleteR :: EspecieCacheId -> Handler Html
postEspecieDeleteR eid = do
    runDB $ delete eid
    setMessage "Espécie removida da lista."
    redirect EspeciesR

getEspecieSugerirR :: Handler Value
getEspecieSugerirR = do
    mQuery <- lookupGetParam "q"
    let termo = T.toLower (T.strip (fromMaybe "" mQuery))
    if T.length termo < 2
        then return $ object ["sugestoes" .= ([] :: [Value])]
        else do
            res <- liftIO $ buscarSugestoesDex649 termo
            return $ object ["sugestoes" .= res]

-- ==========================================
-- 3. PLANEJADOR DE BREEDING + ETAPAS (CRUD)
-- ==========================================
buscarNomeEspecie :: [Entity EspecieCache] -> EspecieCacheId -> Text
buscarNomeEspecie listaEsp eidAlvo =
    case [ T.toTitle (especieCacheNome e) | Entity eid e <- listaEsp, eid == eidAlvo ] of
        (nome:_) -> nome
        []       -> "Especie #" <> T.pack (show (fromSqlKey eidAlvo))
getBreedingR :: Handler Html
getBreedingR = do
    treinadores <- runDB $ selectList [] [Asc TreinadorNome]
    especies <- runDB $ selectList [] [Asc EspecieCacheNumeroPokedex]
    projetos <- runDB $ selectList [] [Desc ProjetoBreedingId]
    defaultLayout $ do
        setTitle "Planejador de Breeding"
        [whamlet|
            <h1>Projetos de Breeding (2x31 a 5x31 / 6x31)
            <form method=post action=@{BreedingR} id="form-breeding" .breeding-card-form>
                <div .breeding-form-grid>
                    <div .campo-grupo>
                        <label for="select-treinador">Treinador
                        <select id="select-treinador" name=treinadorId required>
                            $forall Entity tid t <- treinadores
                                <option value=#{fromSqlKey tid}>#{treinadorNome t}

                    <div .campo-grupo>
                        <label for="input-pokemon-breeding">Pokemon Alvo (Gen 1-5)
                        <div .autocomplete-box>
                            <input type=text id="input-pokemon-breeding" name=pokemonNome placeholder="Digite ou escolha (ex: garchomp, pikachu)..." autocomplete="off" list="lista-especies-salvas" required>
                            <input type=hidden name=especieId id="breeding-especie-id">
                            <datalist id="lista-especies-salvas">
                                $forall Entity eid e <- especies
                                    <option value=#{especieCacheNome e} data-id=#{show (fromSqlKey eid)}>##{especieCacheNumeroPokedex e} - #{T.toTitle (especieCacheNome e)}
                            <div id="breeding-pokemon-sugestoes" .sugestoes-lista>
                        <div id="breeding-pokemon-preview" .pokemon-preview-box>
                            <img id="breeding-preview-img" src="" alt="Preview" width=40 height=40 style="display:none;image-rendering:pixelated;">
                            <span id="breeding-preview-texto">Nenhum Pokemon selecionado

                    <div .campo-grupo>
                        <label for="select-natureza">Natureza
                        <select id="select-natureza" name=naturezaAlvo>
                            <option value="Nenhuma">Nenhuma / Qualquer
                            <option value="Adamant">Adamant (+Atk, -SpA)
                            <option value="Bashful">Bashful (Neutra)
                            <option value="Bold">Bold (+Def, -Atk)
                            <option value="Brave">Brave (+Atk, -Spe)
                            <option value="Calm">Calm (+SpD, -Atk)
                            <option value="Careful">Careful (+SpD, -SpA)
                            <option value="Docile">Docile (Neutra)
                            <option value="Gentle">Gentle (+SpD, -Def)
                            <option value="Hardy">Hardy (Neutra)
                            <option value="Hasty">Hasty (+Spe, -Def)
                            <option value="Impish">Impish (+Def, -SpA)
                            <option value="Jolly">Jolly (+Spe, -SpA)
                            <option value="Lax">Lax (+Def, -SpD)
                            <option value="Lonely">Lonely (+Atk, -Def)
                            <option value="Mild">Mild (+SpA, -Def)
                            <option value="Modest">Modest (+SpA, -Atk)
                            <option value="Naive">Naive (+Spe, -SpD)
                            <option value="Naughty">Naughty (+Atk, -SpD)
                            <option value="Quiet">Quiet (+SpA, -Spe)
                            <option value="Quirky">Quirky (Neutra)
                            <option value="Rash">Rash (+SpA, -SpD)
                            <option value="Relaxed">Relaxed (+Def, -Spe)
                            <option value="Sassy">Sassy (+SpD, -Spe)
                            <option value="Serious">Serious (Neutra)
                            <option value="Timid">Timid (+Spe, -Atk)

                <div .breeding-mid-row>
                    <div .ivs-box>
                        <div .ivs-header>
                            <strong>IVs Alvo (0 a 31)
                            <div .ivs-presets>
                                <button type=button id="btn-preset-fisico">5x31 Fisico (0 SpA)
                                <button type=button id="btn-preset-especial">5x31 Especial (0 Atk)
                        <div .ivs-grid-6>
                            <label>HP
                                <input type=number id="iv-hp" name=ivHp min=0 max=31 value=31 required>
                            <label>Atk
                                <input type=number id="iv-atk" name=ivAtk min=0 max=31 value=31 required>
                            <label>Def
                                <input type=number id="iv-def" name=ivDef min=0 max=31 value=31 required>
                            <label>SpA
                                <input type=number id="iv-spa" name=ivSpa min=0 max=31 value=0 required>
                            <label>SpD
                                <input type=number id="iv-spd" name=ivSpd min=0 max=31 value=31 required>
                            <label>Spe
                                <input type=number id="iv-spe" name=ivSpe min=0 max=31 value=31 required>
                        <div .ivs-resumo>
                            <span>Total: <strong id="iv-total-valor">155</strong> / 186
                            <span>Alvo: <strong id="iv-alvo-label">5x31</strong>
                        <input type=hidden name=ivsAlvo id="ivs-alvo-hidden" value="31/31/31/0/31/31">

                    <div .orcamento-box>
                        <label for="input-orcamento">Orcamento ($ Pokeyen)
                        <input type=number id="input-orcamento" name=orcamentoEstimado min=0 step=1000 value=120000 required>
                        <small .orcamento-dica id="orcamento-estimado">Estimativa base: ~$ 120.000
                        <button type=submit .primary style="margin-top:10px;width:100%;">Criar Projeto de Breeding

            <table>
                <thead>
                    <tr>
                        <th>ID
                        <th>Pokemon
                        <th>Natureza
                        <th>IVs Alvo
                        <th>Orcamento ($)
                        <th>Gasto Atual ($)
                        <th>Status
                        <th>Acoes
                <tbody>
                    $forall Entity bid b <- projetos
                        <tr>
                            <td>##{show (fromSqlKey bid)}
                            <td><strong>#{buscarNomeEspecie especies (projetoBreedingEspecieId b)}</strong>
                            <td>#{projetoBreedingNaturezaAlvo b}
                            <td>#{projetoBreedingIvsAlvo b}
                            <td>$ #{projetoBreedingOrcamentoEstimado b}
                            <td>$ #{projetoBreedingCustoAtual b}
                            <td>#{projetoBreedingStatus b}
                            <td>
                                <div .acoes-linha>
                                    <a href=@{BreedingDetalheR bid}>Arvore / Etapas
                                    <span>|
                                    <form method=post action=@{BreedingDeleteR bid} style="display:inline;">
                                        <button type=submit .danger>Excluir
        |]
        toWidget [julius|
            const inputPokeB = document.getElementById("input-pokemon-breeding");
            const sugBoxB = document.getElementById("breeding-pokemon-sugestoes");
            const prevImgB = document.getElementById("breeding-preview-img");
            const prevTxtB = document.getElementById("breeding-preview-texto");
            const inputEspecieId = document.getElementById("breeding-especie-id");

            function sincronizarEspecieId(nomeBruto) {
                if (!inputEspecieId) return;
                const limpo = (nomeBruto || "").trim().toLowerCase();
                const opt = Array.from(document.querySelectorAll("#lista-especies-salvas option"))
                    .find((o) => (o.value || "").trim().toLowerCase() === limpo);
                inputEspecieId.value = opt && opt.dataset.id ? opt.dataset.id : "";
            }
        
            function atualizarPreviewPokemon(nomeBruto) {
                if (!prevImgB || !prevTxtB) return;
                const limpo = (nomeBruto || "").trim().toLowerCase();
                if (!limpo) {
                    prevImgB.style.display = "none";
                    prevImgB.src = "";
                    prevTxtB.textContent = "Nenhum Pokemon selecionado";
                    return;
                }
                prevTxtB.textContent = "Selecionado: " + limpo.charAt(0).toUpperCase() + limpo.slice(1);
                prevImgB.style.display = "inline-block";
                prevImgB.src = `https://img.pokemondb.net/sprites/black-white/anim/normal/${encodeURIComponent(limpo)}.gif`;
                prevImgB.onerror = () => {
                    prevImgB.onerror = null;
                    prevImgB.src = `https://raw.githubusercontent.com/PokeAPI/sprites/master/sprites/pokemon/${encodeURIComponent(limpo)}.png`;
                };
            }

            if (inputPokeB) {
                let timerB = null;
                const aoAtualizarCampo = () => {
                    atualizarPreviewPokemon(inputPokeB.value);
                    sincronizarEspecieId(inputPokeB.value);
                };

                inputPokeB.addEventListener("change", aoAtualizarCampo);
                inputPokeB.addEventListener("input", () => {
                    aoAtualizarCampo();
                    if (!sugBoxB) return;
                    clearTimeout(timerB);
                    const q = inputPokeB.value.trim();
                    if (q.length < 2) {
                        sugBoxB.innerHTML = "";
                        sugBoxB.style.display = "none";
                        return;
                    }
                    timerB = setTimeout(async () => {
                        const resp = await fetch(`/api/especies/sugerir?q=${encodeURIComponent(q)}`);
                        if (!resp.ok) return;
                        const data = await resp.json();
                        const lista = data.sugestoes || [];
                        if (lista.length === 0) {
                            sugBoxB.innerHTML = "";
                            sugBoxB.style.display = "none";
                            return;
                        }
                        sugBoxB.innerHTML = lista.map((p) => `
                            <div class="sugestao-item" data-nome="${p.nome}" ${p.id ? `data-id="${p.id}"` : ""} style="display:flex;align-items:center;gap:8px;padding:6px 10px;cursor:pointer;">
                                <img src="${p.sprite2d}" width="32" height="32" style="image-rendering:pixelated;">
                                <span><strong>#${p.dexFmt}</strong> ${p.nomeFmt}</span>
                            </div>
                        `).join("");
                        sugBoxB.style.display = "block";
                        sugBoxB.querySelectorAll(".sugestao-item").forEach((el) => {
                            el.addEventListener("click", () => {
                                inputPokeB.value = el.dataset.nome;
                                sugBoxB.style.display = "none";
                                atualizarPreviewPokemon(el.dataset.nome);
                                if (inputEspecieId) {
                                    inputEspecieId.value = el.dataset.id || "";
                                    if (!inputEspecieId.value) {
                                        sincronizarEspecieId(el.dataset.nome);
                                    }
                                }
                            });
                        });
                    }, 220);
                });
            }

            const ivIds = ["iv-hp", "iv-atk", "iv-def", "iv-spa", "iv-spd", "iv-spe"];
            const ivInputs = ivIds.map((id) => document.getElementById(id)).filter(Boolean);
            const totalEl = document.getElementById("iv-total-valor");
            const alvoEl = document.getElementById("iv-alvo-label");
            const ivsHidden = document.getElementById("ivs-alvo-hidden");

            function recalcularIvs() {
                if (!ivInputs.length) return;
                const vals = ivInputs.map((inp) => Math.max(0, Math.min(31, parseInt(inp.value || "0", 10) || 0)));
                const soma = vals.reduce((acc, v) => acc + v, 0);
                const qtd31 = vals.filter((v) => v === 31).length;
                if (totalEl) totalEl.textContent = String(soma);
                if (alvoEl) alvoEl.textContent = `${qtd31}x31`;
                if (ivsHidden) ivsHidden.value = vals.join("/");
            }

            ivInputs.forEach((inp) => inp.addEventListener("input", recalcularIvs));

            const btnFis = document.getElementById("btn-preset-fisico");
            const btnEsp = document.getElementById("btn-preset-especial");
            if (btnFis) {
                btnFis.addEventListener("click", () => {
                    const map = { "iv-hp": 31, "iv-atk": 31, "iv-def": 31, "iv-spa": 0, "iv-spd": 31, "iv-spe": 31 };
                    Object.entries(map).forEach(([id, v]) => { const el = document.getElementById(id); if (el) el.value = v; });
                    recalcularIvs();
                });
            }
            if (btnEsp) {
                btnEsp.addEventListener("click", () => {
                    const map = { "iv-hp": 31, "iv-atk": 0, "iv-def": 31, "iv-spa": 31, "iv-spd": 31, "iv-spe": 31 };
                    Object.entries(map).forEach(([id, v]) => { const el = document.getElementById(id); if (el) el.value = v; });
                    recalcularIvs();
                });
            }
            recalcularIvs();
        |]

postEtapaDeleteR :: EtapaBreedingId -> Handler Html
postEtapaDeleteR etId = do
    mEtapa <- runDB $ get etId
    case mEtapa of
        Nothing -> notFound
        Just et -> do
            let pid = etapaBreedingProjetoId et
            when (etapaBreedingConcluida et) $
                runDB $ update pid [ProjetoBreedingCustoAtual -=. etapaBreedingCustoPokeyen et]
            runDB $ delete etId
            setMessage "Etapa removida!"
            redirect (BreedingDetalheR pid)

urlSpriteEspecie :: EspecieCache -> Text
urlSpriteEspecie esp =
    let rawUrl = maybe T.empty T.strip (especieCacheSpriteUrl esp)
        nomeLower = T.toLower (T.strip (especieCacheNome esp))
    in if T.null rawUrl
           then "https://raw.githubusercontent.com/PokeAPI/sprites/master/sprites/pokemon/" <> nomeLower <> ".png"
           else rawUrl
postBreedingR :: Handler Html
postBreedingR = do
    (treinadorIdInt, pokemonNomeRaw, especieIdOpt, natureza, ivs, orcamento) <- runInputPost $ (,,,,,)
        <$> ireq intField "treinadorId"
        <*> ireq textField "pokemonNome"
        <*> iopt intField "especieId"
        <*> ireq textField "naturezaAlvo"
        <*> ireq textField "ivsAlvo"
        <*> ireq intField "orcamentoEstimado"

    let nomeLimpo = T.toLower (T.strip pokemonNomeRaw)

    if orcamento <= 0
        then setMessage "Erro: Orcamento deve ser positivo."
        else do
            mEspecie <- case especieIdOpt of
                Just eidInt | eidInt > 0 -> do
                    let eid = toSqlKey (fromIntegral eidInt)
                    mEnt <- runDB $ get eid
                    pure $ fmap (Entity eid) mEnt
                _ -> runDB $ selectFirst [EspecieCacheNome ==. nomeLimpo] []

            eidFinal <- case mEspecie of
                Just (Entity eid _) -> pure eid
                Nothing -> do
                    resApi <- liftIO $ buscarDadosPokemon nomeLimpo
                    case resApi of
                        Left err -> invalidArgs ["Nao foi possivel carregar o Pokemon '" <> nomeLimpo <> "': " <> err]
                        Right d -> runDB $ insert $ EspecieCache
                            (apiNumeroPokedex d)
                            (apiNome d)
                            (apiTipo1 d)
                            (apiTipo2 d)
                            (apiGrupoOvo1 d)
                            (apiGrupoOvo2 d)
                            (apiSpriteUrl d)

            let treinadorId = toSqlKey (fromIntegral treinadorIdInt)
            _ <- runDB $ insert $ ProjetoBreeding
                { projetoBreedingTreinadorId       = treinadorId
                , projetoBreedingEspecieId         = eidFinal
                , projetoBreedingNaturezaAlvo      = natureza
                , projetoBreedingIvsAlvo           = ivs
                , projetoBreedingOrcamentoEstimado = orcamento
                , projetoBreedingCustoAtual        = 0
                , projetoBreedingStatus            = "Em Planejamento"
                }
            setMessage "Projeto de Breeding criado! Adicione os cruzamentos da arvore."

    redirect BreedingR

itemRecomendadoPorIv :: Text -> Text
itemRecomendadoPorIv txt =
    let t = T.toLower txt
    in if ("hp" `T.isInfixOf` t) || ("vida" `T.isInfixOf` t) || ("ps" `T.isInfixOf` t)
           then "Power Weight (HP - 10.000)"
       else if (("atk" `T.isInfixOf` t) || ("ataque" `T.isInfixOf` t) || ("atq" `T.isInfixOf` t))
               && not ("sp" `T.isInfixOf` t) && not ("esp" `T.isInfixOf` t)
           then "Power Bracer (Atk - 10.000)"
       else if (("def" `T.isInfixOf` t) || ("defesa" `T.isInfixOf` t))
               && not ("sp" `T.isInfixOf` t) && not ("esp" `T.isInfixOf` t)
           then "Power Belt (Def - 10.000)"
       else if ("spa" `T.isInfixOf` t) || ("sp. atk" `T.isInfixOf` t) || ("sp atk" `T.isInfixOf` t)
               || ("ataque especial" `T.isInfixOf` t) || ("atq esp" `T.isInfixOf` t)
           then "Power Lens (SpA - 10.000)"
       else if ("spd" `T.isInfixOf` t) || ("sp. def" `T.isInfixOf` t) || ("sp def" `T.isInfixOf` t)
               || ("defesa especial" `T.isInfixOf` t) || ("def esp" `T.isInfixOf` t)
           then "Power Band (SpD - 10.000)"
       else if ("spe" `T.isInfixOf` t) || ("speed" `T.isInfixOf` t) || ("vel" `T.isInfixOf` t)
           then "Power Anklet (Spe - 10.000)"
       else if ("nature" `T.isInfixOf` t) || ("natureza" `T.isInfixOf` t) || ("everstone" `T.isInfixOf` t)
           then "Everstone (Natureza - 10.000)"
       else "Informe o IV (ex: 31 Atk ou 31 Ataque)"

getBreedingDetalheR :: ProjetoBreedingId -> Handler Html
getBreedingDetalheR pid = do
    proj <- runDB $ get404 pid
    especie <- runDB $ get404 (projetoBreedingEspecieId proj)
    etapas <- runDB $ selectList [EtapaBreedingProjetoId ==. pid] [Asc EtapaBreedingId]
    let spriteAlvo = urlSpriteEspecie especie
    let nomeAlvo = T.toTitle (especieCacheNome especie)
    defaultLayout $ do
        setTitle "Arvore de Breeding"
        [whamlet|
            <div style="display:flex;align-items:center;gap:14px;margin-bottom:10px;">
                <img src=#{spriteAlvo} alt=#{nomeAlvo} width=56 height=56 style="image-rendering:pixelated;background:#0f172a;border:1px solid #334155;border-radius:8px;padding:4px;">
                <div>
                    <h1 style="margin:0;">Breeding: #{nomeAlvo} (#{projetoBreedingIvsAlvo proj})
                    <p style="margin:4px 0 0 0;">
                        <strong>Egg Groups (PokeAPI):</strong> #{especieCacheGrupoOvo1 especie}
                        $maybe g2 <- especieCacheGrupoOvo2 especie
                            / #{g2}
                        <strong>Natureza:</strong> #{projetoBreedingNaturezaAlvo proj}
                        <strong>Gasto:</strong> #{projetoBreedingCustoAtual proj} / #{projetoBreedingOrcamentoEstimado proj} Pokeyen
            <h3>Adicionar Cruzamento (Etapa da Arvore)
            <div style="display:flex;flex-wrap:wrap;gap:12px;align-items:center;margin-bottom:10px;font-size:13px;color:#cbd5e1;">
                <span>Item IV (Brace / Everstone): <strong>10.000</strong>
                <span>Genero (quando forcado): <strong>5.000</strong>
                <label style="display:inline-flex;align-items:center;gap:6px;cursor:pointer;">
                    <input type=checkbox id="chk-custo-genero">
                    <span>Incluir Genero (+5.000)
                <span id="dica-item-auto" style="color:#94a3b8;">
                    Dica: informe o IV em Pai/Mae (ex: 31 Spe) para sugerir o item.
            <form method=post action=@{BreedingDetalheR pid} .form-grid id="form-add-etapa">
                <input type=text name=geracao placeholder="Etapa (ex: 1x31 + 1x31 -> 2x31)" required>
                <input type=text id="input-pai-etapa" name=paiDescricao placeholder="Pai + IV (ex: Gible 31 Atk)" required>
                <input type=text id="input-mae-etapa" name=maeDescricao placeholder="Mae + IV (ex: Gible 31 Spe)" required>
                <input type=text id="input-item-etapa" name=itemUsado placeholder="Item (ex: Power Bracer - 10.000)" required>
                <input type=number id="input-custo-etapa" name=custoPokeyen min=0 step=5000 placeholder="Custo (10000 / 15000)" required>
                <button type=submit .primary>Adicionar Cruzamento
            <table>
                <thead>
                    <tr>
                        <th>Etapa
                        <th>Pokemon / IV
                        <th>Item (10k) &amp; Genero (5k)
                        <th>Custo
                        <th>Status / Acoes
                <tbody>
                    $forall Entity etId et <- etapas
                        <tr>
                            <td><strong>#{etapaBreedingGeracao et}</strong>
                            <td>
                                <div style="display:flex;align-items:center;gap:10px;">
                                    <img src=#{spriteAlvo} alt=#{nomeAlvo} width=40 height=40 style="image-rendering:pixelated;">
                                    <div>
                                        <div><strong>#{nomeAlvo}</strong>
                                        <div style="font-size:13px;"><strong>Pai:</strong> #{etapaBreedingPaiDescricao et}
                                        <div style="font-size:13px;"><strong>Mae:</strong> #{etapaBreedingMaeDescricao et}
                            <td>
                                <div><strong>Usado:</strong> #{etapaBreedingItemUsado et}
                                <div style="font-size:12px;color:#94a3b8;">Sugestao: #{itemRecomendadoPorIv (etapaBreedingPaiDescricao et)} | Genero: 5.000
                            <td>
                                <strong>#{etapaBreedingCustoPokeyen et}</strong>
                            <td>
                                <div .acoes-linha>
                                    $if etapaBreedingConcluida et
                                        <span .badge>Cruzamento Concluido
                                    $else
                                        <form method=post action=@{EtapaConcluirR etId} style="display:inline;">
                                            <button type=submit .success>Concluir &amp; Debitar Saldo
                                        <form method=post action=@{EtapaDeleteR etId} style="display:inline;">
                                            <button type=submit .danger>Remover
            <p><a href=@{BreedingR}>Voltar aos Projetos
        |]
        toWidget [julius|
            const inpPai = document.getElementById("input-pai-etapa");
            const inpMae = document.getElementById("input-mae-etapa");
            const inpItem = document.getElementById("input-item-etapa");
            const inpCusto = document.getElementById("input-custo-etapa");
            const chkGenero = document.getElementById("chk-custo-genero");
            const dicaItem = document.getElementById("dica-item-auto");

            function detectarPowerItem(texto) {
                const t = (texto || "").toLowerCase();
                if (t.includes("hp")) return { nome: "Power Weight", custo: 10000 };
                if (t.includes("atk") && !t.includes("sp")) return { nome: "Power Bracer", custo: 10000 };
                if (t.includes("def") && !t.includes("sp")) return { nome: "Power Belt", custo: 10000 };
                if (t.includes("spa") || t.includes("sp. atk") || t.includes("atq")) return { nome: "Power Lens", custo: 10000 };
                if (t.includes("spd") || t.includes("sp. def")) return { nome: "Power Band", custo: 10000 };
                if (t.includes("spe") || t.includes("vel")) return { nome: "Power Anklet", custo: 10000 };
                if (t.includes("nature") || t.includes("natureza") || t.includes("everstone")) return { nome: "Everstone", custo: 10000 };
                return null;
            }

            function atualizarSugestaoEtapa() {
                const combinado = `${inpPai ? inpPai.value : ""} ${inpMae ? inpMae.value : ""}`;
                const info = detectarPowerItem(combinado);
                const custoGenero = (chkGenero && chkGenero.checked) ? 5000 : 0;

                if (info) {
                    if (dicaItem) {
                        dicaItem.textContent = `Sugestao: ${info.nome} (10.000)${custoGenero > 0 ? " + Genero (5.000)" : ""}`;
                    }
                    if (inpItem && !inpItem.dataset.editadoManualmente) {
                        inpItem.value = custoGenero > 0 ? `${info.nome} + Genero` : info.nome;
                    }
                    if (inpCusto && !inpCusto.dataset.editadoManualmente) {
                        inpCusto.value = String(info.custo + custoGenero);
                    }
                } else if (inpCusto && !inpCusto.dataset.editadoManualmente && custoGenero > 0) {
                    inpCusto.value = String(10000 + custoGenero);
                }
            }

            if (inpItem) inpItem.addEventListener("input", () => { inpItem.dataset.editadoManualmente = "1"; });
            if (inpCusto) inpCusto.addEventListener("input", () => { inpCusto.dataset.editadoManualmente = "1"; });
            if (inpPai) inpPai.addEventListener("input", atualizarSugestaoEtapa);
            if (inpMae) inpMae.addEventListener("input", atualizarSugestaoEtapa);
            if (chkGenero) chkGenero.addEventListener("change", atualizarSugestaoEtapa);
        |]

postBreedingDetalheR :: ProjetoBreedingId -> Handler Html
postBreedingDetalheR pid = do
    _ <- runDB $ get404 pid
    (geracao, paiDesc, maeDesc, itemUsado, custo) <- runInputPost $ (,,,,)
        <$> ireq textField "geracao"
        <*> ireq textField "paiDescricao"
        <*> ireq textField "maeDescricao"
        <*> ireq textField "itemUsado"
        <*> ireq intField "custoPokeyen"

    _ <- runDB $ insert $ EtapaBreeding
        { etapaBreedingProjetoId     = pid
        , etapaBreedingGeracao      = T.strip geracao
        , etapaBreedingPaiDescricao = T.strip paiDesc
        , etapaBreedingMaeDescricao = T.strip maeDesc
        , etapaBreedingItemUsado    = T.strip itemUsado
        , etapaBreedingCustoPokeyen = custo
        , etapaBreedingConcluida    = False
        }
    setMessage "Cruzamento adicionado!"
    redirect (BreedingDetalheR pid)

postEtapaConcluirR :: EtapaBreedingId -> Handler Html
postEtapaConcluirR etId = do
    et <- runDB $ get404 etId
    let pid = etapaBreedingProjetoId et
    proj <- runDB $ get404 pid
    if etapaBreedingConcluida et
        then setMessage "Esta etapa ja foi concluida."
        else do
            runDB $ do
                update etId [EtapaBreedingConcluida =. True]
                update pid [ProjetoBreedingCustoAtual +=. etapaBreedingCustoPokeyen et]
                update (projetoBreedingTreinadorId proj) [TreinadorSaldoPokeyen -=. etapaBreedingCustoPokeyen et]
            setMessage "Cruzamento concluido e valor debitado do saldo do treinador!"
    redirect (BreedingDetalheR pid)

postBreedingDeleteR :: ProjetoBreedingId -> Handler Html
postBreedingDeleteR pid = do
    runDB $ do
        deleteWhere [EtapaBreedingProjetoId ==. pid]
        delete pid
    setMessage "Projeto de breeding excluido."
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
            
            <h2>Reruns Principais Recomendadas (PokeMMO)
            <div .rerun-cards-grid>
                $forall preset <- rerunsPrincipais
                    <div .rerun-card>
                        <div .rerun-card-top>
                            <strong>#{rpNome preset}
                            <span .badge .badge-ativo>#{rpDestaque preset}
                        <p><strong>Região:</strong> #{rpRegiao preset}
                        <p><strong>Retorno:</strong> #{rpRetorno preset}
                        <p><strong>Tempo médio:</strong> #{rpTempo preset}
                        <p><strong>Time recomendado:</strong> #{rpTime preset}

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
                            <td>
                                $if sessaoFarmAmuletCoinAtivo s
                                    Sim
                                $else
                                    Não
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

getBuscarEspeciesR :: Handler Value
getBuscarEspeciesR = do
    mQuery <- lookupGetParam "q"
    let termo = T.toLower (T.strip (fromMaybe "" mQuery))
    especies <- runDB $ selectList [] [Asc EspecieCacheNumeroPokedex]
    let filtradas =
            [ object
                [ "id" .= fromSqlKey eid
                , "dex" .= especieCacheNumeroPokedex esp
                , "dexFmt" .= formatarDex (especieCacheNumeroPokedex esp)
                , "nome" .= T.toTitle (especieCacheNome esp)
                , "grupo1" .= especieCacheGrupoOvo1 esp
                , "sprite2d" .= fromMaybe "" (especieCacheSpriteUrl esp)
                , "sprite3d" .= ("https://raw.githubusercontent.com/PokeAPI/sprites/master/sprites/pokemon/other/home/" <> T.pack (show (especieCacheNumeroPokedex esp)) <> ".png" :: Text)
                ]
            | Entity eid esp <- especies
            , especieCacheNumeroPokedex esp <= 649
            , T.null termo || T.isInfixOf termo (T.toLower (especieCacheNome esp))
            ]
    return $ object ["resultados" .= filtradas]

formatarDex :: Int -> Text
formatarDex n
    | n < 10    = "00" <> T.pack (show n)
    | n < 100   = "0"  <> T.pack (show n)
    | otherwise = T.pack (show n)

data RerunPreset = RerunPreset
    { rpNome      :: Text
    , rpRegiao    :: Text
    , rpRetorno   :: Text
    , rpTempo     :: Text
    , rpTime      :: Text
    , rpDestaque  :: Text
    }

rerunsPrincipais :: [RerunPreset]
rerunsPrincipais =
    [ RerunPreset
        { rpNome     = "Gym Rerun Completo"
        , rpRegiao   = "Unova / Sinnoh / Hoenn / Kanto / Johto"
        , rpRetorno  = "Maior retorno por ciclo (boost com Amulet Coin / Riches Charm)"
        , rpTempo    = "~45–60 min"
        , rpTime     = "Typhlosion (Eruption) + Sweepers de cobertura (Garchomp, Jolteon, Blastoise)"
        , rpDestaque = "Mais Lucrativa"
        }
    , RerunPreset
        { rpNome     = "Trainer Rerun (Unova / Rotas & Rich Trainers)"
        , rpRegiao   = "Unova"
        , rpRetorno  = "Alto lucro rápido e estável"
        , rpTempo    = "~20–35 min"
        , rpTime     = "Typhlosion (Eruption / Heat Wave) + 1–2 counters de tipo"
        , rpDestaque = "Mais Rápida"
        }
    , RerunPreset
        { rpNome     = "Horde & Pay Day + Pickup"
        , rpRegiao   = "Kanto / Unova / Hoenn"
        , rpRetorno  = "Lucro contínuo + itens extras via Pickup"
        , rpTempo    = "Sessão livre (sem espera de cooldown)"
        , rpTime     = "Pay Day sweeper + equipe com habilidade Pickup"
        , rpDestaque = "Time Recomendado"
        }
    ]