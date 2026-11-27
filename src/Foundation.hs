{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE QuasiQuotes           #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE ViewPatterns          #-}

module Foundation where

import Database.Persist.Sql (ConnectionPool, SqlBackend, runSqlPool)
import Text.Cassius (cassius)
import Yesod

import Models

data App = App
    { appConnPool :: ConnectionPool
    }

mkYesodData "App" [parseRoutes|
/                                       HomeR               GET

-- CRUD Treinadores
/treinadores                            TreinadoresR        GET POST
/treinadores/#TreinadorId/editar        TreinadorEditR      GET POST
/treinadores/#TreinadorId/excluir       TreinadorDeleteR    POST

-- Catálogo de Espécies (Consumo da API Externa PokéAPI)
/especies                               EspeciesR           GET POST
/especies/#EspecieCacheId/excluir       EspecieDeleteR      POST
/api/especies/sugerir                   EspecieSugerirR     GET

-- CRUD Projetos de Breeding + Etapas da Árvore
/breeding                               BreedingR           GET POST
/breeding/#ProjetoBreedingId            BreedingDetalheR    GET POST
/breeding/#ProjetoBreedingId/excluir    BreedingDeleteR     POST
/etapas/#EtapaBreedingId/concluir       EtapaConcluirR      POST
/etapas/#EtapaBreedingId/excluir       EtapaDeleteR        POST

-- CRUD Rotas de Farm, Equipes e Sessões de Rerun
/rotas                                  RotasR              GET POST
/equipes                                EquipesR            GET POST
/sessoes                                SessoesR            GET POST
/sessoes/#SessaoFarmId/excluir          SessaoDeleteR       POST
/api/especies/buscar BuscarEspeciesR GET
|]



instance Yesod App where
    defaultLayout widget = do
        mmsg <- getMessage
        pc <- widgetToPageContent $ do
            toWidget [cassius|
                body
                    font-family: 'Segoe UI', Arial, sans-serif
                    margin: 0
                    background-color: #0f172a
                    color: #e2e8f0
                header
                    background-color: #1e293b
                    border-bottom: 2px solid #ef4444
                    padding: 14px 24px
                header h2
                    margin: 0 0 10px 0
                    color: #f8fafc
                    font-size: 20px
                nav
                    display: flex
                    flex-wrap: wrap
                    gap: 6px
                nav a
                    color: #38bdf8
                    padding: 5px 10px
                    border-radius: 6px
                    text-decoration: none
                    font-weight: 600
                    font-size: 14px
                nav a:hover
                    background-color: #334155
                    color: #f8fafc
                main
                    max-width: 1060px
                    margin: 24px auto
                    background: #1e293b
                    padding: 24px 28px
                    border-radius: 10px
                    border: 1px solid #334155
                    box-shadow: 0 8px 24px rgba(0,0,0,0.35)
                main h1
                    margin-top: 0
                    margin-bottom: 16px
                    font-size: 24px
                    color: #f8fafc
                table
                    width: 100%
                    border-collapse: collapse
                    margin-top: 14px
                th, td
                    padding: 10px 12px
                    border-bottom: 1px solid #334155
                    text-align: left
                    vertical-align: middle
                td:last-child, th:last-child
                    white-space: nowrap
                th
                    background-color: #0f172a
                    color: #38bdf8
                    font-size: 14px
                tbody tr:hover
                    background-color: rgba(51, 65, 85, 0.35)
                .acoes-linha
                    display: inline-flex
                    align-items: center
                    gap: 6px
                .flash
                    background: #fef08a
                    color: #1e293b
                    border: 1px solid #eab308
                    padding: 10px 14px
                    margin-bottom: 16px
                    border-radius: 6px
                    font-weight: bold
                .form-grid
                    display: grid
                    grid-template-columns: repeat(auto-fit, minmax(190px, 1fr))
                    gap: 12px
                    margin-bottom: 18px
                input, select, button
                    padding: 9px 12px
                    font-size: 14px
                    border-radius: 6px
                    border: 1px solid #475569
                    background: #0f172a
                    color: #f8fafc
                input:focus, select:focus
                    outline: none
                    border-color: #38bdf8
                button
                    background: #2563eb
                    color: #ffffff
                    border: none
                    cursor: pointer
                    font-weight: bold
                button:hover
                    background: #1d4ed8
                button.danger
                    background: #dc2626
                button.danger:hover
                    background: #b91c1c
                button.success
                    background: #16a34a
                button.success:hover
                    background: #15803d
                a
                    color: #38bdf8
                a.btn-edit
                    display: inline-block
                    padding: 5px 10px
                    border-radius: 6px
                    background: #0f172a
                    border: 1px solid #38bdf8
                    text-decoration: none
                    font-size: 13px
                    font-weight: 600
                a.btn-edit:hover
                    background: #38bdf8
                    color: #0f172a
                form.inline-form
                    display: inline
                    margin-left: 8px
                .badge
                    display: inline-block
                    background: #334155
                    color: #e2e8f0
                    padding: 4px 10px
                    border-radius: 12px
                    font-size: 12px
                    font-weight: 600
                .badge-ativo
                    background: rgba(22, 163, 74, 0.2)
                    color: #4ade80
                    border: 1px solid rgba(74, 222, 128, 0.4)
                .badge-inativo
                    background: rgba(148, 163, 184, 0.18)
                    color: #cbd5e1
                    border: 1px solid rgba(148, 163, 184, 0.35)
                .autocomplete-box
                    position: relative
                .sugestoes-lista
                    position: absolute
                    top: 100%
                    left: 0
                    right: 0
                    background: #0f172a
                    border: 1px solid #475569
                    border-radius: 6px
                    z-index: 20
                    max-height: 220px
                    overflow-y: auto
                .sugestao-item
                    display: block
                    width: 100%
                    text-align: left
                    background: transparent
                    color: #e2e8f0
                    padding: 8px 12px
                    border: none
                    border-bottom: 1px solid #1e293b
                    font-weight: normal
                .sugestao-item:hover
                    background: #1e293b
                    color: #38bdf8
                .pokedex-shell
                    background: #2b2625
                    border: 1px solid #4a4240
                    border-radius: 8px
                    padding: 16px
                .pokedex-header-bar
                    display: flex
                    flex-wrap: wrap
                    gap: 10px
                    align-items: center
                    margin-bottom: 14px
                .pokedex-badge-region
                    background: #1f242d
                    border: 1px solid #475569
                    padding: 9px 14px
                    border-radius: 6px
                    font-weight: 600
                    color: #f8fafc
                .pokedex-search-wrap
                    position: relative
                    flex: 1
                    min-width: 220px
                .pokedex-search-wrap input
                    width: 100%
                    box-sizing: border-box
                    padding-right: 36px
                    border: 1px solid #94a3b8
                    background: #1e1b1a
                .pokedex-search-icon
                    position: absolute
                    right: 10px
                    top: 50%
                    transform: translateY(-50%)
                    opacity: 0.8
                .pokedex-import-bar
                    display: flex
                    align-items: center
                    gap: 10px
                    margin-bottom: 16px
                .autocomplete-box
                    position: relative
                    flex: 1 1 auto
                    min-width: 0
                .autocomplete-box input
                    width: 100%
                    box-sizing: border-box
                .pokemmo-dex-grid
                    display: grid
                    grid-template-columns: repeat(auto-fill, minmax(136px, 1fr))
                .pokemmo-slot
                    position: relative
                    background: #5b5350
                    border: 2px solid #22c55e
                    border-radius: 6px
                    padding: 10px 8px
                    display: flex
                    flex-direction: column
                    align-items: center
                    justify-content: space-between
                    min-height: 132px
                    transition: transform 0.12s ease, background 0.12s ease
                .pokemmo-slot:hover
                    background: #6b625e
                    transform: translateY(-2px)
                .pokemmo-slot-img
                    width: 72px
                    height: 72px
                    object-fit: contain
                    image-rendering: pixelated
                .pokemmo-slot-num
                    font-size: 13px
                    font-weight: 700
                    color: #ffffff
                    margin-top: 2px
                .pokemmo-slot-name
                    font-size: 11px
                    color: #e2e8f0
                    text-align: center
                .pokemmo-slot-egg
                    font-size: 11px
                    color: #fde047
                    text-align: center
                    margin-top: 2px
                .slot-delete-form
                    position: absolute
                    top: 3px
                    right: 3px
                    margin: 0
                .slot-delete-form button
                    background: rgba(220, 38, 38, 0.85)
                    color: #ffffff
                    border: none
                    border-radius: 3px
                    width: 18px
                    height: 18px
                    padding: 0
                    font-size: 12px
                    line-height: 1
                    cursor: pointer
                .iv-panel
                    background: linear-gradient(135deg, #4c5175 0%, #3b4061 100%)
                    border: 1px solid #646b94
                    border-radius: 8px
                    padding: 14px 18px
                    max-width: 380px
                    margin: 12px 0
                .iv-panel-title
                    font-weight: 700
                    color: #f8fafc
                    margin-bottom: 10px
                    font-size: 14px
                .iv-row
                    display: grid
                    grid-template-columns: 115px 1fr
                    align-items: center
                    gap: 10px
                    margin-bottom: 7px
                .iv-row label
                    font-weight: 700
                    color: #f8fafc
                    font-size: 14px
                .iv-input
                    background: #e2e8f0
                    color: #0f172a
                    font-weight: 700
                    border: none
                    border-radius: 5px
                    padding: 6px 10px
                .iv-input.iv-31
                    color: #16a34a
                .iv-total-row
                    margin-top: 10px
                    padding-top: 8px
                    border-top: 1px solid rgba(255,255,255,0.18)
                .iv-total-display
                    background: #e2e8f0
                    color: #0f172a
                    font-weight: 700
                    border-radius: 5px
                    padding: 6px 10px
                .rerun-cards-grid
                    display: grid
                    grid-template-columns: repeat(auto-fit, minmax(260px, 1fr))
                    gap: 14px
                    margin-bottom: 22px
                .rerun-card
                    background: #0f172a
                    border: 1px solid #334155
                    border-radius: 8px
                    padding: 14px 16px
                .rerun-card-top
                    display: flex
                    justify-content: space-between
                    align-items: center
                    gap: 8px
                    margin-bottom: 8px
                .rerun-card p
                    margin: 5px 0
                    font-size: 13px
                    color: #cbd5e1
                .breeding-card-form
                    margin-bottom: 20px
                .breeding-form-grid
                    display: grid
                    grid-template-columns: repeat(3, minmax(200px, 1fr))
                    gap: 14px
                    align-items: start
                    margin-bottom: 14px
                .campo-grupo
                    display: flex
                    flex-direction: column
                    gap: 6px
                .campo-grupo select,
                .campo-grupo input
                    width: 100%
                    height: 40px
                    box-sizing: border-box
                .pokemon-preview-box
                    display: flex
                    align-items: center
                    gap: 8px
                    min-height: 42px
                    padding: 6px 10px
                    background: #1e1b1a
                    border: 1px solid #475569
                    border-radius: 6px
                    font-size: 13px
                .breeding-mid-row
                    display: grid
                    grid-template-columns: 2fr 1fr
                    gap: 14px
                    align-items: start
                .ivs-box,
                .orcamento-box
                    background: #1e293b
                    border: 1px solid #334155
                    border-radius: 8px
                    padding: 12px
                .ivs-header
                    display: flex
                    justify-content: space-between
                    align-items: center
                    flex-wrap: wrap
                    gap: 8px
                    margin-bottom: 10px
                .ivs-presets
                    display: flex
                    gap: 6px
                .ivs-grid-6
                    display: grid
                    grid-template-columns: repeat(6, 1fr)
                    gap: 8px
                    margin-bottom: 10px
                .ivs-grid-6 label
                    display: flex
                    flex-direction: column
                    gap: 4px
                    font-size: 12px
                .ivs-grid-6 input
                    width: 100%
                    height: 36px
                    box-sizing: border-box
                .ivs-resumo
                    display: flex
                    justify-content: space-between
                    font-size: 13px
                    padding-top: 8px
                    border-top: 1px solid #334155
                .orcamento-box
                    display: flex
                    flex-direction: column
                    gap: 6px
                .orcamento-box input
                    width: 100%
                    height: 40px
                    box-sizing: border-box
                .orcamento-dica
                    color: #94a3b8
                    font-size: 12px
            |]
            widget
        withUrlRenderer [hamlet|
            $doctype 5
            <html>
                <head>
                    <title>#{pageTitle pc} - PokeMMO
                    ^{pageHead pc}
                <body>
                    <header>
                        <h2>PokeMMO — Planejador de Breeding & Reruns
                        <nav>
                            <a href=@{HomeR}>Início
                            <a href=@{TreinadoresR}>Treinadores
                            <a href=@{EspeciesR}>Espécies (PokéAPI)
                            <a href=@{BreedingR}>Breeding
                            <a href=@{RotasR}>Rotas Farm/XP
                            <a href=@{EquipesR}>Equipes Rerun
                            <a href=@{SessoesR}>Sessões & Lucro
                    <main>
                        $maybe msg <- mmsg
                            <div .flash>#{msg}
                        ^{pageBody pc}
        |]

instance YesodPersist App where
    type YesodPersistBackend App = SqlBackend
    runDB action = do
        app <- getYesod
        runSqlPool action (appConnPool app)

instance RenderMessage App FormMessage where
    renderMessage _ _ = defaultFormMessage