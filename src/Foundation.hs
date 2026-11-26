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

-- CRUD Projetos de Breeding + Etapas da Árvore
/breeding                               BreedingR           GET POST
/breeding/#ProjetoBreedingId            BreedingDetalheR    GET POST
/breeding/#ProjetoBreedingId/excluir    BreedingDeleteR     POST
/etapas/#EtapaBreedingId/concluir       EtapaConcluirR      POST

-- CRUD Rotas de Farm, Equipes e Sessões de Rerun
/rotas                                  RotasR              GET POST
/equipes                                EquipesR            GET POST
/sessoes                                SessoesR            GET POST
/sessoes/#SessaoFarmId/excluir          SessaoDeleteR       POST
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
                    margin: 0 0 8px 0
                    color: #f8fafc
                nav a
                    color: #38bdf8
                    margin-right: 16px
                    text-decoration: none
                    font-weight: 600
                nav a:hover
                    text-decoration: underline
                main
                    max-width: 1100px
                    margin: 24px auto
                    background: #1e293b
                    padding: 24px
                    border-radius: 8px
                    box-shadow: 0 4px 12px rgba(0,0,0,0.3)
                table
                    width: 100%
                    border-collapse: collapse
                    margin-top: 16px
                th, td
                    border: 1px solid #334155
                    padding: 9px 12px
                    text-align: left
                th
                    background-color: #0f172a
                    color: #38bdf8
                .flash
                    background: #fef08a
                    color: #1e293b
                    border: 1px solid #eab308
                    padding: 10px 14px
                    margin-bottom: 16px
                    border-radius: 4px
                    font-weight: bold
                .form-grid
                    display: grid
                    grid-template-columns: repeat(auto-fit, minmax(190px, 1fr))
                    gap: 10px
                    margin-bottom: 18px
                input, select, button
                    padding: 8px 10px
                    font-size: 14px
                    border-radius: 4px
                    border: 1px solid #475569
                    background: #0f172a
                    color: #f8fafc
                button
                    background: #2563eb
                    border: none
                    cursor: pointer
                    font-weight: bold
                button:hover
                    background: #1d4ed8
                button.danger
                    background: #dc2626
                button.success
                    background: #16a34a
                a
                    color: #38bdf8
                .badge
                    background: #334155
                    padding: 3px 8px
                    border-radius: 12px
                    font-size: 12px
            |]
            widget
        withUrlRenderer [hamlet|
            $doctype 5
            <html>
                <head>
                    <title>#{pageTitle pc} - PokeMMO Companion
                    ^{pageHead pc}
                <body>
                    <header>
                        <h2>PokeMMO Companion — Planejador de Breeding & Reruns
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