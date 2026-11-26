{-# LANGUAGE EmptyDataDecls             #-}
{-# LANGUAGE FlexibleContexts           #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE QuasiQuotes                #-}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE TypeFamilies               #-}
{-# LANGUAGE DerivingStrategies         #-}
{-# LANGUAGE StandaloneDeriving         #-}
{-# LANGUAGE UndecidableInstances       #-}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE FlexibleInstances          #-}

module Models where

import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist.TH

share [mkPersist sqlSettings, mkMigrate "migrateAll"] [persistLowerCase|
-- 1. Perfil do Treinador no PokeMMO
Treinador
    nome Text
    regiaoPrincipal Text
    saldoPokeyen Int
    ativo Bool default=True
    UniqueTreinadorNome nome
    deriving Show

-- 2. Cache de Espécies consultadas via API Externa (PokéAPI)
EspecieCache
    numeroPokedex Int
    nome Text
    tipo1 Text
    tipo2 Text Maybe
    grupoOvo1 Text
    grupoOvo2 Text Maybe
    spriteUrl Text Maybe
    UniqueEspecieNome nome
    deriving Show

-- 3. Projetos de Breeding (ex: Garchomp 5x31 Jolly)
ProjetoBreeding
    treinadorId TreinadorId
    especieId EspecieCacheId
    naturezaAlvo Text
    ivsAlvo Text
    orcamentoEstimado Int
    custoAtual Int default=0
    status Text
    deriving Show

-- 4. Etapas/Cruzamentos da Árvore de Breeding
EtapaBreeding
    projetoId ProjetoBreedingId
    geracao Text
    paiDescricao Text
    maeDescricao Text
    itemUsado Text
    custoPokeyen Int
    concluida Bool default=False
    deriving Show

-- 5. Rotas de Gym Rerun, Trainer Rerun ou Horda de XP
RotaFarm
    nome Text
    regiao Text
    tipoFarm Text
    duracaoMinutos Int
    recompensaMediaPokeyen Int
    xpEstimado Int
    deriving Show

-- 6. Equipes configuradas para os Reruns e Farms
EquipeRerun
    treinadorId TreinadorId
    nomeEquipe Text
    pokemonPrincipal Text
    itemSegurado Text
    observacoes Text
    deriving Show

-- 7. Registro Histórico de Sessões de Farm executadas
SessaoFarm
    treinadorId TreinadorId
    rotaId RotaFarmId
    equipeId EquipeRerunId
    pokeyenObtido Int
    xpObtido Int
    amuletCoinAtivo Bool
    dataExecucao UTCTime
    deriving Show
|]