{-# LANGUAGE OverloadedStrings #-}

module PokeApi
    ( DadosPokemonApi(..)
    , buscarDadosPokemon
    ) where

import Control.Exception (SomeException, try)
import Data.Aeson (FromJSON(..), Value, withObject, (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Simple (Response, getResponseBody, httpJSON, parseRequest)

data DadosPokemonApi = DadosPokemonApi
    { apiNumeroPokedex :: Int
    , apiNome          :: Text
    , apiTipo1         :: Text
    , apiTipo2         :: Maybe Text
    , apiGrupoOvo1     :: Text
    , apiGrupoOvo2     :: Maybe Text
    , apiSpriteUrl     :: Maybe Text
    } deriving (Show, Eq)

-- Estruturas auxiliares para decodificar o JSON da PokéAPI
newtype NamedResource = NamedResource { nrName :: Text }

instance FromJSON NamedResource where
    parseJSON = withObject "NamedResource" $ \v ->
        NamedResource <$> v .: "name"

newtype TypeSlot = TypeSlot { tsType :: NamedResource }

instance FromJSON TypeSlot where
    parseJSON = withObject "TypeSlot" $ \v ->
        TypeSlot <$> v .: "type"

newtype Sprites = Sprites { spFrontDefault :: Maybe Text }

instance FromJSON Sprites where
    parseJSON = withObject "Sprites" $ \v ->
        Sprites <$> v .:? "front_default"

data PokemonEndpoint = PokemonEndpoint
    { peId      :: Int
    , peName    :: Text
    , peTypes   :: [TypeSlot]
    , peSprites :: Sprites
    }

parsePokemonEndpoint :: Value -> Parser PokemonEndpoint
parsePokemonEndpoint = withObject "PokemonEndpoint" $ \v ->
    PokemonEndpoint
        <$> v .: "id"
        <*> v .: "name"
        <*> v .: "types"
        <*> v .: "sprites"

instance FromJSON PokemonEndpoint where
    parseJSON = parsePokemonEndpoint

newtype SpeciesEndpoint = SpeciesEndpoint
    { seEggGroups :: [NamedResource]
    }

parseSpeciesEndpoint :: Value -> Parser SpeciesEndpoint
parseSpeciesEndpoint = withObject "SpeciesEndpoint" $ \v ->
    SpeciesEndpoint <$> v .: "egg_groups"

instance FromJSON SpeciesEndpoint where
    parseJSON = parseSpeciesEndpoint

-- Consulta ambos os endpoints da PokéAPI com tratamento de erros
buscarDadosPokemon :: Text -> IO (Either Text DadosPokemonApi)
buscarDadosPokemon rawNome = do
    let nomeLimpo = T.toLower . T.strip $ rawNome
    if T.null nomeLimpo
        then pure $ Left "Informe o nome da espécie (ex: garchomp, starmie, tyranitar)."
        else do
            let urlPoke = "https://pokeapi.co/api/v2/pokemon/" ++ T.unpack nomeLimpo
            let urlSpec = "https://pokeapi.co/api/v2/pokemon-species/" ++ T.unpack nomeLimpo
            resPoke <- try (parseRequest urlPoke >>= httpJSON) :: IO (Either SomeException (Response PokemonEndpoint))
            resSpec <- try (parseRequest urlSpec >>= httpJSON) :: IO (Either SomeException (Response SpeciesEndpoint))
            case (resPoke, resSpec) of
                (Right rP, Right rS) -> do
                    let p = getResponseBody rP
                    let s = getResponseBody rS
                    let tipos = map (nrName . tsType) (peTypes p)
                    let grupos = map nrName (seEggGroups s)
                    let t1 = case tipos of (x:_) -> x; [] -> "normal"
                    let t2 = case tipos of (_:y:_) -> Just y; _ -> Nothing
                    let g1 = case grupos of (x:_) -> x; [] -> "undiscovered"
                    let g2 = case grupos of (_:y:_) -> Just y; _ -> Nothing
                    pure $ Right DadosPokemonApi
                        { apiNumeroPokedex = peId p
                        , apiNome          = peName p
                        , apiTipo1         = t1
                        , apiTipo2         = t2
                        , apiGrupoOvo1     = g1
                        , apiGrupoOvo2     = g2
                        , apiSpriteUrl     = spFrontDefault (peSprites p)
                        }
                _ -> pure $ Left "Pokémon não encontrado na PokéAPI ou falha de conexão. Use o nome em inglês (ex: garchomp, charizard)."