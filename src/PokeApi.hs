{-# LANGUAGE OverloadedStrings #-}

module PokeApi
    ( DadosPokemonApi(..)
    , buscarDadosPokemon
    , buscarSugestoesDex649
    , normalizarEggGroup
    ) where

import Control.Exception (SomeException, try)
import Data.Aeson (FromJSON(..), Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Simple (Response, getResponseBody, httpJSON, parseRequest)
import Text.Read (readMaybe)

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
                    if peId p > 649
                        then pure $ Left "O PokeMMO vai apenas até a Geração 5 (#649 Genesect)."
                        else pure $ Right DadosPokemonApi
                            { apiNumeroPokedex = peId p
                            , apiNome          = peName p
                            , apiTipo1         = t1
                            , apiTipo2         = t2
                            , apiGrupoOvo1     = g1
                            , apiGrupoOvo2     = g2
                            , apiSpriteUrl     = spFrontDefault (peSprites p)
                            }
                _ -> pure $ Left "Pokémon não encontrado na PokéAPI ou falha de conexão. Use o nome em inglês (ex: garchomp, charizard)."

data ListaDexResp = ListaDexResp
    { ldrResults :: [ItemDexApi]
    }

data ItemDexApi = ItemDexApi
    { idaName :: Text
    , idaUrl  :: Text
    }

instance FromJSON ListaDexResp where
    parseJSON = withObject "ListaDexResp" $ \v ->
        ListaDexResp <$> v .: "results"

instance FromJSON ItemDexApi where
    parseJSON = withObject "ItemDexApi" $ \v ->
        ItemDexApi <$> v .: "name" <*> v .: "url"

extrairIdUrl :: Text -> Maybe Int
extrairIdUrl url =
    let partes = filter (not . T.null) (T.splitOn "/" url)
    in case reverse partes of
        (ultimo:_) -> readMaybe (T.unpack ultimo)
        _          -> Nothing

buscarSugestoesDex649 :: Text -> IO [Value]
buscarSugestoesDex649 termo = do
    let url = "https://pokeapi.co/api/v2/pokemon?limit=649"
    eResp <- try (parseRequest url >>= httpJSON) :: IO (Either SomeException (Response ListaDexResp))
    case eResp of
        Left _ -> pure []
        Right resp -> do
            let itens = ldrResults (getResponseBody resp)
                formatar3 n
                    | n < 10    = "00" <> T.pack (show n)
                    | n < 100   = "0"  <> T.pack (show n)
                    | otherwise = T.pack (show n)
                matches =
                    [ object
                        [ "dex"      .= dexId
                        , "dexFmt"   .= formatar3 dexId
                        , "nome"     .= idaName item
                        , "nomeFmt"  .= T.toTitle (idaName item)
                        , "sprite2d" .= ("https://raw.githubusercontent.com/PokeAPI/sprites/master/sprites/pokemon/" <> T.pack (show dexId) <> ".png" :: Text)
                        ]
                    | item <- itens
                    , T.isInfixOf termo (T.toLower (idaName item))
                    , Just dexId <- [extrairIdUrl (idaUrl item)]
                    , dexId <= 649
                    ]
            pure (take 12 matches)

normalizarEggGroup :: Text -> Text
normalizarEggGroup g = case T.toLower (T.strip g) of
    "monster"       -> "Monster"
    "water1"        -> "Water A"
    "water2"        -> "Water B"
    "water3"        -> "Water C"
    "bug"           -> "Bug"
    "flying"        -> "Flying"
    "ground"        -> "Field"
    "fairy"         -> "Fairy"
    "plant"         -> "Plant"
    "humanshape"    -> "Humanoid"
    "mineral"       -> "Mineral"
    "indeterminate" -> "Chaos"
    "ditto"         -> "Ditto"
    "dragon"        -> "Dragon"
    "no-eggs"       -> "Cannot Breed"
    outro           -> T.toTitle outro