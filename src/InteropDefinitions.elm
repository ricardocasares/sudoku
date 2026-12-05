module InteropDefinitions exposing (Flags, FromElm(..), Theme(..), ToElm(..), interop)

import TsJson.Codec as Codec
import TsJson.Decode as D
import TsJson.Encode as E


type Theme
    = System
    | Light
    | Dark


themeCodec : Codec.Codec Theme
themeCodec =
    Codec.stringUnion [ ( "system", System ), ( "light", Light ), ( "dark", Dark ) ]


type alias Flags =
    { seed : Int, saved : Maybe String, theme : Theme }


type FromElm
    = SaveGame String
    | SetTheme Theme


type ToElm
    = StorageError String


interop =
    { flags =
        D.map3 (\seed saved theme -> Flags seed saved (Maybe.withDefault System theme))
            (D.field "seed" D.int)
            (D.field "saved" (D.nullable D.string))
            (D.optionalField "theme" (Codec.decoder themeCodec))
    , fromElm = E.union (\save setTheme value -> case value of
            SaveGame state -> save state
            SetTheme theme -> setTheme theme
        )
        |> E.variantTagged "SaveGame" E.string
        |> E.variantTagged "SetTheme" (Codec.encoder themeCodec)
        |> E.buildUnion
    , toElm = D.discriminatedUnion "tag"
        [ ( "StorageError", D.map StorageError (D.field "message" D.string) ) ]
    }
