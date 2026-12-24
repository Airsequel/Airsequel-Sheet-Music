module Types.SongSettings exposing
  ( ColorScheme(..)
  , SongSettings
  , dictDecoder
  , encodeDict
  )

import Dict exposing (Dict)
import Json.Decode as JD exposing (Decoder)
import Json.Decode.Pipeline as JDP
import Json.Encode as JE


type ColorScheme
  = Light
  | Dark
  | Sepia


{-| Settings of the play view's control bar, stored in local storage
under the `songSettings` key, keyed by reading direction and song
(e.g. "h:42" for the horizontal view of song 42), as both views
are styled independently.

`showHeading` and `showPageNumbers` are `Nothing` as long as the user
never toggled them, as their defaults depend on the shown sheet source
and its number of pages.

`metronomeBpm` is `Nothing` as long as the user never adjusted it,
so the tempo from the song's metadata can be used once it is loaded.

`source` is the key of the shown sheet source (see Types.SheetSource)
for songs with several (e.g. scanned pages and a LilyPond file).
`Nothing` as long as the user never chose one.

`transposition` is the number of semitones by which LilyPond files
are transposed.
-}
type alias SongSettings =
  { colorScheme : ColorScheme
  , showHeading : Maybe Bool
  , showPageNumbers : Maybe Bool
  , pageMaxWidth : Float
  , centerPages : Bool
  , showDividers : Bool
  , metronomeBpm : Maybe Int
  , source : Maybe String
  , transposition : Int
  }


colorSchemeToString : ColorScheme -> String
colorSchemeToString scheme =
  case scheme of
    Light ->
      "light"
    Dark ->
      "dark"
    Sepia ->
      "sepia"


colorSchemeFromString : String -> ColorScheme
colorSchemeFromString str =
  case str of
    "dark" ->
      Dark
    "sepia" ->
      Sepia
    _ ->
      Light


decoder : Decoder SongSettings
decoder =
  JD.map8
    SongSettings
    (JD.field "colorScheme" JD.string |> JD.map colorSchemeFromString)
    (JD.field "showHeading" (JD.nullable JD.bool))
    (JD.field "showPageNumbers" (JD.nullable JD.bool))
    (JD.field "pageMaxWidth" JD.float)
    (JD.field "centerPages" JD.bool)
    (JD.field "showDividers" JD.bool)
    -- Settings stored before the metronome existed lack this field
    (JD.oneOf
        [ JD.field "metronomeBpm" (JD.nullable JD.int)
        , JD.succeed Nothing
        ]
    )
    -- Settings stored before songs could have several sources lack it
    (JD.oneOf
        [ JD.field "source" (JD.nullable JD.string)
        , JD.succeed Nothing
        ]
    )-- Settings stored before LilyPond files could be transposed lack it
    |> JDP.optional "transposition" JD.int 0


{-| Version of the stored settings. Version 1 had no `version` field.
-}
currentVersion : Int
currentVersion = 2


{-| Version 1 stored the defaults of `showHeading` and `showPageNumbers`
like choices of the user whenever any setting was changed.
Values that equal those defaults are therefore not taken as a choice.
-}
migrate : Int -> String -> SongSettings -> SongSettings
migrate version key settings =
  if version >= currentVersion
    then settings
    else
      let
        isVertical =
          String.startsWith "v:" key

        unlessDefault default value =
          if value == Just default
            then Nothing
            else value
      in
      { settings
        | showHeading = unlessDefault isVertical settings.showHeading
        , showPageNumbers =
            if isVertical
              then unlessDefault True settings.showPageNumbers
              else settings.showPageNumbers
      }


dictDecoder : Decoder (Dict String SongSettings)
dictDecoder =
  JD.map2
    Tuple.pair
    (JD.oneOf [ JD.field "version" JD.int, JD.succeed 1 ])
    decoder
    |> JD.dict
    |> JD.map
        (Dict.map (\key ( version, settings ) -> migrate version key settings))


encode : SongSettings -> JE.Value
encode settings =
  JE.object
    [ ( "version", JE.int currentVersion )
    , ( "colorScheme", JE.string (colorSchemeToString settings.colorScheme) )
    , ( "showHeading"
    , settings.showHeading
        |> Maybe.map JE.bool
        |> Maybe.withDefault JE.null
    )
    , ( "showPageNumbers"
    , settings.showPageNumbers
        |> Maybe.map JE.bool
        |> Maybe.withDefault JE.null
    )
    , ( "pageMaxWidth", JE.float settings.pageMaxWidth )
    , ( "centerPages", JE.bool settings.centerPages )
    , ( "showDividers", JE.bool settings.showDividers )
    , ( "metronomeBpm"
    , settings.metronomeBpm
        |> Maybe.map JE.int
        |> Maybe.withDefault JE.null
    )
    , ( "source"
    , settings.source
        |> Maybe.map JE.string
        |> Maybe.withDefault JE.null
    )
    , ( "transposition", JE.int settings.transposition )
    ]


encodeDict : Dict String SongSettings -> JE.Value
encodeDict =
  JE.dict identity encode
