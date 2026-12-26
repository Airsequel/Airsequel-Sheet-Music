module Layouts.PlayLayout exposing
  ( Alignment(..)
  , Model
  , Msg
  , Props
  , layout
  )

import Css
import Dict
import Effect exposing (Effect)
import GraphQL
import Html
import Html.Styled exposing (..)
import Html.Styled.Attributes exposing (..)
import Html.Styled.Events exposing (on, onClick)
import Html.Styled.Keyed as Keyed
import Json.Decode
import Layout exposing (Layout)
import Maybe exposing (withDefault)
import PlaylistNav exposing (PlaylistNav)
import Route exposing (Route)
import Route.Path
import Shared
import Shared.Model
import Shared.Msg
import Tailwind.Theme exposing (..)
import Tailwind.Utilities exposing (..)
import Theme
import Types.File exposing (File)
import Types.ReadDirection exposing (ReadDirection(..))
import Types.SheetSource exposing (SheetSource(..))
import Types.Song exposing (Song)
import Types.SongSettings exposing (ColorScheme(..), SongSettings)
import Utils exposing (fileContentUrl, viewGraphQLErrors, viewHttpError)
import View exposing (View)


type alias Props =
  { songId : String
  , readDirection : ReadDirection
  , songsResult : GraphQL.Response (List Song)
  }


layout : Props -> Shared.Model -> Route () -> Layout () Model Msg contentMsg
layout settings sharedModel route =
  Layout.new
    { init = init settings sharedModel
    , update = update settings sharedModel route
    , view = view settings sharedModel route
    , subscriptions = subscriptions
    }
    |> Layout.withOnUrlChanged UrlChanged


htmlIf : Bool -> Html msg -> Html msg
htmlIf check htmlVal =
  if check
    then htmlVal
    else text ""


-- MODEL
type Alignment
  = AlignTop
  | AlignCenter
  | AlignBottom


{-| Solarized colors <https://ethanschoonover.com/solarized/>
-}
sepiaColors : { fg : Css.Color, bg : Css.Color }
sepiaColors =
  { fg = Css.rgb 7 54 66
  , bg = Css.rgb 253 246 227
  }


type alias Model =
  { -- alignment : Alignment, -- TODO: Is there still a need for this?
  colorScheme : ColorScheme
  , showHeading : Maybe Bool-- Nothing = see resolveShowHeading
  , showPageNumbers : Maybe Bool-- Nothing = see resolveShowPageNumbers
  , playingAudio : Maybe Int
  , pageMaxWidth : Float-- In rem
  , centerPages : Bool
  , showDividers : Bool
  , metronomeBpm : Maybe Int-- Nothing = see resolveMetronomeBpm
  , metronomeRunning : Bool
  , pdfInfos : Dict.Dict ( String, Int ) PdfInfo-- By docKey
  , source : Maybe String-- Key of the chosen SheetSource
  , transposition : Int-- Of LilyPond files, in semitones
  , playingScore : Bool-- Whether the LilyPond file is played
  }


pageMaxWidthDefault : Float
pageMaxWidthDefault = 72


pageMaxWidthStep : Float
pageMaxWidthStep = 8


{-| LilyPond files can be transposed by up to an octave in each direction
-}
transpositionMax : Int
transpositionMax = 12


metronomeBpmFallback : Int
metronomeBpmFallback = 90


metronomeBpmStep : Int
metronomeBpmStep = 5


defaultSettings : Shared.Model -> SongSettings
defaultSettings sharedModel =
  { colorScheme =
      if Shared.Model.isDark sharedModel
        then Dark
        else Light
  , showHeading = Nothing
  , showPageNumbers = Nothing
  , pageMaxWidth = pageMaxWidthDefault
  , centerPages = True
  , showDividers = True
  , metronomeBpm = Nothing
  , source = Nothing
  , transposition = 0
  }


{-| Without an explicit user choice, the heading is only shown in the
vertical view, and not for LilyPond files, as their engraved pages
already include the title
-}
resolveShowHeading : Model -> ReadDirection -> Maybe SheetSource -> Bool
resolveShowHeading model readDirection source =
  let
    default =
      case ( readDirection, source ) of
        ( ReadHorizontal, _ ) ->
          False
        ( ReadVertical, Just (LilyPond _) ) ->
          False
        ( ReadVertical, _ ) ->
          True
  in
  model.showHeading
    |> Maybe.withDefault default


{-| Without an explicit user choice, page numbers are only shown
for songs with several pages. In the horizontal view, where 2 pages
are usually visible at once, only for songs with more than 2.
-}
resolveShowPageNumbers : Model -> ReadDirection -> Int -> Bool
resolveShowPageNumbers model readDirection numOfPages =
  let
    default =
      case readDirection of
        ReadHorizontal ->
          numOfPages > 2
        ReadVertical ->
          numOfPages > 1
  in
  model.showPageNumbers
    |> Maybe.withDefault default


{-| The tempo of the metronome and of played LilyPond files.
Without an explicit user choice, it is the one from the song's metadata,
or else the one of the shown LilyPond file (`docUrl` is its URL).
-}
resolveMetronomeBpm : Model -> Song -> Maybe String -> Int
resolveMetronomeBpm model song docUrl =
  let
    -- The tempo is the same for all transpositions, so it is already
    -- known while another one is being engraved
    fileBpm =
      model.pdfInfos
        |> Dict.toList
        |> List.filter (\( ( url, _ ), _ ) -> Just url == docUrl)
        |> List.filterMap (\( _, info ) -> info.midiBpm)
        |> List.head
  in
  [ model.metronomeBpm, Types.Song.tempoBpm song, fileBpm ]
    |> List.filterMap identity
    |> List.head
    |> Maybe.withDefault metronomeBpmFallback


toSongSettings : Model -> SongSettings
toSongSettings model =
  { colorScheme = model.colorScheme
  , showHeading = model.showHeading
  , showPageNumbers = model.showPageNumbers
  , pageMaxWidth = model.pageMaxWidth
  , centerPages = model.centerPages
  , showDividers = model.showDividers
  , metronomeBpm = model.metronomeBpm
  , source = model.source
  , transposition = model.transposition
  }


{-| Settings are stored per song *and* per reading direction,
as the two views are styled independently
-}
settingsKey : ReadDirection -> String -> String
settingsKey readDirection songId =
  case readDirection of
    ReadHorizontal ->
      "h:" ++ songId
    ReadVertical ->
      "v:" ++ songId


init : Props -> Shared.Model -> () -> ( Model, Effect Msg )
init props sharedModel _ =
  let
    settings =
      sharedModel.songSettings
        |> Dict.get (settingsKey props.readDirection props.songId)
        |> Maybe.withDefault
            (defaultSettings sharedModel)
  in
  ( { -- alignment = AlignTop,
    colorScheme = settings.colorScheme
    , showHeading = settings.showHeading
    , showPageNumbers = settings.showPageNumbers
    , playingAudio = Nothing
    , pageMaxWidth = settings.pageMaxWidth
    , centerPages = settings.centerPages
    , showDividers = settings.showDividers
    , metronomeBpm = settings.metronomeBpm
    , metronomeRunning = False
    , pdfInfos = Dict.empty
    , source = settings.source
    , transposition = settings.transposition
    , playingScore = False
    }
  , Effect.none
  )


-- UPDATE
type Msg
  = -- SetAlignment Alignment |
  SetColorScheme ColorScheme
  | SetShowHeading Bool
  | SetShowPageNumbers Bool
  | AdjustPageMaxWidth Float
  | SetCenterPages Bool
  | SetShowDividers Bool
  | SetMetronomeBpm Int
  | ToggleMetronome
  | ToggleAudio Int
  | GotPdfInfo PdfDoc PdfInfo
  | SetSource SheetSource
  | SetTransposition Int
  | TogglePlayingScore
  | ScoreEnded
  | NavigateBack
  | GoToSong Int
  | UrlChanged { from : Route (), to : Route () }


update :
  Props -> Shared.Model -> Route () -> Msg -> Model -> ( Model, Effect Msg )
update props sharedModel route msg model =
  let
    -- Apply a settings change and store it for this song
    -- and reading direction in local storage
    persist : Model -> ( Model, Effect Msg )
    persist newModel =
      ( newModel
      , Effect.sendSharedMsg
          (Shared.Msg.SetSongSettings
              (settingsKey props.readDirection props.songId)
              (toSongSettings newModel)
          )
      )
  in
  case msg of
    -- SetAlignment alignment ->
    --     ( { model | alignment = alignment }
    --     , Effect.none
    --     )
    SetColorScheme colorScheme ->
      persist { model | colorScheme = colorScheme }
    SetShowHeading val ->
      persist { model | showHeading = Just val }
    SetShowPageNumbers val ->
      persist { model | showPageNumbers = Just val }
    AdjustPageMaxWidth delta ->
      persist
        { model
          | pageMaxWidth = clamp 24 200 (model.pageMaxWidth + delta)
        }
    SetCenterPages val ->
      persist { model | centerPages = val }
    SetShowDividers val ->
      persist { model | showDividers = val }
    SetMetronomeBpm bpm ->
      persist { model | metronomeBpm = Just (clamp 20 400 bpm) }
    ToggleMetronome ->
      ( { model | metronomeRunning = not model.metronomeRunning }
      , Effect.none
      )
    ToggleAudio rowid ->
      ( { model
          | playingAudio =
              if model.playingAudio == Just rowid
                then Nothing
                else Just rowid
          , playingScore = False
        }
      , Effect.none
      )
    GotPdfInfo doc info ->
      ( { model | pdfInfos = Dict.insert (docKey doc) info model.pdfInfos }
      , Effect.none
      )
    SetSource source ->
      let
        ( newModel, saveSettings ) =
          persist
            { model
              | source = Just (Types.SheetSource.key source)
              , playingScore = False
            }
      in
      ( newModel
      , case Types.SheetSource.instrumentPart source of
          -- Also show this part of the other songs
          Just part ->
            Effect.batch
              [ saveSettings
              , Effect.sendSharedMsg (Shared.Msg.SetPreferredPart part)
              ]
          Nothing ->
            saveSettings
      )
    SetTransposition semitones ->
      persist
        { model
          | transposition = clamp -transpositionMax transpositionMax semitones
          , playingScore = False
        }
    TogglePlayingScore ->
      ( { model
          | playingScore = not model.playingScore
          , playingAudio = Nothing
        }
      , Effect.none
      )
    ScoreEnded ->
      ( { model | playingScore = False }
      , Effect.none
      )
    NavigateBack ->
      ( model
      , Effect.back
          { fallbackUrl = "/songs/"
            ++ props.songId
            ++ PlaylistNav.toQuery (PlaylistNav.fromQuery route.query)
          }
      )
    GoToSong rowid ->
      let
        params =
          { songId = String.fromInt rowid }
      in
      -- Replaces the history entry, so the back button still leaves
      -- the play view instead of going through all the played songs
      ( model
      , Effect.replaceRoute
          { path = case props.readDirection of
              ReadHorizontal ->
                Route.Path.Songs_Horizontal_SongId_ params
              ReadVertical ->
                Route.Path.Songs_Vertical_SongId_ params
          , query = route.query
          , hash = Nothing
          }
      )
    UrlChanged { from, to } ->
      -- Elm Land keeps the layout's model when switching between songs,
      -- but the settings, the playback, etc. belong to a single song
      if from.path == to.path
        then ( model, Effect.none )
        else init props sharedModel ()


subscriptions : Model -> Sub Msg
subscriptions _ =
  Sub.none


-- VIEW

{-| Page chrome (page numbers, heading, dividers, color scheme) shared
by image pages and rendered PDF pages. `showHeading` is the resolved
setting (see resolveShowHeading). `leaf` is the actual page content
(an `<img>` for images, a `<pdf-page>` canvas for PDFs).
-}
viewPageFrame :
  Song -> ReadDirection -> Model -> Bool -> Int -> Int -> Html msg -> Html msg
viewPageFrame song readDirection model showHeading numOfPages index leaf =
  let
    pageNumHeight =
      Css.rem 2

    headerHeight =
      Css.rem 5

    showPageNumbers =
      resolveShowPageNumbers model readDirection numOfPages
  in
  div
    [ id "viewImage"
    , css
        [ flex
        , flex_col
        , border_solid
        , border_color orange_500
        , p_2
        , case model.colorScheme of
          Light ->
            Css.property "" ""
          Dark ->
            Css.batch
              [ Css.property "filter" "invert(1)"
              , Css.opacity (Css.num 0.85)
              , -- A bright blue once it is inverted
              Css.property "--playback-cursor" "rgb(189 90 10 / 65%)"
              ]
          Sepia ->
            Css.property "mix-blend-mode" "multiply"
        , -- Dividers go between pages, so the last page gets none
        if model.showDividers && index < numOfPages - 1
          then case readDirection of
            ReadHorizontal ->
              border_r_2
            ReadVertical ->
              border_b_2
          else Css.batch []
        ]
    ]
    [ htmlIf showPageNumbers <|
        div
          [ css [ Css.height pageNumHeight, text_center ] ]
          [ p
              [ css [ font_sans, text_sm ] ]
              [ text <|
                  String.fromInt (index + 1)
                  ++ " / "
                  ++ String.fromInt numOfPages
              ]
          ]
    , htmlIf (showHeading && index == 0)
    <|
        div
          [ css [ Css.height headerHeight, text_center ] ]
          (if showHeading && index == 0
              then [ h2
                  [ css [ font_sans, font_medium, mb_2 ] ]
                  [ text song.name ]
              , p [] [ song.interpreter |> withDefault "" |> text ]
              ]
              else []
          )
    , div
        [ css <|
            [ relative -- The playback cursor is positioned in here
            , flex
            , flex_col -- , case model.alignment of
            --     AlignTop ->
            --         justify_start
            --     AlignCenter ->
            --         justify_center
            --     AlignBottom ->
            --         justify_end
            ]
            ++ (if (showHeading && index == 0) || showPageNumbers
                then [ Css.height <|
                    Css.calc
                      (Css.pct 100)
                      Css.minus
                      (Css.calc
                          (if showPageNumbers
                              then pageNumHeight
                              else Css.rem 0
                          )
                          Css.plus
                          (if showHeading && index == 0
                              then headerHeight
                              else Css.rem 0
                          )
                      )
                , overflow_hidden
                ]
                else [ h_full ]
            )
        ]
        [ leaf ]
    ]


viewImage :
  Song
  -> ReadDirection
  -> Model
  -> Bool
  -> String
  -> List File
  -> Int
  -> File
  -> Html msg
viewImage song readDirection model showHeading readOnlyId imageFiles index file =
  let
    numOfPages =
      List.length imageFiles

    leaf =
      img
        [ src (fileContentUrl readOnlyId file.rowid)
        , css <|
            case readDirection of
              ReadHorizontal ->
                [ block -- Prevent wide images from expanding too much
                , Css.maxWidth (Css.rem model.pageMaxWidth) -- Prevent image from losing aspect ratio
                , object_contain
                , if numOfPages > 1
                  then h_full
                  else Css.batch
                    [ max_w_full
                    , max_h_full
                    ]
                ]
              ReadVertical ->
                [ block
                , w_full
                , Css.maxWidth (Css.rem model.pageMaxWidth)
                , if model.centerPages
                  then self_center
                  else self_start
                ]
        ]
        []
  in
  viewPageFrame song readDirection model showHeading numOfPages index leaf


{-| One rendered page of a PDF, displayed exactly like an image page.
The `<pdf-page>` custom element (see interop.js) draws the page onto a
canvas; sizing is handled there from these attributes so it matches the
corresponding `<img>` styling. `index` is 0-based, PDF pages are 1-based.
-}
viewPdfPage :
  Song
  -> ReadDirection
  -> Model
  -> Bool
  -> PdfDoc
  -> Int
  -> Int
  -> Html msg
viewPdfPage song readDirection model showHeading doc numOfPages index =
  let
    leaf =
      node
        "pdf-page"
        [ attribute "url" doc.url
        , attribute "source" doc.source
        , attribute "transpose" (String.fromInt doc.transposition)
        , attribute "page" (String.fromInt (index + 1))
        , attribute "count" (String.fromInt numOfPages)
        , attribute "direction" <|
            case readDirection of
              ReadHorizontal ->
                "horizontal"
              ReadVertical ->
                "vertical"
        , attribute "max-width" (String.fromFloat model.pageMaxWidth)
        , attribute
            "center"
            (if model.centerPages
                then "true"
                else "false"
            )
        , attribute
            "multipage"
            (if numOfPages > 1
                then "true"
                else "false"
            ) -- The host generates no box of its own, so the canvas it renders
        -- participates directly in the page-frame's flex layout.
        , css [ Css.property "display" "contents" ]
        ]
        []
  in
  viewPageFrame song readDirection model showHeading numOfPages index leaf


{-| A document rendered page by page with pdf.js: a PDF file, or a
LilyPond file, which interop.js engraves to a PDF first.
`source` is "pdf" or "ly".
-}
type alias PdfDoc =
  { url : String
  , source : String
  , transposition : Int-- In semitones, always 0 for PDF files
  , kind : String-- For messages, e.g. "PDF"
  }


{-| What is known about a document once it is loaded.
`numPages` is 0 if it could not be loaded.
-}
type alias PdfInfo =
  { numPages : Int
  , midiBpm : Maybe Int-- Its own tempo, or Nothing if it cannot be played
  }


docKey : PdfDoc -> ( String, Int )
docKey doc =
  ( doc.url, doc.transposition )


{-| The controls of the play view: a sidebar to the left of the pages in
the horizontal view, a header bar above them in the vertical view.

`numOfPages` is `Nothing` while a PDF is loaded or a LilyPond file is
engraved (or if that failed). The controls that act on the pages are
disabled meanwhile, the others (e.g. to switch to another source) work.

`playableDoc` is the shown LilyPond file, if it can be played.

`playlistNav` is only set for songs opened from a playlist.
-}
viewControls :
  Shared.Model
  -> ReadDirection
  -> Model
  -> Maybe PlaylistNav
  -> String
  -> Maybe Int
  -> Maybe PdfDoc
  -> Int
  -> List SheetSource
  -> Maybe SheetSource
  -> List File
  -> Html Msg
viewControls sharedModel readDirection model playlistNav readOnlyId numOfPages playableDoc metronomeBpm sources selectedSource audioFiles =
  let
    theme =
      Theme.fromDarkMode (Shared.Model.isDark sharedModel)

    isHeaderBar =
      readDirection == ReadVertical

    colorScheme =
      model.colorScheme

    btnCss =
      Css.batch
        [ cursor_pointer
        , py_1
        , bg_color theme.sidebarBtn
        , Css.hover [ bg_color theme.sidebarBtnHover ]
        , Css.active [ bg_color theme.sidebarBtnActive ]
        , text_center
        , Css.disabled
            [ cursor_not_allowed
            , opacity_40
            , Css.hover [ bg_color theme.sidebarBtn ]
            , Css.active [ bg_color theme.sidebarBtn ]
            ] -- In the sidebar the column stretches the buttons,
        -- in the header bar they need an explicit width
        , if isHeaderBar
          then Css.batch [ w_12, flex_shrink_0 ]
          else Css.batch []
        ]

    -- For the buttons that act on the pages
    noPages =
      disabled (numOfPages == Nothing)

    showPageNumbers =
      resolveShowPageNumbers
        model
        readDirection
        (Maybe.withDefault 0 numOfPages)

    showHeading =
      resolveShowHeading model readDirection selectedSource

    -- The selection marker sits on the outer edge of the bar
    markSelectedFor : a -> a -> Css.Style
    markSelectedFor reference actual =
      if reference == actual
        then Css.batch
          [ if isHeaderBar
            then Css.batch [ border_t_4, border_t_color orange_500 ]
            else Css.batch [ border_l_4, border_l_color orange_500 ]
          , border_solid
          , bg_color theme.sidebarBtnSelected
          ]
        else Css.batch
          [ if isHeaderBar
            then border_t_4
            else border_l_4
          , border_solid
          , border_color transparent
          ]

    backButton =
      [ button
          [ css [ btnCss, markSelectedFor True False ]
          , title "Back to the previous page"
          , onClick NavigateBack
          ]
          [ text "←" ]
      ]

    -- Step through the playlist the song was opened from
    playlistButtons =
      case playlistNav of
        Just { playlist, previous, next } ->
          let
            songButton label description songId =
              button
                [ css [ btnCss, markSelectedFor True False ]
                , title (description ++ " of playlist “" ++ playlist.name ++ "”")
                , case songId of
                  Just rowid ->
                    onClick (GoToSong rowid)
                  Nothing ->
                    disabled True
                ]
                [ text label ]
          in
          [ songButton "⏮️" "Previous song" previous
          , songButton "⏭️" "Next song" next
          ]
        Nothing ->
          []

    formattingButtons =
      [ button
          [ css [ btnCss, markSelectedFor True showHeading ]
          , noPages
          , onClick (SetShowHeading (not showHeading))
          ]
          [ text "H" ]
      , button
          [ css
              [ btnCss
              , markSelectedFor True showPageNumbers
              ]
          , title "Show page numbers"
          , noPages
          , onClick (SetShowPageNumbers (not showPageNumbers))
          ]
          [ span
              [ css [ font_sans, text_xs ] ]
              [ text
                  ("1/"
                    ++ (numOfPages
                      |> Maybe.map String.fromInt
                      |> Maybe.withDefault "…"
                    )
                  )
              ]
          ]
      , button
          [ css [ btnCss, markSelectedFor True model.centerPages ]
          , title "Center pages horizontally"
          , noPages
          , onClick (SetCenterPages (not model.centerPages))
          ]
          [ text "↔" ]
      , button
          [ css [ btnCss, markSelectedFor True model.showDividers ]
          , title "Show divider lines between pages"
          , noPages
          , onClick (SetShowDividers (not model.showDividers))
          ]
          [ span
              [ css [ text_color orange_500 ] ]
              [ text "|" ]
          ]
      ]

    -- alignmentButtons =
    --     [ button
    --         [ css [ btnCss, markSelectedFor AlignTop model.alignment ]
    --         , title "Align pages at the top"
    --         , onClick (SetAlignment AlignTop)
    --         ]
    --         [ text "⬆️" ]
    --     , button
    --         [ css [ btnCss, markSelectedFor AlignCenter model.alignment ]
    --         , title "Center pages"
    --         , onClick (SetAlignment AlignCenter)
    --         ]
    --         [ text "⏺" ]
    --     , button
    --         [ css [ btnCss, markSelectedFor AlignBottom model.alignment ]
    --         , title "Align pages at the bottom"
    --         , onClick (SetAlignment AlignBottom)
    --         ]
    --         [ text "⬇️" ]
    --     ]
    iconStyle =
      Css.batch
        [ inline_block
        , w_5
        , h_5
        , rounded_full
        , border
        , border_solid
        , border_color gray_400
        , bg_color gray_100
        , text_center
        ]

    iconContent =
      [ span
          [ css [ relative, top_0_dot_5 ] ]
          [ text "♫" ]
      ]

    colorSchemeButtons =
      [ button
          [ css [ btnCss, markSelectedFor Light colorScheme ]
          , title "Light color scheme"
          , onClick (SetColorScheme Light)
          ]
          [ span
              [ css [ iconStyle, bg_color white, text_color black ] ]
              iconContent
          ]
      , button
          [ css [ btnCss, markSelectedFor Dark colorScheme ]
          , title "Dark color scheme"
          , onClick (SetColorScheme Dark)
          ]
          [ span
              [ css [ iconStyle, bg_color black, text_color white ]
              ]
              iconContent
          ]
      , button
          [ css [ btnCss, markSelectedFor Sepia colorScheme ]
          , title "Sepia color scheme"
          , onClick (SetColorScheme Sepia)
          ]
          [ span
              [ css
                  [ iconStyle
                  , Css.backgroundColor sepiaColors.bg
                  , Css.color sepiaColors.fg
                  ]
              ]
              iconContent
          ]
      ]

    pageWidthButtons =
      [ button
          [ css [ btnCss, markSelectedFor True False ]
          , title "Increase max width of pages"
          , noPages
          , onClick (AdjustPageMaxWidth pageMaxWidthStep)
          ]
          [ text "+" ]
      , button
          [ css [ btnCss, markSelectedFor True False ]
          , title "Decrease max width of pages"
          , noPages
          , onClick (AdjustPageMaxWidth -pageMaxWidthStep)
          ]
          [ text "−" ]
      ]

    -- Switch between the sources of songs with several
    -- (e.g. scanned pages and a LilyPond file, or several instrument parts)
    sourceButtons =
      if List.length sources < 2
        then []
        else List.map
          (\source -> button
              [ css
                  [ btnCss
                  , markSelectedFor
                      (Just (Types.SheetSource.key source))
                      (Maybe.map Types.SheetSource.key selectedSource)
                  ]
              , title ("Show " ++ Types.SheetSource.description source)
              , onClick (SetSource source)
              ]
              [ span
                  [ css [ font_sans, text_xs ] ]
                  [ text (Types.SheetSource.label source) ]
              ]
          )
          sources

    -- Play and transpose LilyPond files
    lilyPondButtons =
      case selectedSource of
        Just (LilyPond _) ->
          [ button
              [ css [ btnCss, markSelectedFor True model.playingScore ]
              , title <|
                  if numOfPages /= Nothing && playableDoc == Nothing
                    then "Cannot be played, as the LilyPond file has no \\midi block"
                    else "Play the score"
              , disabled (playableDoc == Nothing)
              , onClick TogglePlayingScore
              ]
              [ text
                  (if model.playingScore
                      then "⏹️"
                      else "▶️"
                  )
              ]
          , button
              [ css [ btnCss, markSelectedFor True (model.transposition /= 0) ]
              , title "Transposition in semitones (click to reset)"
              , onClick (SetTransposition 0)
              ]
              [ text "♯"
              , span
                  [ css [ font_sans, text_xs ] ]
                  [ text (" " ++ Utils.signedInt model.transposition) ]
              ]
          , button
              [ css [ btnCss, markSelectedFor True False ]
              , title "Transpose up by a semitone"
              , disabled (model.transposition >= transpositionMax)
              , onClick (SetTransposition (model.transposition + 1))
              ]
              [ text "+" ]
          , button
              [ css [ btnCss, markSelectedFor True False ]
              , title "Transpose down by a semitone"
              , disabled (model.transposition <= -transpositionMax)
              , onClick (SetTransposition (model.transposition - 1))
              ]
              [ text "−" ]
          , -- Hidden element that plays the score while it is mounted
          case ( model.playingScore, playableDoc ) of
            ( True, Just doc ) ->
              node
                "midi-player"
                [ attribute "url" doc.url
                , attribute "source" doc.source
                , attribute "transpose" (String.fromInt doc.transposition)
                , attribute "bpm" (String.fromInt metronomeBpm)
                , on "ended" (Json.Decode.succeed ScoreEnded)
                , css [ Css.display Css.none ]
                ]
                []
            _ ->
              text ""
          ]
        _ ->
          []

    metronomeControls =
      [ button
          [ css [ btnCss, markSelectedFor True model.metronomeRunning ]
          , title
              ("Start/stop metronome ("
                ++ String.fromInt metronomeBpm
                ++ " bpm)"
              )
          , onClick ToggleMetronome
          ]
          [ text "◭"
          , span
              [ css [ font_sans, text_xs ] ]
              [ text (" " ++ String.fromInt metronomeBpm) ]
          ]
      , button
          [ css [ btnCss, markSelectedFor True False ]
          , title "Increase tempo of metronome and score"
          , onClick (SetMetronomeBpm (metronomeBpm + metronomeBpmStep))
          ]
          [ text "+" ]
      , button
          [ css [ btnCss, markSelectedFor True False ]
          , title "Decrease tempo of metronome and score"
          , onClick (SetMetronomeBpm (metronomeBpm - metronomeBpmStep))
          ]
          [ text "−" ]
      , htmlIf model.metronomeRunning <|
          -- Hidden element that produces the clicks. Mounting it starts
          -- the metronome, unmounting it (toggle off or leaving the
          -- page) stops it.
          node
            "metronome-player"
            [ attribute "bpm" (String.fromInt metronomeBpm)
            , css [ Css.display Css.none ]
            ]
            []
      ]

    audioButton index file =
      let
        label =
          case file.name of
            Just name ->
              if String.trim name == ""
                then "Audio " ++ String.fromInt (index + 1)
                else name
            Nothing ->
              "Audio " ++ String.fromInt (index + 1)
      in
      button
        [ css [ btnCss, markSelectedFor (Just file.rowid) model.playingAudio ]
        , title label
        , onClick (ToggleAudio file.rowid)
        ]
        [ text
            (if model.playingAudio == Just file.rowid
                then "⏹️"
                else "▶️"
            )
        ]

    -- Hidden element that actually plays the selected track. Keyed on the
    -- rowid so switching tracks remounts it (restarting playback); clearing
    -- playingAudio unmounts it and stops playback.
    audioPlayer rowid =
      Keyed.node
        "div"
        [ css [ Css.display Css.none ] ]
        [ ( String.fromInt rowid
        , audio
            [ src (fileContentUrl readOnlyId rowid)
            , autoplay True
            ]
            []
        )
        ]

    audioControls =
      case audioFiles of
        [] ->
          []
        _ ->
          List.indexedMap audioButton audioFiles
          ++ [ model.playingAudio
            |> Maybe.map audioPlayer
            |> Maybe.withDefault (text "")
          ]

    -- In the header bar a group moves to the next line as a whole.
    -- Only one that is wider than the whole bar is wrapped itself.
    viewGroup buttons =
      div
        [ css
            [ flex
            , if isHeaderBar
              then Css.batch [ flex_row, flex_wrap, items_stretch ]
              else flex_col
            , gap_0_dot_5
            ]
        ]
        buttons

    groups =
      [ backButton
      , playlistButtons
      , sourceButtons
      , lilyPondButtons
      , formattingButtons -- , alignmentButtons
      , colorSchemeButtons
      , pageWidthButtons
      , metronomeControls
      , audioControls
      ]
        |> List.filter (not << List.isEmpty)
        |> List.map viewGroup
  in
  div
    [ css
        [ flex
        , flex_shrink_0
        , bg_color theme.sidebarBg
        , -- In standalone mode the pages run underneath the status bar
        -- to gain every last pixel, but the controls must stay clear
        -- of it to remain readable and tappable
        Css.property "padding-top" "env(safe-area-inset-top)"
        , if isHeaderBar
          then Css.batch
            [ flex_row
            , flex_wrap
            , w_full
            , items_stretch
            , gap_x_4
            , gap_y_0_dot_5
            ]
          else Css.batch
            [ flex_col
            , w_12
            , h_full
            , align_top
            , gap_y_0_dot_5
            ]
        ]
    ]
    (if isHeaderBar
        then groups
        else
          -- Unlike a gap, these spacers shrink if the sidebar is too low
          List.intersperse (div [ css [ h_3 ] ] []) groups
    )


viewSong :
  Shared.Model
  -> ReadDirection
  -> Model
  -> Maybe PlaylistNav
  -> String
  -> Song
  -> Html Msg
viewSong sharedModel readDirection model playlistNav readOnlyId song =
  let
    sources : List SheetSource
    sources =
      Types.SheetSource.fromFiles song.files

    selectedSource : Maybe SheetSource
    selectedSource =
      Types.SheetSource.select
        { sourceKey = model.source
        , preferredPart = sharedModel.preferredPart
        }
        sources

    showHeading : Bool
    showHeading =
      resolveShowHeading model readDirection selectedSource

    selectedDocUrl : Maybe String
    selectedDocUrl =
      case selectedSource of
        Just (LilyPond file) ->
          Just (fileContentUrl readOnlyId file.rowid)
        _ ->
          Nothing

    divImages : List (Html Msg) -> Html Msg
    divImages content =
      div
        [ id "divImages"
        , css
            [ whitespace_nowrap
            , flex
            , case readDirection of
              ReadHorizontal ->
                Css.batch
                  [ flex_row -- , case model.alignment of
                  --     AlignTop ->
                  --         self_start
                  --     AlignCenter ->
                  --         self_center
                  --     AlignBottom ->
                  --         self_end
                  ]
              ReadVertical ->
                flex_col -- In the vertical view the pages sit below the header
            -- bar and their height is determined by their content
            , case readDirection of
              ReadHorizontal ->
                h_full
              ReadVertical ->
                Css.batch []
            ]
        ]
        content

    divCenter : List (Html msg) -> Html msg
    divCenter content =
      div
        [ css [ text_center, font_sans, pt_8 ] ]
        content

    controls : Maybe Int -> Maybe PdfDoc -> Html Msg
    controls numOfPages playableDoc =
      viewControls
        sharedModel
        readDirection
        model
        playlistNav
        readOnlyId
        numOfPages
        playableDoc
        (resolveMetronomeBpm model song selectedDocUrl)
        sources
        selectedSource
        (List.filter Types.File.isAudio song.files)

    -- Arrange already-rendered pages: in the horizontal view alongside
    -- the sidebar, in the vertical view as a stack below the header bar.
    -- Shared by image pages and rendered PDF pages. Without a number
    -- of pages (PDF still loading, or failed to load), `pages` is a
    -- message instead.
    arrangePages : Maybe Int -> Maybe PdfDoc -> List (Html Msg) -> Html Msg
    arrangePages numOfPages playableDoc pages =
      case readDirection of
        ReadHorizontal ->
          divImages
            [ controls numOfPages playableDoc
            , div
                [ css <|
                    [ flex, flex_row, h_full ]-- Auto margins center the pages when they are
                    -- narrower than the viewport and collapse to 0
                    -- when they overflow, so scrolling still works
                    ++ (if model.centerPages
                        then [ mx_auto ]
                        else []
                    )
                ]
                pages
            ]
        ReadVertical ->
          div
            [ css [ flex, flex_col ] ]
            [ controls numOfPages playableDoc
            , divImages pages
            ]

    -- Hidden element that loads the PDF and reports its PdfInfo, so
    -- Elm can mount one <pdf-page> per page (see interop.js).
    pdfDocLoader : PdfDoc -> Html Msg
    pdfDocLoader doc =
      node
        "pdf-doc"
        [ attribute "url" doc.url
        , attribute "source" doc.source
        , attribute "transpose" (String.fromInt doc.transposition)
        , on "numpages" <|
            Json.Decode.map
              (GotPdfInfo doc)
              (Json.Decode.map2
                  PdfInfo
                  (Json.Decode.at [ "detail", "numPages" ] Json.Decode.int)
                  (Json.Decode.at
                      [ "detail", "midiBpm" ]
                      (Json.Decode.nullable Json.Decode.int)
                  )
              )
        , css [ Css.property "display" "none" ]
        ]
        []

    viewPdfDoc : PdfDoc -> String -> Html Msg
    viewPdfDoc doc loadingMessage =
      case Dict.get (docKey doc) model.pdfInfos of
        -- The controls are shown right away (with the ones that act on
        -- the pages disabled), e.g. to switch to another source while
        -- a LilyPond file is being engraved
        Nothing ->
          div
            [ css [ h_full ] ]
            [ pdfDocLoader doc
            , arrangePages Nothing Nothing [ divCenter [ text loadingMessage ] ]
            ]
        Just { numPages, midiBpm } ->
          div
            [ css [ h_full ] ]
            [ pdfDocLoader doc
            , if numPages == 0
              then arrangePages
                Nothing
                Nothing
                [ divCenter [ text <| "Could not load " ++ doc.kind ] ]
              else arrangePages
                (Just numPages)
                (Maybe.map (\_ -> doc) midiBpm)
                (List.range 0 (numPages - 1)
                  |> List.map
                      (viewPdfPage song readDirection model showHeading doc numPages)
                )
            ]

    pdfDoc : String -> Int -> String -> File -> PdfDoc
    pdfDoc source transposition kind file =
      { url = fileContentUrl readOnlyId file.rowid
      , source = source
      , transposition = transposition
      , kind = kind
      }
  in
  case selectedSource of
    Just (Images _ imageFiles) ->
      arrangePages (Just (List.length imageFiles)) Nothing <|
        (imageFiles
          |> List.indexedMap
              (viewImage song readDirection model showHeading readOnlyId imageFiles)
        )
    Just (Pdf file) ->
      viewPdfDoc (pdfDoc "pdf" 0 "PDF" file) "Loading PDF …"
    Just (LilyPond file) ->
      viewPdfDoc
        (pdfDoc "ly" model.transposition "LilyPond file" file)
        "Engraving LilyPond file …"
    Nothing ->
      -- With controls, to be able to get to the next song of the playlist
      arrangePages Nothing Nothing [ divCenter [ text "No files" ] ]


viewPages : Props -> Shared.Model -> Route () -> Model -> Song -> Html Msg
viewPages settings sharedModel route model song =
  let
    playlistNav =
      PlaylistNav.playlistNav
        sharedModel.playlistsResult
        route.query
        settings.songId

    readOnlyId =
      sharedModel.readonlyId
        |> Maybe.withDefault ""
  in
  div
    (css
        [ case settings.readDirection of
          ReadHorizontal ->
            h_full
          ReadVertical ->
            w_full
        , case model.colorScheme of
          Light ->
            bg_color white
          Dark ->
            bg_color black
          Sepia ->
            Css.backgroundColor sepiaColors.bg -- Make bg color cover the whole page:
        , overflow_scroll
        ]
        :: (case settings.readDirection of
            ReadHorizontal ->
              [ attribute "data-scroll-direction" "horizontal" ]
            ReadVertical ->
              []
        )
    )
    [ viewSong
        sharedModel
        settings.readDirection
        model
        playlistNav
        readOnlyId
        song
    ]


view :
  Props
  -> Shared.Model
  -> Route ()
  -> { toContentMsg : Msg -> mainMsg
  , content : View mainMsg
  , model : Model
  }
  -> View mainMsg
view settings sharedModel route { toContentMsg, model } =
  case settings.songsResult of
    Ok gqlRes ->
      case gqlRes.data of
        Just songs ->
          case songs.root of
            song :: _ ->
              { title = song.name ++ " | Play View"
              , body = [ toUnstyled <|
                    (viewPages settings sharedModel route model song
                      |> Html.Styled.map toContentMsg
                    )
                ]
              }
            _ ->
              { title = "Song not found"
              , body = [ Html.text "Song not found" ]
              }
        Nothing ->
          case ( gqlRes.errors, sharedModel.readonlyId ) of
            ( Just errors, _ ) ->
              { title = "Error"
              , body = [ toUnstyled <| viewGraphQLErrors errors ]
              }
            ( Nothing, Nothing ) ->
              { title = "No Read-Only ID"
              , body = [ toUnstyled <|
                    div
                      [ css [ text_center, font_sans, pt_8 ] ]
                      [ text <|
                          "No read-only ID is set. "
                          ++ "Open the home page and enter "
                          ++ "your database's read-only ID."
                      ]
                ]
              }
            _ ->
              { title = "Loading …"
              , body = [ toUnstyled <|
                    div
                      [ css [ text_center, font_sans, pt_8 ] ]
                      [ text "Loading …" ]
                ]
              }
    Err httpError ->
      { title = "Error"
      , body = [ toUnstyled <| viewHttpError httpError ]
      }
