module Layouts.Default exposing
  ( Model
  , Msg
  , Props
  , layout
  )

import Css
import Css.Global
import Effect exposing (Effect)
import Html.Styled exposing (a, button, div, h1, main_, nav, span, text, toUnstyled)
import Html.Styled.Attributes exposing (..)
import Html.Styled.Events exposing (onClick)
import Layout exposing (Layout)
import Nav
import PlaylistNav
import Route exposing (Route)
import Route.Path
import Shared
import Shared.Model exposing (ColorPref(..))
import Shared.Msg
import Tailwind.Breakpoints exposing (..)
import Tailwind.Utilities exposing (..)
import Theme exposing (Theme)
import View exposing (View)


type alias Props =
  { title : String }


layout : Props -> Shared.Model -> Route () -> Layout () Model Msg contentMsg
layout settings sharedModel route =
  Layout.new
    { init = init
    , update = update
    , view = view settings sharedModel (activeTab route)
    , subscriptions = subscriptions
    }


activeTab : Route () -> Nav.Tab
activeTab route =
  case route.path of
    Route.Path.Playlists ->
      Nav.PlaylistsTab
    Route.Path.Playlists_PlaylistId_ _ ->
      Nav.PlaylistsTab
    Route.Path.Songs_SongId_ _ ->
      -- Songs opened from a playlist carry its rowid in the URL
      case PlaylistNav.fromQuery route.query of
        Just _ ->
          Nav.PlaylistsTab
        Nothing ->
          Nav.SongsTab
    _ ->
      Nav.SongsTab


-- MODEL
type alias Model =
  {}


init : () -> ( Model, Effect Msg )
init _ =
  ( {}
  , Effect.none
  )


-- UPDATE
type Msg
  = SetColorPref ColorPref


update : Msg -> Model -> ( Model, Effect Msg )
update msg model =
  case msg of
    SetColorPref pref ->
      ( model
      , Effect.sendSharedMsg (Shared.Msg.SetColorPref pref)
      )


subscriptions : Model -> Sub Msg
subscriptions _ =
  Sub.none


-- VIEW


colorPrefControl : Theme -> Bool -> ColorPref -> Html.Styled.Html Msg
colorPrefControl theme darkMode current =
  let
    nextPref =
      case current of
        Auto ->
          if darkMode
            then Light
            else Dark
        _ ->
          Auto

    label =
      if darkMode
        then "☀"
        else "☾"

    hint =
      case ( current, darkMode ) of
        ( Auto, True ) ->
          "Override to light mode"
        ( Auto, False ) ->
          "Override to dark mode"
        _ ->
          "Reset to system preference"
  in
  button
    [ onClick (SetColorPref nextPref)
    , title hint
    , css
        [ cursor_pointer
        , inline_block
        , w_8
        , h_8
        , rounded_full
        , border
        , border_solid
        , border_color theme.border
        , bg_color theme.bgPanel
        , text_color theme.textPrimary
        , text_lg
        , leading_none
        , Css.hover [ bg_color theme.bgRowAlt ]
        ]
    ]
    [ span [ css [ relative ] ] [ text label ] ]


view :
  Props
  -> Shared.Model
  -> Nav.Tab
  -> { toContentMsg : Msg -> mainMsg
  , content : View mainMsg
  , model : Model
  }
  -> View mainMsg
view settings sharedModel tab { toContentMsg, content } =
  let
    darkMode =
      Shared.Model.isDark sharedModel

    theme =
      Theme.fromDarkMode darkMode
  in
  { title = settings.title
  , body = [ toUnstyled <|
        main_
          [ css
              [ bg_color theme.bgPanel
              , py_12
              , px_10
              , -- The app runs edge to edge in standalone mode
              -- (see "viewport-fit=cover"), so the heading has to
              -- clear the status bar overlaying the top of the screen
              Css.property
                  "padding-top"
                  "calc(3rem + env(safe-area-inset-top))"
              , max_w_5xl
              , mx_auto
              , min_h_full
              , text_color theme.textPrimary
              , border_color theme.border
              , lg [ border_x ]
              ]
          ]
          [ Css.Global.global globalStyles
          , Css.Global.global (Theme.globalSnippets darkMode)
          , nav
              [ css [ flex, flex_col, gap_4, pb_8 ] ]
              [ div
                  [ css
                      [ flex
                      , flex_col
                      , sm [ flex_row ]
                      , items_center
                      , gap_3
                      ]
                  ]
                  [ h1
                      [ css
                          [ font_bold
                          , text_3xl
                          , mr_4
                          , inline_block
                          , text_color theme.textLink
                          , grow
                          ]
                      ]
                      [ a
                          [ href "/" ]
                          [ text "Airsequel Sheet Music" ]
                      ]
                  , Html.Styled.map toContentMsg <|
                      colorPrefControl theme darkMode sharedModel.colorPref
                  ]
              , Nav.viewTabs theme tab
              ]
          , div
              []
              (content.body
                |> List.map Html.Styled.fromUnstyled
              )
          ]
    ]
  }
