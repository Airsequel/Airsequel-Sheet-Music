module Utils exposing
  ( addStarIf
  , arrowIconVert
  , columnFileUrl
  , fileContentUrl
  , host
  , signedInt
  , viewGraphQLErrors
  , viewHttpError
  )

import Css
import GraphQL
import Html.Styled exposing (..)
import Html.Styled.Attributes exposing (..)
import Http exposing (Error(..))
import Svg.Styled as Svg
import Svg.Styled.Attributes exposing (d, fill, viewBox)
import Tailwind.Theme exposing (..)
import Tailwind.Utilities exposing (..)


{-| With an explicit sign, unless it is 0 (e.g. "+2", "−3", "0")
-}
signedInt : Int -> String
signedInt int =
  if int > 0
    then "+" ++ String.fromInt int
    else
      if int < 0
        then "−" ++ String.fromInt (abs int)
        else "0"


host : String
host =
  "https://www.airsequel.com"


{-| URL of a blob-file cell in Airsequel's file storage, keyed by
table, column, and rowid. Built from the 16-char read-only ID so the
URL is publicly accessible (the URL GraphQL returns embeds the private
database ID instead and only works when authenticated).
-}
columnFileUrl : String -> String -> String -> Int -> String
columnFileUrl readOnlyId table column rowid =
  host
  ++ "/readonly/"
  ++ readOnlyId
  ++ "/tables/"
  ++ table
  ++ "/columns/"
  ++ column
  ++ "/files/rowid/"
  ++ String.fromInt rowid


{-| URL of a file's content (blob) in Airsequel's file storage.
-}
fileContentUrl : String -> Int -> String
fileContentUrl readOnlyId rowid =
  columnFileUrl readOnlyId "files" "content" rowid


viewHttpError : Http.Error -> Html msg
viewHttpError error =
  let
    errorWrapper txt =
      pre [ css [ p_8, text_color red_800 ] ] [ text txt ]
  in
  case error of
    NetworkError ->
      errorWrapper <| "Network Error"
    Timeout ->
      errorWrapper <| "Timeout"
    BadStatus response ->
      errorWrapper <| ("BadStatus: " ++ String.fromInt response)
    BadBody response ->
      errorWrapper <| "BadPayload: " ++ response
    BadUrl url ->
      errorWrapper <| ("BadUrl: " ++ url)


{-| GraphQL-level errors arrive with HTTP 200 and `data: null`.
Without this they would be indistinguishable from a pending request.
-}
viewGraphQLErrors : List GraphQL.Error -> Html msg
viewGraphQLErrors errors =
  pre
    [ css [ p_8, text_color red_800, whitespace_pre_wrap ] ]
    [ text <|
        "GraphQL Errors:\n\n"
        ++ (errors
          |> List.map .message
          |> String.join "\n"
        )
    ]


arrowIconVert : List Css.Style -> Html msg
arrowIconVert styles =
  Svg.svg
    [ viewBox "0 0 24 24"
    , fill "currentColor"
    , css <| [ block, w_full, h_full ] ++ styles
    ]
    [ Svg.path
        [ d <|
            "M13 6.99h3L12 3 8 6.99h3v10.02"
            ++ "H8L12 21l4-3.99h-3z"
        ]
        []
    ]


addStarIf : Bool -> String
addStarIf condition =
  if condition
    then "⭐️ "
    else ""
