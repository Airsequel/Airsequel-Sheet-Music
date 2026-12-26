module PlaylistNav exposing
  ( PlaylistNav
  , fromQuery
  , playlistNav
  , toQuery
  )

{-| Stepping through the songs of a playlist. Songs opened from a playlist
carry its rowid in the URL (`/songs/12?playlist=3`), so their pages know
which songs come before and after them, even after a reload.

@docs PlaylistNav, playlistNav
@docs fromQuery, toQuery

-}

import Dict exposing (Dict)
import GraphQL
import Types.Playlist exposing (Playlist)


{-| Where a song is located in a playlist.
`previous` and `next` are the rowids of the neighboring songs.
-}
type alias PlaylistNav =
  { playlist : Playlist
  , previous : Maybe Int
  , next : Maybe Int
  }


queryKey : String
queryKey = "playlist"


{-| The query string for links to songs, including the leading "?".
Empty for songs that are not opened from a playlist.
-}
toQuery : Maybe Int -> String
toQuery playlistId =
  case playlistId of
    Just rowid ->
      "?" ++ queryKey ++ "=" ++ String.fromInt rowid
    Nothing ->
      ""


{-| The rowid of the playlist from the query parameters of a route.
-}
fromQuery : Dict String String -> Maybe Int
fromQuery query =
  query
    |> Dict.get queryKey
    |> Maybe.andThen String.toInt


{-| `Nothing` if the song was not opened from a playlist, if it is not
part of it (anymore), or while the playlists are still being loaded.

Songs are identified by their rowid only, so a song that is included
several times counts as being at its first position. Otherwise, one would
be sent back there from the later ones and never reach the end.
-}
playlistNav :
  GraphQL.Response (List Playlist)
  -> Dict String String
  -> String
  -> Maybe PlaylistNav
playlistNav playlistsResult query songId =
  let
    playlists =
      playlistsResult
        |> Result.toMaybe
        |> Maybe.andThen .data
        |> Maybe.map .root
        |> Maybe.withDefault []

    findPlaylist playlistId =
      playlists
        |> List.filter (\playlist -> playlist.rowid == playlistId)
        |> List.head

    locate playlist =
      String.toInt songId
        |> Maybe.andThen
            (\rowid -> findNeighbors rowid Nothing (unique playlist.songIds))
        |> Maybe.map
            (\( previous, next ) -> { playlist = playlist
              , previous = previous
              , next = next
              }
            )
  in
  fromQuery query
    |> Maybe.andThen findPlaylist
    |> Maybe.andThen locate


{-| Keep only the first occurrence of each element
-}
unique : List Int -> List Int
unique =
  List.foldl
    (\item seen ->
        if List.member item seen
          then seen
          else item :: seen
    )
    []
  >> List.reverse


{-| The elements before and after the given one,
or `Nothing` if the list does not contain it
-}
findNeighbors : Int -> Maybe Int -> List Int -> Maybe ( Maybe Int, Maybe Int )
findNeighbors item previous list =
  case list of
    [] ->
      Nothing
    first :: rest ->
      if first == item
        then Just ( previous, List.head rest )
        else findNeighbors item (Just first) rest
