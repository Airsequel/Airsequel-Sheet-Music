port module Effect exposing
  ( Effect(..)
  , none
  , batch
  , sendCmd
  , sendMsg
  , pushRoute
  , replaceRoute
  , back
  , loadExternalUrl
  , clearReadonlyId
  , saveReadonlyId
  , saveColorPref
  , savePreferredPart
  , saveSongSettings
  , sendSharedMsg
  , map
  , toCmd
  )

{-|

@docs Effect
@docs none, batch
@docs sendCmd, sendMsg, sendSharedMsg
@docs pushRoute, replaceRoute, back, loadExternalUrl
@docs clearReadonlyId, saveReadonlyId, saveColorPref
@docs savePreferredPart, saveSongSettings

@docs map, toCmd

-}

import Browser.Navigation
import Dict exposing (Dict)
import Json.Encode
import Route
import Route.Path
import Shared.Model
import Shared.Msg
import Task
import Types.SongSettings exposing (SongSettings)
import Url exposing (Url)


type Effect msg
  = -- BASICS
  None
  | Batch (List (Effect msg))
  | SendCmd (Cmd msg) -- ROUTING
  | PushUrl String
  | ReplaceUrl String
  | NavigateBack { fallbackUrl : String }
  | LoadExternalUrl String -- SHARED
  | SendSharedMsg Shared.Msg.Msg
  | SendToLocalStorage { key : String, value : Json.Encode.Value }


port sendToLocalStorage :
  { key : String
  , value : Json.Encode.Value
  }
  -> Cmd msg


port navigateBack : { fallbackUrl : String } -> Cmd msg


saveReadonlyId : String -> Effect msg
saveReadonlyId readonlyId =
  SendToLocalStorage
    { key = "readonlyId"
    , value = Json.Encode.string readonlyId
    }


clearReadonlyId : Effect msg
clearReadonlyId =
  SendToLocalStorage
    { key = "readonlyId"
    , value = Json.Encode.null
    }


saveColorPref : String -> Effect msg
saveColorPref pref =
  SendToLocalStorage
    { key = "colorPref"
    , value = Json.Encode.string pref
    }


savePreferredPart : String -> Effect msg
savePreferredPart part =
  SendToLocalStorage
    { key = "preferredPart"
    , value = Json.Encode.string part
    }


saveSongSettings : Dict String SongSettings -> Effect msg
saveSongSettings songSettings =
  SendToLocalStorage
    { key = "songSettings"
    , value = Types.SongSettings.encodeDict songSettings
    }


-- BASICS

{-| Don't send any effect.
-}
none : Effect msg
none =
  None


{-| Send multiple effects at once.
-}
batch : List (Effect msg) -> Effect msg
batch =
  Batch


{-| Send a normal `Cmd msg` as an effect, something like `Http.get` or `Random.generate`.
-}
sendCmd : Cmd msg -> Effect msg
sendCmd =
  SendCmd


{-| Send a message as an effect. Useful when emitting events from UI components.
-}
sendMsg : msg -> Effect msg
sendMsg msg =
  Task.succeed msg
    |> Task.perform identity
    |> SendCmd


{-| Dispatch a message to the shared update function from any page or layout.
-}
sendSharedMsg : Shared.Msg.Msg -> Effect msg
sendSharedMsg =
  SendSharedMsg


-- ROUTING

{-| Set the new route, and make the back button go back to the current route.
-}
pushRoute :
  { path : Route.Path.Path
  , query : Dict String String
  , hash : Maybe String
  }
  -> Effect msg
pushRoute route =
  PushUrl (Route.toString route)


{-| Set the new route, but replace the previous one, so clicking the back
button **won't** go back to the previous route.
-}
replaceRoute :
  { path : Route.Path.Path
  , query : Dict String String
  , hash : Maybe String
  }
  -> Effect msg
replaceRoute route =
  ReplaceUrl (Route.toString route)


{-| Return to the previously visited page, whatever it was.
Pages opened directly (e.g. via a shared link) have nothing to go back to,
so they are sent to `fallbackUrl` instead.
-}
back : { fallbackUrl : String } -> Effect msg
back =
  NavigateBack


{-| Redirect users to a new URL, somewhere external your web application.
-}
loadExternalUrl : String -> Effect msg
loadExternalUrl =
  LoadExternalUrl


-- INTERNALS

{-| Elm Land depends on this function to connect pages and layouts
together into the overall app.
-}
map : (msg1 -> msg2) -> Effect msg1 -> Effect msg2
map fn effect =
  case effect of
    None ->
      None
    Batch list ->
      Batch (List.map (map fn) list)
    SendCmd cmd ->
      SendCmd (Cmd.map fn cmd)
    PushUrl url ->
      PushUrl url
    ReplaceUrl url ->
      ReplaceUrl url
    NavigateBack options ->
      NavigateBack options
    LoadExternalUrl url ->
      LoadExternalUrl url
    SendSharedMsg sharedMsg ->
      SendSharedMsg sharedMsg
    SendToLocalStorage value ->
      SendToLocalStorage value


{-| Elm Land depends on this function to perform your effects.
-}
toCmd :
  { key : Browser.Navigation.Key
  , url : Url
  , shared : Shared.Model.Model
  , fromSharedMsg : Shared.Msg.Msg -> msg
  , batch : List msg -> msg
  , toCmd : msg -> Cmd msg
  }
  -> Effect msg
  -> Cmd msg
toCmd options effect =
  case effect of
    None ->
      Cmd.none
    Batch list ->
      Cmd.batch (List.map (toCmd options) list)
    SendCmd cmd ->
      cmd
    PushUrl url ->
      Browser.Navigation.pushUrl options.key url
    ReplaceUrl url ->
      Browser.Navigation.replaceUrl options.key url
    NavigateBack backOptions ->
      navigateBack backOptions
    LoadExternalUrl url ->
      Browser.Navigation.load url
    SendSharedMsg sharedMsg ->
      Task.succeed sharedMsg
        |> Task.perform options.fromSharedMsg
    SendToLocalStorage value ->
      sendToLocalStorage value
