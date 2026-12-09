module GraphQLFilter exposing (buildFilterArg, gqlEscape)

import Shared.Model


{-| Escape a string for embedding in a GraphQL string literal.
-}
gqlEscape : String -> String
gqlEscape =
  String.replace "\\" "\\\\" >> String.replace "\"" "\\\""


{-| Build the GraphQL `filter` argument from the search string and the
dropdown filters. Conditions on different columns are combined with AND
by the API. The instrumentation multi-select means "song contains ALL
selected items": the view's `instrumentation_normalized` column holds
the items sorted and double-comma-delimited (e.g. `,,Guitar,,Piano,,`),
so a single `like` pattern with the selections in the same sort order
(e.g. `%,Guitar,%,Piano,%`) expresses the conjunction.
-}
buildFilterArg : Maybe String -> Shared.Model.Filters -> String
buildFilterArg searchMb filters =
  let
    eqPart column valueMb =
      valueMb
        |> Maybe.map
            (\value -> column ++ ": { eq: \"" ++ gqlEscape value ++ "\" }"
            )

    searchPart =
      searchMb
        |> Maybe.map
            (\search -> "search_text: { like: \"%"
              ++ gqlEscape (String.toLower search)
              ++ "%\" }"
            )

    instrumentationPart =
      if List.isEmpty filters.instrumentation
        then Nothing
        else Just
          ("instrumentation_normalized: { like: \"%"
            ++ (filters.instrumentation
              |> List.map String.trim
              |> List.sort
              |> List.map (\item -> "," ++ gqlEscape item ++ ",")
              |> String.join "%"
            )
            ++ "%\" }"
          )

    parts =
      List.filterMap
        identity
        [ searchPart
        , eqPart "interpreter" filters.interpreter
        , instrumentationPart
        , eqPart "key" filters.key
        , eqPart "tempo" filters.tempo
        ]
  in
  if List.isEmpty parts
    then ""
    else "filter: { " ++ String.join ", " parts ++ " }"
