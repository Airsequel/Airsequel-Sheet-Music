module GraphQLFilterTest exposing (suite)

import Expect
import GraphQLFilter exposing (buildFilterArg, gqlEscape)
import Shared.Model exposing (emptyFilters)
import Test exposing (Test, describe, test)


suite : Test
suite =
  describe
    "GraphQLFilter"
    [ describe
        "gqlEscape"
        [ test "escapes quotes" <|
            \_ -> gqlEscape "say \"hi\""
              |> Expect.equal "say \\\"hi\\\""
        , test "escapes backslashes before quotes" <|
            \_ -> gqlEscape "a\\\"b"
              |> Expect.equal "a\\\\\\\"b"
        , test "leaves plain text untouched" <|
            \_ -> gqlEscape "Für Elise" |> Expect.equal "Für Elise"
        ]
    , describe
        "buildFilterArg"
        [ test "is empty without search and filters" <|
            \_ -> buildFilterArg Nothing emptyFilters |> Expect.equal ""
        , test "lowercases the search term" <|
            \_ -> buildFilterArg (Just "Bach") emptyFilters
              |> Expect.equal "filter: { search_text: { like: \"%bach%\" } }"
        , test "uses eq for dropdown filters" <|
            \_ -> buildFilterArg
              Nothing
              { emptyFilters | key = Just "C Major", tempo = Just "120" }
              |> Expect.equal
                  "filter: { key: { eq: \"C Major\" }, tempo: { eq: \"120\" } }"
        , test "sorts and trims instrumentation into one like pattern" <|
            \_ -> buildFilterArg
              Nothing
              { emptyFilters | instrumentation = [ " Piano", "Guitar " ] }
              |> Expect.equal
                  ("filter: { instrumentation_normalized: "
                    ++ "{ like: \"%,Guitar,%,Piano,%\" } }"
                  )
        , test "combines all parts in a fixed order" <|
            \_ -> buildFilterArg
              (Just "x")
              { interpreter = Just "Me"
              , instrumentation = [ "Voice" ]
              , key = Just "D"
              , tempo = Just "60"
              }
              |> Expect.equal
                  ("filter: { search_text: { like: \"%x%\" }, "
                    ++ "interpreter: { eq: \"Me\" }, "
                    ++ "instrumentation_normalized: { like: \"%,Voice,%\" }, "
                    ++ "key: { eq: \"D\" }, "
                    ++ "tempo: { eq: \"60\" } }"
                  )
        , test "escapes user input" <|
            \_ -> buildFilterArg (Just "\"") emptyFilters
              |> Expect.equal "filter: { search_text: { like: \"%\\\"%\" } }"
        ]
    ]
