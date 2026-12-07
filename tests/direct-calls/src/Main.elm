port module Main exposing (main)

{-| Calls that the compiler should emit without A2..A9: to kernel functions,
and to top-level aliases of functions and constructors. Each entry of
`results` names its case; run.mjs checks both the values and the generated
JavaScript.
-}

import Html
import Json.Decode as Decode


port report : List String -> Cmd msg


{-| Two constructors, so that a value built under the wrong tag is not equal
to the right one: in dev mode `==` compares tags by name.
-}
type Shape
    = Rect Int Int
    | Square Int


{-| An alias of a constructor.
-}
rect : Int -> Int -> Shape
rect =
    Rect


area : Shape -> Int
area shape =
    case shape of
        Rect w h ->
            w * h

        Square side ->
            side * side


add3 : Int -> Int -> Int -> Int
add3 a b c =
    a * 100 + b * 10 + c


{-| An alias of an Elm function.
-}
plus3 : Int -> Int -> Int -> Int
plus3 =
    add3


{-| An alias of an alias.
-}
plusAgain : Int -> Int -> Int -> Int
plusAgain =
    plus3


{-| A function of one parameter by its definition, returning a function.
-}
adder : Int -> Int -> Int
adder a =
    \b -> a + b


addAlias : Int -> Int -> Int
addAlias =
    adder


{-| An alias of a kernel alias.
-}
remainder : Int -> Int -> Int
remainder =
    modBy


field : String -> Decode.Decoder a -> Decode.Decoder a
field =
    Decode.field


{-| Builds an element at run time: `Html.div` is the value of a kernel call,
an F2 wrapper, not a function definition.
-}
htmlBuilt : Int -> String
htmlBuilt n =
    let
        _ =
            Html.div [] [ Html.text (String.fromInt n) ]

        _ =
            myDiv [] [ Html.text (String.fromInt n) ]
    in
    "html built"


{-| An alias of an element function.
-}
myDiv : List (Html.Attribute msg) -> List (Html.Html msg) -> Html.Html msg
myDiv =
    Html.div


decoded : String
decoded =
    case
        Decode.decodeString
            (Decode.map2 (+) (Decode.field "a" Decode.int) (field "b" Decode.int))
            "{\"a\":1,\"b\":2}"
    of
        Ok n ->
            String.fromInt n

        Err e ->
            Decode.errorToString e


results : List String
results =
    [ -- kernel function, all arguments
      String.fromInt (modBy 7 30)

    -- alias of a kernel function
    , String.fromInt (remainder 7 31)
    , if String.startsWith "ab" "abc" then
        "True"

      else
        "False"

    -- Json.Decode.field and an alias of it
    , decoded

    -- alias of an Elm function, and an alias of that alias
    , String.fromInt (plus3 1 2 3)
    , String.fromInt (plusAgain 4 5 6)

    -- alias of a one-parameter function, given two arguments
    , String.fromInt (addAlias 1 2)

    -- alias of a constructor, compared with the constructor itself
    , String.fromInt (area (rect 3 4))
    , if rect 3 4 == Rect 3 4 then
        "same tag"

      else
        "wrong tag"

    -- kernel function given more arguments than it has parameters:
    -- String.foldl takes three and returns a function here
    , String.fromInt (String.foldl (\_ f -> \n -> f n + 1) identity "abc" 10)

    -- an element function, the value of a kernel call
    , htmlBuilt 1

    -- partial application of a kernel function keeps working
    , String.join "," (List.map (String.fromInt << modBy 3) [ 4, 5, 6 ])
    ]


main : Program () () ()
main =
    Platform.worker
        { init = \_ -> ( (), report results )
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
