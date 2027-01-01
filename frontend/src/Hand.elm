module Hand exposing
    ( Handlers
    , Mode(..)
    , State
    , init
    , pageSize
    , paginate
    , popped
    , prune
    , putBack
    , showPage
    , tap
    , view
    )

{-| The player's own cards: split into pages, overlapped so that a page fits a
phone, and popped up one at a time to be confirmed before being played.
-}

import Card exposing (Card)
import Html exposing (Html, button, div, img, span, text)
import Html.Attributes exposing (alt, attribute, class, classList, id, src, type_)
import Html.Events exposing (onClick, stopPropagationOn)
import Json.Decode as D


{-| What tapping a card is for just now.
-}
type Mode
    = Watching
    | Shedding
    | Playing


type State
    = State
        { page : Int
        , popped : Maybe Card
        }


{-| What the hand can ask of the app.
-}
type alias Handlers msg =
    { tapped : Card -> msg
    , shownPage : Int -> msg
    , played : Card -> msg
    , discard : msg
    , pass : msg
    }


init : State
init =
    State { page = 0, popped = Nothing }


popped : State -> Maybe Card
popped (State state) =
    state.popped


{-| Pops a card up, or puts the popped one back if it is tapped again.
-}
tap : Card -> State -> State
tap card (State state) =
    State
        { state
            | popped =
                if state.popped == Just card then
                    Nothing

                else
                    Just card
        }


putBack : State -> State
putBack (State state) =
    State { state | popped = Nothing }


{-| Turning the page puts back whatever was popped, which is now out of sight.
-}
showPage : Int -> State -> State
showPage page _ =
    State { page = page, popped = Nothing }


{-| Forgets what no longer makes sense: a popped card which cannot be played,
and a page past the end of the hand.
-}
prune : Mode -> List Card -> State -> State
prune mode cards (State state) =
    State
        { page = clampPage cards state.page
        , popped =
            case mode of
                Playing ->
                    Maybe.andThen (keepHeld cards) state.popped

                _ ->
                    Nothing
        }


keepHeld : List Card -> Card -> Maybe Card
keepHeld cards card =
    if List.member card cards then
        Just card

    else
        Nothing


pageSize : Int
pageSize =
    6


paginate : List a -> List (List a)
paginate items =
    if List.isEmpty items then
        []

    else
        List.take pageSize items :: paginate (List.drop pageSize items)


clampPage : List a -> Int -> Int
clampPage items =
    clamp 0 (max 0 (List.length (paginate items) - 1))


view : Handlers msg -> Mode -> (Card -> Bool) -> State -> List Card -> Html msg
view handlers mode isSelected (State state) cards =
    let
        pages =
            paginate cards

        current =
            clampPage cards state.page

        -- The cards either side of this page, to peek in from the edges.
        before =
            List.drop (current * pageSize - 1) cards
                |> List.head
                |> Maybe.andThen (onlyIf (current > 0))

        after =
            List.drop ((current + 1) * pageSize) cards |> List.head

        peek buttonId side label page neighbour =
            if List.length pages < 2 then
                text ""

            else
                peekView buttonId side label (handlers.shownPage page) neighbour
    in
    if List.isEmpty cards then
        text ""

    else
        div [ class "player-hand-view" ]
            [ barView handlers mode isSelected state.popped current (List.length pages) cards
            , div [ class "hand-row" ]
                (peek "previous-cards" "previous" "Previous cards" (current - 1) before
                    -- Every page is in the document, so that the whole hand is,
                    -- but only the current one is shown.
                    :: List.indexedMap
                        (\index page ->
                            div [ class "hand-page", classList [ ( "offstage", index /= current ) ] ]
                                (List.map (cardView handlers mode isSelected state.popped) page)
                        )
                        pages
                    ++ [ peek "next-cards" "next" "Next cards" (current + 1) after ]
                )
            ]


onlyIf : Bool -> a -> Maybe a
onlyIf condition value =
    if condition then
        Just value

    else
        Nothing


barView : Handlers msg -> Mode -> (Card -> Bool) -> Maybe Card -> Int -> Int -> List Card -> Html msg
barView handlers mode isSelected poppedCard current pageCount cards =
    let
        controls =
            case mode of
                Watching ->
                    []

                Shedding ->
                    [ button [ id "discard-cards", type_ "button", onClick handlers.discard ] [ text "Discard" ]
                    , button [ id "pass-cards", type_ "button", onClick handlers.pass ] [ text "Pass" ]
                    , span [ class "selected-count" ]
                        [ text (String.fromInt (List.length (List.filter isSelected cards)) ++ " selected") ]
                    ]

                Playing ->
                    case poppedCard of
                        Just card ->
                            [ button [ id "confirm-play", type_ "button", onClick (handlers.played card) ]
                                [ text ("Play " ++ Card.name card) ]
                            ]

                        Nothing ->
                            [ span [] [ text "Tap a card to pick it" ] ]

        indicator =
            if pageCount > 1 then
                [ span [ class "page-indicator" ]
                    [ text (String.fromInt (current + 1) ++ " / " ++ String.fromInt pageCount) ]
                ]

            else
                []
    in
    div [ class "hand-bar" ] (controls ++ indicator)


peekView : String -> String -> String -> msg -> Maybe Card -> Html msg
peekView buttonId side label msg neighbour =
    case neighbour of
        Just card ->
            button
                [ id buttonId
                , type_ "button"
                , class "hand-peek"
                , class side
                , attribute "aria-label" label
                , onClick msg
                ]
                [ img [ src (Card.imagePath card), alt "" ] [] ]

        -- Keeps the cards from shifting when there is no page on this side.
        Nothing ->
            div [ class "hand-peek" ] []


cardView : Handlers msg -> Mode -> (Card -> Bool) -> Maybe Card -> Card -> Html msg
cardView handlers mode isSelected poppedCard card =
    let
        isPopped =
            poppedCard == Just card

        raised =
            isPopped || isSelected card

        onTap =
            case mode of
                Watching ->
                    []

                -- Kept from the screen behind, which puts a popped card back.
                _ ->
                    [ stopPropagationOn "click" (D.succeed ( handlers.tapped card, True )) ]
    in
    button
        ([ id (Card.domId card)
         , type_ "button"
         , class "card"
         , class (Card.suitClass card)
         , classList
            [ ( "selected", isSelected card )
            , ( "not-selected", not (isSelected card) )
            , ( "popped", isPopped )
            ]
         , attribute "aria-pressed"
            (if raised then
                "true"

             else
                "false"
            )
         ]
            ++ onTap
        )
        [ img [ src (Card.imagePath card), alt (Card.name card) ] [] ]
