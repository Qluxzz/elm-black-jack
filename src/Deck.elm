module Deck exposing (Deck, decks, takeCard, takeCards)

import Card exposing (Card)


type alias Deck =
    List Card


decks : Int -> Deck
decks amount =
    List.repeat amount newDeck
        |> List.concat


suites : List Card.Suit
suites =
    [ Card.Clubs, Card.Diamonds, Card.Hearts, Card.Spades ]


values : List Card.Value
values =
    [ Card.Ace, Card.Two, Card.Three, Card.Four, Card.Five, Card.Six, Card.Seven, Card.Eight, Card.Nine, Card.Ten, Card.Jack, Card.Queen, Card.King ]


newDeck : Deck
newDeck =
    List.foldr
        (\suite acc ->
            acc ++ List.map (\v -> Card.Card v suite) values
        )
        []
        suites


takeCards : Int -> Deck -> ( List Card, Deck )
takeCards amount cards =
    ( List.take amount cards, List.drop amount cards )


takeCard : Deck -> ( List Card, Deck )
takeCard =
    takeCards 1
