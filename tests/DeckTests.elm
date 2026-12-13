module DeckTests exposing (suite)

import Card
import Deck
import Expect
import Test exposing (Test)


suite : Test
suite =
    Test.describe "Deck tests"
        [ Test.test "Correct amount of cards per deck " <|
            \_ -> Deck.decks 1 |> List.length |> Expect.equal 52
        , Test.test "Taking cards takes from front of deck" <|
            \_ ->
                Deck.decks 1
                    |> Deck.takeCards 2
                    |> Tuple.first
                    |> Expect.equalLists [ { suite = Card.Spades, value = Card.Ace }, { suite = Card.Spades, value = Card.Two } ]
        ]
