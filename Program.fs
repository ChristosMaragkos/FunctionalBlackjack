module Types =
    open System.Runtime.CompilerServices

    type Suit =
        | Spades
        | Hearts
        | Diamonds
        | Clubs

    type Rank =
        | Two
        | Three
        | Four
        | Five
        | Six
        | Seven
        | Eight
        | Nine
        | Ten
        | Jack
        | Queen
        | King
        | Ace

    [<IsReadOnly; Struct>]
    type Card = { suit: Suit; rank: Rank }

module Deck =
    open Types

    let makeDeck =
        let suits = [ Spades; Hearts; Diamonds; Clubs ]

        let ranks =
            [ Two; Three; Four; Five; Six; Seven; Eight; Nine; Ten; Jack; Queen; King; Ace ]

        (List.allPairs suits ranks) |> List.map (fun (s, r) -> { suit = s; rank = r })
