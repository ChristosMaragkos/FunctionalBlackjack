module Types =
    open System.Runtime.CompilerServices

    type Suit =
        | Spades
        | Hearts
        | Diamonds
        | Clubs

    type Rank =
        | Two = 2
        | Three = 3
        | Four = 4
        | Five = 5
        | Six = 6
        | Seven = 7
        | Eight = 8
        | Nine = 9
        | Ten = 10
        | Jack = 10
        | Queen = 10
        | King = 10
        | Ace = 11

    [<IsReadOnly; Struct>]
    type Card = { suit: Suit; rank: Rank }

module Deck =
    open Types

    let makeDeck =
        let suits = [ Spades; Hearts; Diamonds; Clubs ]

        let ranks =
            [ Rank.Two
              Rank.Three
              Rank.Four
              Rank.Five
              Rank.Six
              Rank.Seven
              Rank.Eight
              Rank.Nine
              Rank.Ten
              Rank.Jack
              Rank.Queen
              Rank.King
              Rank.Ace ]

        (List.allPairs suits ranks) |> List.map (fun (s, r) -> { suit = s; rank = r })

    let shuffle deck =
        List.randomShuffleWith System.Random.Shared deck

    let draw (deck: Card list) =
        match deck with
        | top :: rest -> Some(top, rest)
        | [] -> None

module Game =
    open Types
    open Deck

    let calculateScore (hand: Card list) =
        let mutable sum = (List.sumBy (fun c -> int c.rank) hand)
        let mutable aces = hand |> List.filter (fun c -> c.rank = Rank.Ace) |> List.length

        while (aces > 0 && sum > 21) do
            aces <- aces - 1
            sum <- sum - 10

        sum
