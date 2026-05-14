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
    type Card =
        { suit: Suit
          rank: Rank }

        override this.ToString() : string = $"{this.rank} of {this.suit}"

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
        | top :: rest ->
            printfn $"Card: {top.ToString()}"
            Some(top, rest)
        | [] -> None

    let formatHand (hand: Card list) =
        hand |> List.fold (fun str c -> str + c.ToString() + "\n") ""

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

    let finishGame playerScore dealerScore =
        printfn "--------------------------"
        printfn "Game finished."
        printfn "Your Score: %d" playerScore
        printfn "Dealer Score: %d" dealerScore

        let playerBust = playerScore > 21
        let dealerBust = dealerScore > 21

        if playerBust then
            printfn "You lose."
        elif dealerBust then // if we get here this means the player has NOT bust anyway
            printfn "You win!"
        else
            match compare playerScore dealerScore with
            | n when n < 0 -> printfn "You lose."
            | p when p > 0 -> printfn "You win!"
            | _ -> printfn "Tie."

        exit 0

    [<TailCall>]
    let rec dealerTurn deck hand playerScore =
        printfn "--------------------------"
        System.Threading.Thread.Sleep 1500
        let score = calculateScore hand
        let rnd = System.Random.Shared

        printfn "Dealer hand:\n%s\nDealer Score: %d" (formatHand hand) score
        printfn "--------------------------"
        System.Threading.Thread.Sleep 1500

        if score = 21 && hand.Length = 2 then
            printfn "BLACKJACK!"
            finishGame playerScore score

        if score > 21 then
            printfn "Bust!"
            finishGame playerScore score

        if score < 17 then
            printfn "The dealer hits."

            draw deck
            |> (function
            | Some(card, remainingDeck) -> dealerTurn remainingDeck (List.append hand [ card ]) playerScore
            | None -> dealerTurn makeDeck hand playerScore)
        elif score = 17 then
            let roll = rnd.Next(1, 101)

            if roll <= 15 then
                printfn "The dealer hesitates for a moment, but hits."

                draw deck
                |> (function
                | Some(card, remainingDeck) -> dealerTurn remainingDeck (List.append hand [ card ]) playerScore
                | None -> dealerTurn makeDeck hand playerScore)
            else
                printfn "The dealer stays."
                finishGame playerScore score
        else
            printfn "The dealer stays."
            finishGame playerScore score

    [<TailCall>]
    let rec playerTurn deck playerHand dealerHand =
        printfn "--------------------------"
        let score = calculateScore playerHand
        printfn "Your hand:\n%s\nScore: %d" (formatHand playerHand) score

        if score = 21 && playerHand.Length = 2 then
            printfn "BLACKJACK!"
            dealerTurn deck dealerHand score

        elif score > 21 then
            printfn "Bust!"
            dealerTurn deck dealerHand score

        else
            printf "Hit or Stand? (h/s): "
            let mutable input = System.Console.ReadKey().KeyChar
            printfn ""

            while (input <> 'h' && input <> 's') do
                printf "Hit or Stand? (h/s): "
                input <- System.Console.ReadKey().KeyChar
                printfn ""

            match input with
            | 'h' ->
                draw deck
                |> (function
                | Some(card, remainingDeck) -> playerTurn remainingDeck (List.append playerHand [ card ]) dealerHand
                | None ->
                    printfn "No more cards left in the deck. Not sure how that happened, but here we are."
                    playerTurn makeDeck playerHand dealerHand)
            | 's' ->
                printfn "Stopping. The dealer will play now."
                dealerTurn deck dealerHand score

            | _ -> failwith "How did we get here?"

module Main =
    open Deck
    open Game

    [<EntryPoint>]
    let main _ =
        printfn "Let's play some blackjack!"
        let deck = makeDeck |> shuffle
        let playerHand = List.take 2 deck
        let deck = List.skip 2 deck
        let dealerHand = List.take 2 deck
        let deck = List.skip 2 deck

        playerTurn deck playerHand dealerHand |> ignore
        0
