module FS.Kata.Two_Guards_Puzzle_Kata

// There are two doors. One leads to paradise, the other to hell.
// There are two guards. One always tells the truth, and the other always lies.
// You may ask one guard one question to determine the correct door.

open System

type Door =
    | Paradise
    | Hell

type Guard =
    | Honest
    | Liar

let truth (predicate: 'a -> bool) = predicate
let lie (predicate: 'a -> bool) = predicate >> not

let ask guard =
    match guard with
    | Honest -> truth
    | Liar -> lie

let randomize (a: 'a, b: 'a) : 'a * 'a =
    if Random.Shared.Next(2) = 0 then a, b else b, a

let is a = (=) a

module Puzzle =
    type Reader<'env, 'a> = private Reader of ('env -> 'a)

    let create getter = Reader getter

    let from value = create (fun _ -> value)

    type Context() =
        let mutable isCollapsed = false
        let doors = randomize (Hell, Paradise)
        let guards = randomize (Honest, Liar)

        member private _.LeftDoorValue = fst doors
        static member LeftDoor = create (fun (env: Context) -> env.LeftDoorValue)
        member private _.RightDoorValue = snd doors
        static member RightDoor = create (fun (env: Context) -> env.RightDoorValue)
        member private _.LeftGuard = fst guards
        member private _.RightGuard = snd guards

        static member AskLeftGuard predicate (Reader fn) =
            create (fun (env: Context) -> ask env.LeftGuard predicate (fn env))

        static member AskRightGuard predicate (Reader fn) =
            create (fun (env: Context) ->  ask env.RightGuard predicate (fn env))

        member this.Run (Reader fn) =
            if isCollapsed
                then Result.Error "Already collapsed"
            else
                isCollapsed <- true
                fn this |> Result.Ok

open Puzzle

let context = Context()

let q1 = Context.AskLeftGuard <| is 4 <| from (2 + 2)
let q2 = Context.AskLeftGuard <| is Hell <| Context.LeftDoor
let q3 = Context.AskRightGuard <| is false <| (Context.AskLeftGuard <| is Hell <| Context.LeftDoor)

let answer = context.Run q3