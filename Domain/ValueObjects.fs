namespace DrizzleCarton.Domain

open System

type Username = private Username of string
type Quota = private Quota of int
type EntryName = private EntryName of string

module Username =
    let value (Username username) = username

    let create (username: string) =
        if String.IsNullOrWhiteSpace username then
            Error ValidationError.UsernameIsEmpty
        elif username |> Seq.exists Char.IsWhiteSpace then
            Error ValidationError.UsernameContainsSpaces
        else
            let lower = username.ToLowerInvariant()
            if lower.Contains "drizzle" || lower.Contains "carton" then
                Error ValidationError.UsernameContainsReservedWord
            else
                Ok(Username username)

module Quota =
    let private minimum = 1024 * 1024
    let maximum = 1 <<< 30

    let value (Quota quota) = quota

    let create quota =
        if quota > minimum && quota <= maximum then
            Ok(Quota quota)
        else
            Error ValidationError.QuotaOutOfRange

module EntryName =
    let value (EntryName name) = name

    let create (name: string) =
        if String.IsNullOrWhiteSpace name then
            Error ValidationError.EntryNameIsEmpty
        elif name.Contains "/" || name.Contains "\\" then
            Error ValidationError.EntryNameContainsSlash
        elif name |> Seq.exists Char.IsControl then
            Error ValidationError.EntryNameContainsControlCharacter
        elif name.Length > 64 then
            Error ValidationError.EntryNameTooLong
        else
            Ok(EntryName name)
