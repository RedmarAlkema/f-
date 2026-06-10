module DrizzleCarton.Model

open Giraffe
open Thoth.Json.Net
open DrizzleCarton.Domain

/// Convert to JSON at the HTTP boundary.
let json<'T> (x: 'T) : HttpHandler =
    let encoded = Encode.Auto.toString (4, x)
    setHttpHeader "Content-Type" "application/json" >=> setBodyFromString encoded

let fromJson<'T> = Decode.Auto.fromString<'T>

type UserDto =
    { Id: int
      Username: string
      Quota: int
      RootFolder: int }

type EntryDto =
    { Id: int
      Name: string
      Parent: int option
      Kind: string
      Size: int }

type EntryTreeResponse =
    { Entry: EntryDto
      Subentries: EntryTreeResponse list }

type QuotaResponse =
    { UserId: int
      Username: string
      BytesStored: int
      Quota: int }

type LargestEntryResponse =
    { Entry: EntryDto
      Path: string list }

module Dto =
    let user (user: User) =
        { Id = user.Id
          Username = Username.value user.Username
          Quota = Quota.value user.Quota
          RootFolder = user.RootFolder }

    let entry (entry: Entry) =
        { Id = entry.Id
          Name = EntryName.value entry.Name
          Parent = entry.Parent
          Kind = EntryKind.toDatabase entry.Kind
          Size = entry.Size }
