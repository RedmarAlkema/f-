namespace DrizzleCarton.Domain

[<RequireQualifiedAccess>]
type ValidationError =
    | UsersCouldNotBeLoaded
    | EntriesCouldNotBeLoaded
    | UserNotFound of int
    | UsernameIsEmpty
    | UsernameContainsSpaces
    | UsernameContainsReservedWord
    | QuotaOutOfRange
    | EntryNameIsEmpty
    | EntryNameContainsSlash
    | EntryNameContainsControlCharacter
    | EntryNameTooLong
    | UnknownEntryKind of string
    | FolderMustHaveSizeZero
    | FileMustHavePositiveSize
    | QuotaExceeded
    | RootFolderInvalid
    | ParentNotFound of int
    | ParentMustBeFolder of int
    | ParentOutsideUserRoot of int
    | MaximumDepthExceeded
    | EntryNotFound of int
