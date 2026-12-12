module Library.Return

open Library.Models

let returnBook (id: int) (books: Book list) : Result<Book list, string> =
    match books |> List.tryFind (fun b -> b.Id = id) with
    | None -> Error "Book not found."
    | Some { Status = Available; Title = t } -> Error(sprintf "\"%s\" is not borrowed." t)
    | Some _ ->
        books
        |> List.map (fun b -> if b.Id = id then { b with Status = Available } else b)
        |> Ok

/// A borrowed book can't be deleted. It must be returned first.
let deleteBook (id: int) (books: Book list) : Result<Book list, string> =
    match books |> List.tryFind (fun b -> b.Id = id) with
    | None -> Error "Book not found."
    | Some { Status = Borrowed _; Title = t } ->
        Error(sprintf "\"%s\" is currently borrowed and cannot be deleted. Return it first." t)
    | Some _ ->
        books |> List.filter (fun b -> b.Id <> id) |> Ok