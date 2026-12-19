/// One violation per rule. test-analyzers-package.ps1 expects each rule's code on the line named in its comment.
module Sample

let head = List.head [ 1 ] // SF0001
let value = (Some 1).Value // SF0002
let item = [| 1 |].[0] // SF0003
let narrowed = int 2.5 // SF0004
let parsed = int "3" // SF0005
