type db = Caqti_lwt.connection

let insert = Table.Question.insert
let get = Table.Question.get
let all = Table.Question.all
let form = Table.Question.form
let builtin = Table.Question.builtin
let reorder = Table.Question.reorder
let delete = Table.Question.delete
