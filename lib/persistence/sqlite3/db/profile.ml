type db = Caqti_lwt.connection

let questions ~db =
  Form.Repo.profile ~db |> Lwt_result.map Domain.Form.questions

let answers ~db questions h =
  Response.Repo.of_household ~db questions h
  |> Lwt_result.map (fun (_, answers) ->
      List.filter
        (fun a ->
          List.exists
            (fun q -> Domain.Question.id q = Domain.Answer.question a)
            questions)
        answers)

let save = Response.Repo.profile
