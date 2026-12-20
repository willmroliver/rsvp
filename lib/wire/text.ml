let codec =
  Platform.Encoding.Codec.
    {
      encode = Domain.Text.to_string;
      decode = (fun v -> Domain.Text.parse v |> Option.to_result ~none:"empty");
    }
