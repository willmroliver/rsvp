let view ~id confirm =
  Stack.view ~dir:Row ~gap:Small ~end_:true
    [
      Toggle.control ~id ~checked:false;
      Toggle.button ~classes:[ "danger"; "quiet" ] ~id
        [ Icon.(view TrashCanOutline) ]
        [ Icon.(view Close) ];
      Toggle.on [ confirm ];
    ]
