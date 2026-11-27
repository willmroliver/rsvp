let view ?(buttons = ([ Icon.(view Pencil) ], [ Icon.(view EyeOutline) ]))
    ~editing shown form =
  let off, on = buttons in
  Toggle.view
    [
      Stack.view
        [
          Stack.view ~dir:Row ~end_:true
            [ Toggle.button ~checked:editing ~off ~on ];
          Toggle.off [ shown ];
          Toggle.on [ form ];
        ];
    ]
