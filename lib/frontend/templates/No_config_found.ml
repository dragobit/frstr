open Std_open
open P
open H

let v =
  div
    [class_ "no-config-container"]
    [
      div []
        [
          h1 [class_ "title"] [txt "No configuration found"];
          p [class_ "message"] [txt "Please enter a configuration file below:"];
          form
            [
              class_ "config-form";
              Hx.post "/config";
              Hx.swap "innerHTML";
              Hx.target "#grid-wrapper";
            ]
            [
              input
                [
                  type_ "text";
                  name "config_name";
                  placeholder "Config name";
                  class_ "input";
                ];
              input [type_ "submit"; value "Submit"; class_ "button"];
            ];
        ];
    ]
