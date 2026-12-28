module Template.Menus exposing (MenuAction, MenuEntry, unitMenuEntries)

import Selection exposing (Selection(..))
import Template.Units exposing (Units)


type MenuAction
    = SetSelection Selection


type alias MenuEntry =
    { label : String
    , action : MenuAction
    }


unitMenuEntries : List MenuEntry
unitMenuEntries =
    -- FIXME set proper action here
    [ { label = "Move", action = SetSelection <| Selection.default }
    ]
