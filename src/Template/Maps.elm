module Template.Maps exposing (first)

import LevelGrid exposing (xy)
import Template.Map exposing (Map)
import Template.Unit exposing (Kind(..))
import Template.Units


first : Map
first =
    { units =
        Template.Units.fromList
            [ ( xy 3 4
              , { kind = Hat }
              )
            ]
    }
