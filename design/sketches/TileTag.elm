module TileTag exposing (..)


type TileTag
    = Grassland
    | Forest
    | Mountain
    | ForestMountain
    | BurningForest

{
    kind = TileTag
    id = Grassland
    baseMovement = 1
}


-------

type TileEventId
    = BurnForest

type alias TileEvent =
    { id : TileEventId
    , effect : TileEffect
    , duration : Int
    }

{
    kind = TileEvent
    id = BurnForest
    effect = Becomes BurningForest
    duration = 2
}

-------

Spells

{
    kind = Spell
    id = Firestorm
    triggers = [
        { target = Forest, trigger = BurnForest },
    ]
}

{
    kind = Spell
    id = Rain
    triggers = [
        { target = BurningForest, trigger = PutOut },
    ]
}
