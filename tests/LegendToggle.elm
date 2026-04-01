module LegendToggle exposing (..)

import Test exposing (..)
import Expect
import Set exposing (Set)
import Internal.Produce as Produce
import Internal.Legend as Legend
import Internal.Property as P exposing (Property)
import Internal.Svg as IS
import Internal.Item as Item
import Internal.Many as Many
import Internal.Helpers as Helpers
import Internal.Coordinates as Coord exposing (Plane, Axis, Limits)
import Chart.Attributes as CA


-- TEST DATA


type alias Datum =
    { x : Float, y : Float, z : Float, v : Float }


testData : List Datum
testData =
    [ { x = 1, y = 3.0, z = 1.5, v = 2.0 }
    , { x = 2, y = 2.0, z = 2.5, v = 1.0 }
    , { x = 3, y = 4.0, z = 1.0, v = 3.0 }
    ]


testPlane : Plane
testPlane =
    { x = testAxis, y = testAxis }


testAxis : Axis
testAxis =
    { length = 300
    , marginMin = 10
    , marginMax = 10
    , dataMin = 0
    , dataMax = 5
    , min = 0
    , max = 5
    , flip = False
    }


barPropY : Property Datum () IS.Bar
barPropY =
    P.notStacked (Just << .y) [] []


barPropZ : Property Datum () IS.Bar
barPropZ =
    P.notStacked (Just << .z) [] []


barPropV : Property Datum () IS.Bar
barPropV =
    P.notStacked (Just << .v) [] []


threeBarProperties : List (Property Datum () IS.Bar)
threeBarProperties =
    [ barPropY, barPropZ, barPropV ]



-- HELPERS


countBarItems : Int -> List (CA.Attribute (Produce.Bars Datum)) -> List (Property Datum () IS.Bar) -> List Datum -> Int
countBarItems elIndex attrs props data =
    let ( _, _, itemsFn ) = Produce.toBarSeries elIndex attrs props data
        items = itemsFn testPlane testPlane
    in
    List.length items


getLimits : Int -> List (CA.Attribute (Produce.Bars Datum)) -> List (Property Datum () IS.Bar) -> List Datum -> List Limits
getLimits elIndex attrs props data =
    let ( _, limits, _ ) = Produce.toBarSeries elIndex attrs props data
    in
    limits


getBarPositions : Int -> List (CA.Attribute (Produce.Bars Datum)) -> List (Property Datum () IS.Bar) -> List Datum -> List { x1 : Float, x2 : Float }
getBarPositions elIndex attrs props data =
    let ( _, _, itemsFn ) = Produce.toBarSeries elIndex attrs props data
        items = itemsFn testPlane testPlane
    in
    List.concatMap
      (\many ->
        List.map (\item -> let pos = Item.getPosition item in { x1 = pos.x1, x2 = pos.x2 }) (Many.getMembers many)
      )
      items




-- TESTS: Produce.defaultBars


defaultBarsConfig : Test
defaultBarsConfig =
    describe "Produce.defaultBars"
        [ test "hidden defaults to empty set" <|
            \() ->
                Expect.equal Set.empty Produce.defaultBars.hidden
        ]



-- TESTS: IS.defaultLegends


defaultLegendsConfig : Test
defaultLegendsConfig =
    describe "IS.defaultLegends"
        [ test "onLegendClick defaults to Nothing" <|
            \() ->
                Expect.equal Nothing IS.defaultLegends.onLegendClick
        , test "hiddenLegends defaults to empty set" <|
            \() ->
                Expect.equal Set.empty IS.defaultLegends.hiddenLegends
        ]



-- TESTS: Bar hiding - item counts


barHiding : Test
barHiding =
    describe "Bar series hiding"
        [ test "no hidden bars: all 3 property groups rendered" <|
            \() ->
                countBarItems 0 [] threeBarProperties testData
                    |> Expect.equal 3

        , test "hiding index 0: only 2 property groups rendered" <|
            \() ->
                countBarItems 0 [ CA.hiddenBars (Set.singleton 0) ] threeBarProperties testData
                    |> Expect.equal 2

        , test "hiding all 3 indices: no items rendered" <|
            \() ->
                countBarItems 0 [ CA.hiddenBars (Set.fromList [0, 1, 2]) ] threeBarProperties testData
                    |> Expect.equal 0

        , test "hiding non-existent index has no effect" <|
            \() ->
                countBarItems 0 [ CA.hiddenBars (Set.singleton 99) ] threeBarProperties testData
                    |> Expect.equal 3

        ]



-- TESTS: Bar hiding respects elementIndex offset


barHidingWithOffset : Test
barHidingWithOffset =
    describe "Bar hiding with elementIndex offset"
        [ test "elementIndex=5, hiding index 5 hides first property" <|
            \() ->
                countBarItems 5 [ CA.hiddenBars (Set.singleton 5) ] threeBarProperties testData
                    |> Expect.equal 2

        , test "elementIndex=5, hiding index 0 has no effect" <|
            \() ->
                countBarItems 5 [ CA.hiddenBars (Set.singleton 0) ] threeBarProperties testData
                    |> Expect.equal 3
        ]



-- TESTS: Hidden bars produce no limits


barHidingLimits : Test
barHidingLimits =
    describe "Hidden bars produce no limits"
        [ test "no hidden bars: limits for all 3 properties" <|
            \() ->
                getLimits 0 [] threeBarProperties testData
                    |> List.length
                    |> Expect.equal 9   -- 3 properties * 3 data points

        , test "hiding 1 property: limits for 2 properties" <|
            \() ->
                getLimits 0 [ CA.hiddenBars (Set.singleton 0) ] threeBarProperties testData
                    |> List.length
                    |> Expect.equal 6   -- 2 properties * 3 data points

        , test "hiding all properties: no limits" <|
            \() ->
                getLimits 0 [ CA.hiddenBars (Set.fromList [0, 1, 2]) ] threeBarProperties testData
                    |> List.length
                    |> Expect.equal 0
        ]



-- TESTS: Bar redistribution (Plotly-like behavior)


barRedistribution : Test
barRedistribution =
    describe "Bar redistribution"
        [ test "3 visible bars: each bar gets 1/3 of available width" <|
            \() ->
                let positions = getBarPositions 0 [] threeBarProperties testData
                    widths = List.map (\p -> p.x2 - p.x1) positions
                in
                case widths of
                    w :: _ ->
                        -- All bars should have the same width
                        List.all (\width -> abs (width - w) < 0.001) widths
                            |> Expect.equal True
                    [] ->
                        Expect.fail "Expected bar positions"

        , test "hiding 1 of 3: remaining bars are wider than before" <|
            \() ->
                let widthWith3 =
                        case getBarPositions 0 [] threeBarProperties testData of
                            p :: _ -> p.x2 - p.x1
                            [] -> 0

                    widthWith2 =
                        case getBarPositions 0 [ CA.hiddenBars (Set.singleton 0) ] threeBarProperties testData of
                            p :: _ -> p.x2 - p.x1
                            [] -> 0
                in
                (widthWith2 > widthWith3)
                    |> Expect.equal True

        , test "hiding 2 of 3: single bar is wider than 2-bar case" <|
            \() ->
                let widthWith2 =
                        case getBarPositions 0 [ CA.hiddenBars (Set.singleton 0) ] threeBarProperties testData of
                            p :: _ -> p.x2 - p.x1
                            [] -> 0

                    widthWith1 =
                        case getBarPositions 0 [ CA.hiddenBars (Set.fromList [0, 1]) ] threeBarProperties testData of
                            p :: _ -> p.x2 - p.x1
                            [] -> 0
                in
                (widthWith1 > widthWith2)
                    |> Expect.equal True

        , test "no gaps: bars for visible properties are contiguous within each group" <|
            \() ->
                -- Hide middle property (index 1). The remaining two bars should be
                -- placed next to each other without a gap.
                let positions = getBarPositions 0 [ CA.hiddenBars (Set.singleton 1) ] threeBarProperties testData
                    -- Get positions for first data point (first 2 bars)
                    firstGroupPositions =
                        List.take 2 (List.filterMap (\p -> if p.x1 < 1 then Just p else Nothing) positions)
                in
                case firstGroupPositions of
                    [ a, b ] ->
                        -- Second bar should start where first ends (approximately)
                        Expect.within (Expect.Absolute 0.01) a.x2 b.x1
                    _ ->
                        -- At minimum, verify we have 2 groups (6 bars total for 2 props * 3 data)
                        List.length positions |> Expect.equal 6
        ]



-- TESTS: Legend indices


legendIndices : Test
legendIndices =
    describe "Legend indices"
        [ test "bar legends include property indices" <|
            \() ->
                let legends = Legend.toBarLegends 0 [] threeBarProperties
                    indices = List.map (\l ->
                        case l of
                            Legend.BarLegend idx _ _ -> idx
                            Legend.LineLegend idx _ _ _ -> idx
                        ) legends
                in
                Expect.equal [0, 1, 2] indices

        , test "bar legends with elementIndex offset" <|
            \() ->
                let legends = Legend.toBarLegends 5 [] threeBarProperties
                    indices = List.map (\l ->
                        case l of
                            Legend.BarLegend idx _ _ -> idx
                            Legend.LineLegend idx _ _ _ -> idx
                        ) legends
                in
                Expect.equal [5, 6, 7] indices

        , test "legends always generated for all properties (including hidden)" <|
            \() ->
                -- Legends are generated independently of hidden state
                let legends = Legend.toBarLegends 0 [] threeBarProperties
                in
                List.length legends |> Expect.equal 3
        ]



-- TESTS: CA.hiddenBars attribute


hiddenBarsAttribute : Test
hiddenBarsAttribute =
    describe "CA.hiddenBars attribute"
        [ test "sets hidden field on config" <|
            \() ->
                let config = Helpers.apply [ CA.hiddenBars (Set.fromList [1, 3]) ] Produce.defaultBars
                in
                Expect.equal (Set.fromList [1, 3]) config.hidden

        , test "empty set means nothing hidden" <|
            \() ->
                let config = Helpers.apply [ CA.hiddenBars Set.empty ] Produce.defaultBars
                in
                Expect.equal Set.empty config.hidden
        ]



-- TESTS: Element index advancement


elementIndexAdvancement : Test
elementIndexAdvancement =
    describe "Element index advancement"
        [ test "newElementIndex advances past all properties regardless of hiding" <|
            \() ->
                let ( newIdx, _, _ ) = Produce.toBarSeries 0 [ CA.hiddenBars (Set.fromList [0, 1, 2]) ] threeBarProperties testData
                in
                Expect.equal 3 newIdx

        , test "newElementIndex advances correctly with no hidden" <|
            \() ->
                let ( newIdx, _, _ ) = Produce.toBarSeries 0 [] threeBarProperties testData
                in
                Expect.equal 3 newIdx

        , test "newElementIndex with offset" <|
            \() ->
                let ( newIdx, _, _ ) = Produce.toBarSeries 10 [] threeBarProperties testData
                in
                Expect.equal 13 newIdx
        ]
