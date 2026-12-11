# examples/typed

```haskell
-- cabal: build-depends: dataframe == 3.10.0.0, text

import qualified DataFrame as D
import qualified DataFrame.Functions as F
import qualified DataFrame.Typed as DT
import DataFrame ((|>))
```

```haskell
import Data.Function

df <- D.readCsv "./examples/data/housing.csv"

df & D.take 10
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="37#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["longitude","latitude","housing_median_age","total_rooms","total_bedrooms","population","households","median_income","median_house_value","ocean_proximity"],"types":["Double","Double","Double","Double","Maybe Double","Double","Double","Double","Double","Text"],"rows":[["-122.23","37.88","41.0","880.0","129.0","322.0","126.0","8.3252","452600.0","NEAR BAY"],["-122.22","37.86","21.0","7099.0","1106.0","2401.0","1138.0","8.3014","358500.0","NEAR BAY"],["-122.24","37.85","52.0","1467.0","190.0","496.0","177.0","7.2574","352100.0","NEAR BAY"],["-122.25","37.85","52.0","1274.0","235.0","558.0","219.0","5.6431","341300.0","NEAR BAY"],["-122.25","37.85","52.0","1627.0","280.0","565.0","259.0","3.8462","342200.0","NEAR BAY"],["-122.25","37.85","52.0","919.0","213.0","413.0","193.0","4.0368","269700.0","NEAR BAY"],["-122.25","37.84","52.0","2535.0","489.0","1094.0","514.0","3.6591","299200.0","NEAR BAY"],["-122.25","37.84","52.0","3104.0","687.0","1157.0","647.0","3.12","241400.0","NEAR BAY"],["-122.26","37.84","42.0","2555.0","665.0","1206.0","595.0","2.0804","226700.0","NEAR BAY"],["-122.25","37.84","52.0","3549.0","707.0","1551.0","714.0","3.6912","261100.0","NEAR BAY"]],"total":10}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

```haskell
df |> D.describeColumns
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="38#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["Column Name","# Non-null Values","# Null Values","Type"],"types":["Text","Int","Int","Text"],"rows":[["total_bedrooms","20433","207","Maybe Double"],["ocean_proximity","20640","0","Text"],["median_house_value","20640","0","Double"],["median_income","20640","0","Double"],["households","20640","0","Double"],["population","20640","0","Double"],["total_rooms","20640","0","Double"],["housing_median_age","20640","0","Double"],["latitude","20640","0","Double"],["longitude","20640","0","Double"]],"total":10}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

```haskell
:set -XDataKinds
:set -XTemplateHaskell
:set -XTypeApplications

$(DT.deriveSchema "Housing" df)

tdf = either (error . show) id (DT.freezeWithError @Housing df)
```

```haskell
tdf |> DT.take 5
    |> DT.thaw
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="40#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["longitude","latitude","housing_median_age","total_rooms","total_bedrooms","population","households","median_income","median_house_value","ocean_proximity"],"types":["Double","Double","Double","Double","Maybe Double","Double","Double","Double","Double","Text"],"rows":[["-122.23","37.88","41.0","880.0","129.0","322.0","126.0","8.3252","452600.0","NEAR BAY"],["-122.22","37.86","21.0","7099.0","1106.0","2401.0","1138.0","8.3014","358500.0","NEAR BAY"],["-122.24","37.85","52.0","1467.0","190.0","496.0","177.0","7.2574","352100.0","NEAR BAY"],["-122.25","37.85","52.0","1274.0","235.0","558.0","219.0","5.6431","341300.0","NEAR BAY"],["-122.25","37.85","52.0","1627.0","280.0","565.0","259.0","3.8462","342200.0","NEAR BAY"]],"total":5}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

```haskell
:t DT.filter
```

> <!-- scripths:mime text/plain -->
> DT.filter
>   :: SabelaDFTyped.TExpr cols Bool
>      -> SabelaDFTyped.TypedDataFrame cols
>      -> SabelaDFTyped.TypedDataFrame cols

```haskell
tdf |> DT.take 5
    |> DT.derive @"rooms_per_household" (DT.col @"total_rooms" / DT.col @"households")
    |> DT.filter (DT.col @"rooms_per_household" DT..>=. 5)
    |> DT.thaw
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="42#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["longitude","latitude","housing_median_age","total_rooms","total_bedrooms","population","households","median_income","median_house_value","ocean_proximity","rooms_per_household"],"types":["Double","Double","Double","Double","Maybe Double","Double","Double","Double","Double","Text","Double"],"rows":[["-122.23","37.88","41.0","880.0","129.0","322.0","126.0","8.3252","452600.0","NEAR BAY","6.984126984126984"],["-122.22","37.86","21.0","7099.0","1106.0","2401.0","1138.0","8.3014","358500.0","NEAR BAY","6.238137082601054"],["-122.24","37.85","52.0","1467.0","190.0","496.0","177.0","7.2574","352100.0","NEAR BAY","8.288135593220339"],["-122.25","37.85","52.0","1274.0","235.0","558.0","219.0","5.6431","341300.0","NEAR BAY","5.8173515981735155"],["-122.25","37.85","52.0","1627.0","280.0","565.0","259.0","3.8462","342200.0","NEAR BAY","6.281853281853282"]],"total":5}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>
