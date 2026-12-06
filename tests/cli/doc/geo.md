# cli/doc/geo.rncl

## Namespace `geo`

### `Shape`

```
geo.Shape : Type
geo.rect : -> Float Float geo.Shape
geo.circle : -> Float geo.Shape
```

平面の図形。
長方形と円がある。

### `area`

```
geo.area : -> geo.Shape Float
```

図形の面積

### `perimeter`

```
geo.perimeter : -> geo.Shape Float
```

### `scale`

```
geo.scale : -> Float geo.Shape geo.Shape
```
