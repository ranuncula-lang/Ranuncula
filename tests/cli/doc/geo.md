# cli/doc/geo.rncl

## Namespace `geo`

### `Shape`

```
geo.Shape : Type
geo.rect : -> Float Float geo.Shape
geo.circle : -> Float geo.Shape
```

Shapes on a plane.
There are rectangles and circles.

### `area`

```
geo.area : -> geo.Shape Float
```

Area of a shape

### `perimeter`

```
geo.perimeter : -> geo.Shape Float
```

### `scale`

```
geo.scale : -> Float geo.Shape geo.Shape
```
