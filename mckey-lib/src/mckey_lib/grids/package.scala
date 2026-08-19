package mckey_lib

package object grids:
  export mckey_lib.geometry.Intersection
  export mckey_lib.geometry.grid.{Box, Dir, Dir3D, Dirs, Dirs3D, Pos, Pos3D, Segment, Walker}
  export mckey_lib.geometry.grid.{posOrdering, pos3DOrdering}
  export mckey_lib.geometry.grid.Dir.{asGridDir, given}
  export mckey_lib.geometry.grid.Dir3D.given
  export mckey_lib.geometry.grid.Pos.given
  export mckey_lib.geometry.grid.Pos3D.given
  export mckey_lib.grid.{CharGrid, Grid, MapGrid}
  export mckey_lib.grid.{asString, blocks, corresponds, findPattern, flatten, pad, slice, stackH, stackV, windows}
