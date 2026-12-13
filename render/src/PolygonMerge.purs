module PolygonMerge (merge) where

import Prelude

import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List (List(..), concatMap, delete, null, zip, (:))
import Data.List.NonEmpty as NonEmptyList
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Field (Chain, Pos)

type Edge = Tuple Pos Pos

-- | Merges polygons that share a common border.
-- | Polygons must be ordered counter-clockwise.
-- | Preserves ordering based on the input list.
-- | The result polygons are ordered clockwise,
-- | and holes are ordered counter-clockwise.
-- | The winding number of every point is preserved, so overlapping
-- | polygons are allowed when the result is filled with the nonzero rule.
merge :: List Chain -> List Chain
merge polygons = reconstruct originalVertices adjMap Nil
  where
  -- Flatten all polygons into a single list of edges.
  allEdges :: List Edge
  allEdges = concatMap polyToEdges polygons

  -- Identify boundary edges with their multiplicities.
  boundaryEdges :: Map Edge Int
  boundaryEdges = foldl toggleEdge Map.empty allEdges

  -- Build an adjacency map (Pos -> List Pos).
  -- We use a list of targets because a single vertex might connect to multiple
  -- other vertices if two polygons touch at a corner, and the same target might
  -- be listed several times if polygons overlap.
  adjMap :: Map Pos (List Pos)
  adjMap = foldlWithIndex insertEdge Map.empty boundaryEdges

  insertEdge :: Edge -> Map Pos (List Pos) -> Int -> Map Pos (List Pos)
  insertEdge (Tuple u v) m count =
    case Map.lookup u m of
      Nothing -> Map.insert u (replicate count v) m
      Just vs -> Map.insert u (vs <> replicate count v) m

  replicate :: Int -> Pos -> List Pos
  replicate count v = if count <= 0 then Nil else v : replicate (count - 1) v

  -- We keep a list of all original vertices to determine the order of output polygons.
  originalVertices :: List Pos
  originalVertices = concatMap NonEmptyList.toList polygons

-- | Converts a polygon (list of points) into a list of directed edges.
polyToEdges :: Chain -> List Edge
polyToEdges polygon = zip (NonEmptyList.toList polygon) (NonEmptyList.tail polygon <> (NonEmptyList.head polygon : Nil))

-- | The XOR logic for edges.
-- | If the reverse edge exists, remove one of them (internal border).
-- | Otherwise insert, counting duplicates of overlapping polygons.
toggleEdge :: Map Edge Int -> Edge -> Map Edge Int
toggleEdge m (Tuple u v) =
  case Map.lookup (Tuple v u) m of
    Just count -> if count > 1 then Map.insert (Tuple v u) (count - 1) m else Map.delete (Tuple v u) m
    Nothing -> Map.insertWith (+) (Tuple u v) 1 m

-- | Reconstructs polygons from the adjacency map.
reconstruct :: List Pos -> Map Pos (List Pos) -> List Chain -> List Chain
reconstruct Nil _ acc = acc
reconstruct (p : ps) m acc =
  case Map.lookup p m of
    Just (next : _) ->
      -- Found a start of a cycle (p -> next). Trace it.
      let
        result = tracePoly p next m
      in
        reconstruct ps result.newMap (result.poly : acc)
    _ -> reconstruct ps m acc

type TraceResult = { poly :: Chain, newMap :: Map Pos (List Pos) }

-- | Traces a single polygon cycle starting at 'start' and going to 'firstNext'.
tracePoly :: Pos -> Pos -> Map Pos (List Pos) -> TraceResult
tracePoly start firstNext initialMap = go start firstNext initialMap Nil
  where
  go :: Pos -> Pos -> Map Pos (List Pos) -> List Pos -> TraceResult
  go curr nextTarget m acc =
    let
      -- Remove the edge (curr -> nextTarget) from the map.
      newMap = Map.update (removeTarget nextTarget) curr m
      -- Add current point to accumulator.
      newAcc = NonEmptyList.cons' curr acc
    in
      if nextTarget == start then { poly: newAcc, newMap: newMap } -- Cycle closed.
      else
        -- Find where to go from 'nextTarget'.
        case Map.lookup nextTarget newMap of
          Just (n : _) -> go nextTarget n newMap $ NonEmptyList.toList newAcc
          _ ->
            -- Dead end. Return what we have.
            { poly: NonEmptyList.cons nextTarget newAcc, newMap: newMap }

  -- Removes a single occurrence, as the same edge might be listed several times.
  removeTarget :: Pos -> List Pos -> Maybe (List Pos)
  removeTarget t ts =
    let
      remaining = delete t ts
    in
      if null remaining then Nothing else Just remaining
