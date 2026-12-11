module Cube where

import Prelude

import Data.Tuple
import Data.Array (mapWithIndex, (!!), snoc, dropEnd, length, modifyAt)
import Data.Maybe (Maybe(..), fromMaybe)

import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Elements as HEL
import Halogen.HTML.Properties as HP

import Math (cos, sin)
import Halogen.Svg.Attributes as SA
import Halogen.Svg.Elements as SE

-- Core Types 

-- Data types used for creating the cube
type Distance = Number

type Angle = Number

type Point2D =
  { x :: Distance
  , y :: Distance
  }

type Point3D =
  { x :: Distance
  , y :: Distance
  , z :: Distance
  }

type Edge = Tuple Int Int

type Shape =
  { vertices :: Array Point3D
  , edges :: Array Edge
  }

type Angle3D =
  { xa :: Angle
  , ya :: Angle
  , za :: Angle
  }

type AngVelocity3D = Angle3D -- velocity = angle/sec

type Cube =
  { shape :: Shape
  , angVel :: AngVelocity3D
  , forward :: Boolean
  , activeAxis :: Maybe Axis -- Per-cube axis override; Nothing enables all axes.
  }

data Axis = X | Y | Z

-- Model / State
-- changed state from Cube to Array Cube to allow for multiple cubes to be rendered and manipulated at once
-- Problem 3: keep the cube array together with the last selected global axis.
-- Each cube stores its own active axis so local controls can override a global command.
-- Nothing initially preserves the original rotation along all three axes.
type State =
  { cubes :: Array Cube
  , activeAxis :: Maybe Axis
  }

-- Values

-- Fixed values and constants for calculations

viewBoxSize :: Number
viewBoxSize = 600.0

viewCenter :: Point2D
viewCenter =
  { x: viewBoxSize / 2.0
  , y: viewBoxSize / 2.0
  }

frameRate :: Number
frameRate = 200.0

oneDegInRad :: Angle
oneDegInRad = 0.01745329255

tenDegInRad :: Angle
tenDegInRad = oneDegInRad * 10.0

accelerateBy :: Number
accelerateBy = oneDegInRad * 500.0

speedIncFactor :: Number
speedIncFactor = 10.0

speedDecFactor :: Number
speedDecFactor = 0.8

dampenPercent :: Number
dampenPercent = 1.0 - (0.9/frameRate)-- Dampening disabled to maintain continuous rotation.
-- Previous formula (1.0 - 0.9 / frameRate) 

initCube :: Cube
initCube =
  { shape:
      { vertices:
          [ { x:  100.0, y:  100.0, z:  100.0 }
          , { x: -100.0, y:  100.0, z:  100.0 }
          , { x:  100.0, y: -100.0, z:  100.0 }
          , { x: -100.0, y: -100.0, z:  100.0 }
          , { x:  100.0, y:  100.0, z: -100.0 }
          , { x: -100.0, y:  100.0, z: -100.0 }
          , { x:  100.0, y: -100.0, z: -100.0 }
          , { x: -100.0, y: -100.0, z: -100.0 }
          ]
      , edges:
          [ Tuple 0 1
          , Tuple 0 2
          , Tuple 0 4
          , Tuple 1 5
          , Tuple 1 3
          , Tuple 2 3
          , Tuple 2 6
          , Tuple 4 5
          , Tuple 4 6
          , Tuple 3 7
          , Tuple 6 7
          , Tuple 5 7
          ]
      }
  , angVel:
      { xa: tenDegInRad
      , ya: tenDegInRad
      , za: tenDegInRad
      }
  , forward: true
  , activeAxis: Nothing
  }

data Query a = Tick a | Other a

-- Events
--Added indexing of cube to target specific cube for manipulation
-- Addcube and RemoveCube are global actions that affect the entire state of cubes so no Int is needed for them
data Action
  = IncAngVelocity Int Axis
  | IncSpeed Int
  | DecSpeed Int
  | Reverse Int
  | AddCube
  | RemoveCube
  -- Global axis selection applies to every cube, so no index is required.
  | RotateAll Axis

-- Should be the function to render the cube 
cubes :: forall query input output m. H.Component Query input output m
cubes =
    H.mkComponent
        { initialState: const initialState
        , render
        , eval: H.mkEval $ H.defaultEval 
              { 
                handleAction = handleAction 
              , handleQuery = handleQuery
              }
        }
    where
        initialState :: State
        initialState = { cubes: [initCube], activeAxis: Nothing }
        -- assigned initialState an array of cubes

        render :: forall m. State -> H.ComponentHTML Action () m
        render = renderView

        -- Applies a local action to the cube at the given index
        --Earlier Runfunction used to apply the action to the given cube, but since there are multiple cubes now,we need to identify
        -- the particular cube to apply the action to, hence the index is passed as an argument to runFunction
        runFunction :: Int -> (Cube -> Cube) -> H.HalogenM State Action () output m Unit
        runFunction index fn = do
          H.modify_ (\state -> state { cubes = fromMaybe state.cubes (modifyAt index fn state.cubes) })

        -- handleAction is passed index in case of local cube event and no index in case of global event, 
        --so that the action can be applied to the entire state

        handleAction :: Action -> H.HalogenM State Action () output m Unit
        handleAction query = case query of
            IncAngVelocity index axis -> runFunction index (\c -> incAngVelocity axis c)
            IncSpeed index -> runFunction index incSpeed
            DecSpeed index -> runFunction index decSpeed
            Reverse index -> runFunction index reverseCube
            AddCube -> H.modify_ addCube
            RemoveCube -> H.modify_ removeCube
            -- Select the axis for every cube and initiate rotation without local input.
            -- Preserve direction and any velocity already above the starting minimum.
            RotateAll axis ->
             H.modify_ (\state ->
              state
               { activeAxis = Just axis
               , cubes = map (startRotation axis) state.cubes
               })
        handleQuery :: forall m a message. Query a -> H.HalogenM State Action () message m (Maybe a)
        handleQuery = case _ of
          Tick a -> do
            -- Every frame uses each cube's own active axis, velocity and direction.
            _ <- H.modify (\state -> state { cubes = map tick state.cubes })
            pure (Just a)
          Other a -> 
            pure (Just a)

-- Adds a new cube to the existing array of cubes
addCube :: State -> State
addCube state =
  -- A new cube follows the last global command, if one has been issued.
  let newCube = case state.activeAxis of
        Nothing -> initCube
        Just axis -> startRotation axis initCube
  in state { cubes = snoc state.cubes newCube }

-- Removes the last cube while retaining at least one cube
removeCube :: State -> State
removeCube state =
  if length state.cubes > 1 then
    state { cubes = dropEnd 1 state.cubes }
  else
    state

-- function to change the velocity of the cube along a given axis
-- Restore three-axis rotation for this cube only, so local controls remain visible.
incAngVelocity :: Axis -> Cube -> Cube
incAngVelocity axis c = do
  let {xa, ya, za} = c.angVel
  case axis of
    X -> c { activeAxis = Nothing, angVel { xa = xa + accelerateBy } }
    Y -> c { activeAxis = Nothing, angVel { ya = ya + accelerateBy } }
    Z -> c { activeAxis = Nothing, angVel { za = za + accelerateBy } }

-- increases the overall speed while preserving the relative velocities of all three axes
incSpeed :: Cube -> Cube
incSpeed c = do
  let {xa, ya, za} = c.angVel
  c { angVel
        { xa = xa * speedIncFactor
        , ya = ya * speedIncFactor
        , za = za * speedIncFactor
        }
    }

-- decreases the overall speed while preserving the relative velocities of all three axes
decSpeed :: Cube -> Cube
decSpeed c = do
  let {xa, ya, za} = c.angVel
  c { angVel
        { xa = xa * speedDecFactor
        , ya = ya * speedDecFactor
        , za = za * speedDecFactor
        }
    }

-- Initiates rotation along the selected axis and stores that axis on the cube
-- Provides a minimum angular velocity to ensure visible rotation
-- Preserves higher existing velocities and individual direction

startRotation :: Axis -> Cube -> Cube
startRotation axis c = do
  let {xa, ya, za} = c.angVel

  case axis of
    X -> c { activeAxis = Just X, angVel { xa = max xa accelerateBy } }
    Y -> c { activeAxis = Just Y, angVel { ya = max ya accelerateBy } }
    Z -> c { activeAxis = Just Z, angVel { za = max za accelerateBy } }

reverseCube :: Cube -> Cube
reverseCube c =
  c { forward = not c.forward }

-- generates the new cube based on the change in rotation and angular velocity, should be called every frame 
--tick :: Cube -> Cube
--tick c =  do
  --let angVel = c.angVel
    --  {vertices, edges} = c.shape
      --newShape =
        --{ edges : edges
        --, vertices: rotateShape vertices (anglePerFrame angVel)
       -- }
      --newCube = c
        --{ angVel = dampenAngVelocity angVel
        --, shape = newShape
        --}
  --newCube

-- Problem 3: each cube determines which rotation angles are applied each frame.
tick :: Cube -> Cube
tick c = do
  let angVel = c.angVel
      {vertices, edges} = c.shape

      direction =
        if c.forward then 1.0 else -1.0

      frameAngle = anglePerFrame angVel

      directedAngle =
        { xa: frameAngle.xa * direction
        , ya: frameAngle.ya * direction
        , za: frameAngle.za * direction
        }

      -- Set the other two angles to zero when a global axis is selected.
      -- Nothing keeps the original three-axis rotation behaviour.
      selectedAngle = case c.activeAxis of
        Nothing -> directedAngle
        Just X -> { xa: directedAngle.xa, ya: 0.0, za: 0.0 }
        Just Y -> { xa: 0.0, ya: directedAngle.ya, za: 0.0 }
        Just Z -> { xa: 0.0, ya: 0.0, za: directedAngle.za }

      newShape =
        { edges : edges
        , vertices: rotateShape vertices selectedAngle
        }

      newCube = c
        { angVel = dampenAngVelocity angVel
        , shape = newShape
        }

  newCube

-- rotates the entire cube -> dependent on rotate function for rotating individual points
rotateShape :: Array Point3D -> AngVelocity3D -> Array Point3D
rotateShape vertices ang =
  map (rotate ang) vertices

-- rotates every individual point based on the rotation axis and angle -> Dependent on rotateInPlane for rotating in 2D plane
rotate :: AngVelocity3D -> Point3D -> Point3D
rotate { xa, ya, za } = rotateX xa >>> rotateY ya >>> rotateZ za
  where
    rotateX ang {x,y,z} = let Tuple ny nz = rotateInPlane y z ang in { x, y:ny, z:nz }
    rotateY ang {x,y,z} = let Tuple nx nz = rotateInPlane x z ang in { x:nx, y, z:nz }
    rotateZ ang {x,y,z} = let Tuple nx ny = rotateInPlane x y ang in { x:nx, y:ny, z }

-- takes 2 coordinates of the point and angle of rotation -> Generates a new tuple of new coordinate after rotation
    rotateInPlane :: Number -> Number -> Number -> Tuple Number Number
    rotateInPlane axis1 axis2 ang =
      Tuple (axis1 * cos(ang) - axis2 * sin(ang)) (axis2 * cos(ang) + axis1 * sin(ang))

-- how much to rotate the cube in each frame based on the angular velocity and frame rate
anglePerFrame :: AngVelocity3D -> Angle3D
anglePerFrame {xa, ya, za} =
  { xa: xa / frameRate
  , ya: ya / frameRate
  , za: za / frameRate
  }

-- should be used for slowing down the cube rotation over time, dependent on dampenPercent constant
dampenAngVelocity :: AngVelocity3D -> AngVelocity3D
dampenAngVelocity {xa, ya, za} =
    { xa: dampen xa
    , ya: dampen ya
    , za: dampen za
    }
  where
    dampen :: Number -> Number
    dampen ang = ang * dampenPercent -- Basics.max 0 (ang-drpf)

---------------------------------------------------------------------------------------
-- Renders all the cubes present in the state
renderView :: forall m. State -> H.ComponentHTML Action () m
renderView state =
  HH.div []
    ( [ HH.div []
          [ HH.h3 [] [ HH.text "Global rotation controls" ]
          , HH.button [ HE.onClick (\_ -> RotateAll X) ] [ HH.text "Rotate X" ]
          , HH.button [ HE.onClick (\_ -> RotateAll Y) ] [ HH.text "Rotate Y" ]
          , HH.button [ HE.onClick (\_ -> RotateAll Z) ] [ HH.text "Rotate Z" ]
          , HH.p [] [ HH.text ("" <> axisLabel state.activeAxis) ]
          ]
      ] <> mapWithIndex renderCube state.cubes
    )
  where
    -- Display the last global command; individual cubes may override it.
    axisLabel :: Maybe Axis -> String
    axisLabel = case _ of
      Nothing -> "All axes"
      Just X -> "X"
      Just Y -> "Y"
      Just Z -> "Z"


-- Renders an individual cube with local and global controls
renderCube :: forall m. Int -> Cube -> H.ComponentHTML Action () m
renderCube index state = let
        {vertices, edges} = state.shape
        vert2Ds = map project vertices
    in
        HH.div [] $
        [ HH.h3 []
            [ HH.text ("") ]

        -- Local acceleration restores independent three-axis rotation for this cube.
        , renderButton "rotX++" (IncAngVelocity index X)
        , renderButton "rotY++" (IncAngVelocity index Y)
        , renderButton "rotZ++" (IncAngVelocity index Z)
        , renderButton "Reverse" (Reverse index)
        , renderButton "speed++" (IncSpeed index)
        , renderButton "speed--" (DecSpeed index)
        , renderButton "Add Cube" AddCube
        , renderButton "Remove Cube" RemoveCube
        ]
        <>
        [ SE.svg
            [ SA.viewBox 0.0 0.0 viewBoxSize viewBoxSize ]
            [ SE.g []
                (drawCube edges vert2Ds)
            ]
        ]
    where
        renderButton label query =
            HH.button
            [ HP.title label
            , HE.onClick (\_ -> query)
            ]
            [ HH.text label ]

        -- parallel projection
        project :: Point3D -> Point2D
        project p =
            { x: p.x + viewCenter.x
            , y: p.y + viewCenter.y
            }

-- draws the edges and vertices of the cube based on the projected 2D points and edges
        drawCube :: forall m. Array Edge -> Array Point2D -> Array (H.ComponentHTML Action () m)
        drawCube edges vert2Ds =
            drawEdges edges vert2Ds <> drawVertices vert2Ds

        drawEdges :: forall m. Array Edge -> Array Point2D -> Array (H.ComponentHTML Action () m)
        drawEdges edges verts = let
            connectedVerts = map (\(Tuple v1 v2) -> Tuple (verts !! v1) (verts !! v2)) edges
            in
            map (\(Tuple v1 v2) -> drawLine (getPoint v1) (getPoint v2)) connectedVerts

        getPoint :: Maybe Point2D -> Point2D
        getPoint maybePoint = let
            default = { x: 100.0, y: 100.0 }
            in
            fromMaybe default maybePoint

-- draws the vertices of the cube based on the projected 2D points
        drawVertices :: forall m. Array Point2D -> Array (H.ComponentHTML Action () m)
        drawVertices vert2Ds =
            mapWithIndex drawVertex vert2Ds

-- draws a line between 2 points in 2D space, used for drawing the edges of the cube
        drawLine :: forall m. Point2D -> Point2D -> H.ComponentHTML Action () m
        drawLine a b =
            SE.line 
            [
              SA.x1 a.x
            , SA.x2 b.x
            , SA.y1 a.y
            , SA.y2 b.y
            , SA.stroke $ Just (SA.RGB 50 50 50)
            ]

        drawVertex :: forall m. Int -> Point2D -> H.ComponentHTML Action () m
        drawVertex idx {x, y} = SE.g []
            [ SE.text
                [ SA.x $ x + 5.0
                , SA.y $ y - 5.0
                , SA.fill $ Just (SA.RGB 150 150 150)
                ]
                [ HH.text $ show idx ]
            , SE.circle
                [ SA.r 3.0
                , SA.cx x
                , SA.cy y
                , SA.fill $ Just (SA.RGB 100 100 100)
                ]
            ]