# Gorilla3D – Exploded View Demo

A Delphi FireMonkey demo application showing how to implement an **exploded view**
with the [Gorilla3D](https://www.gorilla3d.de) 3D add-on framework.

Exploded views help users understand complex models that consist of many sub-meshes
(engines, machines, vehicles, LEGO® sets, …). Every part of the model is moved away
from the model center, so the individual components and their arrangement become
visible. In this demo the explosion is animated, its strength can be adjusted, and
single parts can be grabbed and thrown around with the mouse.

---

## Features

- **Load almost any 3D model via drag & drop** – just drop a file onto the window.
  Supported formats:
  - Gorilla3D native loaders: `G3D`, `DAE`, `FBX`, `glTF`, `GLB`, `OBJ`, `STL`, `PLY`
  - SketchUp `SKP` (Windows x64 only)
  - CAD / exchange formats via the Mayo loaders: `STEP/STP`, `BREP/RLE/OCC`,
    `IGES/IGS`, `DXF`, `VRML/WRL/WRZ`, `X`, `3MF`, `3DS`, `AMF`, `OFF`
- **Animated explosion** – the play button explodes the model; pressing it again
  animates all parts back to their original position.
- **Adjustable explosion strength** – a trackbar (0.1 … 10) controls how far the
  parts fly apart. The animators are rebuilt on every change.
- **Interactive part dragging** – hold the left mouse button on a part and move the
  mouse to push it in screen direction (relative to the current camera orientation).
- **Mesh information on hover** – hovering a part highlights it as wireframe and
  shows a callout with its ID, vertex count, triangle count, **volume** and
  **surface area**.
- **Environment mapping** – a checkbox toggles dynamic reflections
  (`TGorillaRenderPassEnvironment`) on the loaded model.
- **Orbit camera** – smooth orbit navigation around the model; the camera is
  automatically positioned so the whole model fits into the viewport.
- **Automatic model normalization** – any loaded model is scaled to fit into a
  reference cube (size 25), so tiny and huge models behave the same.

## Requirements

| Item         | Version                                                                 |
|--------------|-------------------------------------------------------------------------|
| Delphi       | RAD Studio 12 Athens or newer (FireMonkey)                              |
| Gorilla3D    | **v1.1.9 or newer** (earlier versions contain a bug in `TGorillaMesh.Meshes` that removes meshes instead of animations, and lack the orbit navigation profile) |
| Platforms    | Windows (Win32/Win64), macOS, Android, iOS, Linux                       |

The core exploded-view logic only uses basic Gorilla3D components and should
also work with the **Gorilla3D BASIC** package. If your edition does not include
some of the loaders (e.g. the Mayo CAD loaders or the SketchUp loader), simply
remove the corresponding `Gorilla.*.Loader` units from the `uses` clause in
`Unit1.pas` and from the `CurrentFilter` constant.

## Getting started

1. Install Gorilla3D into your RAD Studio IDE.
2. Clone this repository:
   ```
   git clone https://github.com/gorilla3dfmx/Gorilla3DExplodedView.git
   ```
3. Open `ExplodedView.dproj`, select the target platform (default: Win64) and run.
4. Drag & drop a model file onto the application window.

> **Note:** The application loads `assets\room.glb` as background scene relative to
> the working directory. Run the application from the project folder (default when
> started from the IDE) or copy the `assets` folder next to the executable.

### Controls

| Action                         | Input                                   |
|--------------------------------|-----------------------------------------|
| Load model                     | Drag & drop a file onto the window      |
| Explode / collapse             | Play button (bottom left)               |
| Explosion strength             | Trackbar                                |
| Environment reflections        | Checkbox                                |
| Rotate / zoom / pan camera     | Mouse (orbit navigation)                |
| Inspect a part                 | Hover over it                           |
| Move a part                    | Left mouse button + drag on the part    |

## How it works

### Explosion algorithm

For every mesh in the model hierarchy that actually contains triangles,
`TGorillaExplodedViewAnimator` creates a `TPoint3DAnimation` on `Position.Point`:

1. Compute the center of the mesh bounding box.
2. The explosion **direction** is the normalized vector from the scene center
   (origin) to the mesh center.
3. The explosion **distance** is the distance from the scene center multiplied by
   the strength value – parts further outside fly further away, which keeps the
   overall shape recognizable.
4. Start value = original mesh position, stop value = position + direction × distance.

The original positions and explosion targets are stored, so the model can always
be reset – even after parts were dragged around by the user.

### Play / Reverse

- From the starting position, **Play** resets all animators and runs them forward.
- Otherwise the current mesh positions become the new stop values and the
  animations run inverted, so the parts move smoothly back from wherever they
  are – without position jumps.

### Dragging parts

On mouse move with the left button pressed, `PerformMeshMove` translates the 2D
mouse delta into a 3D direction using the camera's `AbsoluteLeft` and
`AbsoluteUp` vectors, clamps it, scales it with the stored explosion power of the
mesh (`TagFloat`) and starts a short linear animation. The animation destroys
itself in its `OnFinish` handler.

### Mesh volume and surface

`TExplodedViewUtils` computes

- the **volume** using the signed-tetrahedron method (sum of signed volumes of
  all triangles against the origin), and
- the **surface area** as the sum of all triangle areas (½ |AB × AC|),

recursively over all child meshes, taking the mesh scale into account.

### Important details

- **Frustum culling is disabled**, because moved parts no longer match the
  precomputed bounding boxes and could otherwise disappear.
- Textures are limited to **1024×1024** on load to keep loading times and memory
  usage low for large models.
- Hit testing is disabled for the whole model and only enabled for meshes that
  receive an animator.

## Project structure

| File                        | Description                                                            |
|-----------------------------|------------------------------------------------------------------------|
| `ExplodedView.dpr / .dproj` | Project files                                                          |
| `Unit1.pas / .fmx`          | Main form: viewport, lights, UI, model loading and mouse events        |
| `ExplodedView.Animator.pas` | `TGorillaExplodedViewAnimator` – reusable explosion/drag logic         |
| `ExplodedView.Utils.pas`    | `TExplodedViewUtils` – volume/surface calculation, drag & drop helpers, model scaling, camera fitting, environment mapping |
| `assets/`                   | Background scene, HDR environment texture and license information      |

## Using the animator in your own project

`ExplodedView.Animator.pas` and `ExplodedView.Utils.pas` have no dependency on the
demo form and can be copied into your own application:

```delphi
uses
  ExplodedView.Animator, ExplodedView.Utils;

var
  FAnimator: TGorillaExplodedViewAnimator;

// once, e.g. in FormCreate
FAnimator := TGorillaExplodedViewAnimator.Create(GorillaViewport1);
GorillaViewport1.FrustumCulling := False;

// after loading a model
FAnimator.SetupAnimators(GorillaModel1, {Strength} 1.0,
  procedure(AMesh: TGorillaMesh)
  begin
    // optional: configure each animated mesh (hit test, events, hints, ...)
    AMesh.HitTest := True;
  end);

// explode / collapse
FAnimator.Play;

// change strength
FAnimator.RecreateAnimators(GorillaModel1, 2.5);

// reset to original positions
FAnimator.Reset;

// cleanup, e.g. in FormDestroy
FreeAndNil(FAnimator);
```

## Test models & licenses

The `assets` folder contains the background scene and environment texture. Further
test models used during development are freely available on Sketchfab under the
Creative Commons Attribution license – see [`assets/license.txt`](assets/license.txt)
for titles, authors and download links.

The source code of this demo is licensed under the
[Apache License 2.0](LICENSE).

## Links

- Gorilla3D website: <https://www.gorilla3d.de>
- Gorilla3D documentation: <https://docs.gorilla3d.de>
- Support: support@gorilla3d.de
