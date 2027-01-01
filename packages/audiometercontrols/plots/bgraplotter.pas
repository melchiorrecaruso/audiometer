// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRAPlotter;

{$mode objfpc}{$H+}

interface

uses Classes, BGRACustomPlotter;

type
  { Palette component (registered by AudioMeterControlsReg): the behavior is in
    the reusable base, this class publishes all of it. Names, order, types and
    defaults are the LFM schema (see SCHEMA.md), checked by
    tests/regression/plotstreaming. Specialized diagrams derive from
    TCustomBGRAPlotter instead and publish only what defines them. }
  TBGRAPlotter = class(TCustomBGRAPlotter)
  published
    property Align;
    property Anchors;
    property BorderSpacing;
    property Constraints;
    property Cursor;
    property Hint;
    property ParentShowHint;
    property Color;
    property Font;
    property ParentColor;
    property ParentFont;
    property PopupMenu;
    property ShowHint;
    property Visible;
    property Enabled;
    property OnClick;
    property OnDblClick;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
    property OnMouseEnter;
    property OnMouseLeave;
    property OnMouseWheel;
    property OnResize;
    property Border;
    property Interaction;
    property Viewport;
    property Shapes;
    property OnShapeClick;
    property ValueTip;
    property OnDrawPlot;
    property OnDrawOverlay;
    property OnRenderError;
    property OnViewportChanged;
    property OnCursorMove;
    property OnWorldMouseMove;
    property PrimaryAxes;
    property SecondaryAxes;
    property Title;
    property Legend;
    property PlotColor;
    property PlotMargin;
  end;

implementation

end.
