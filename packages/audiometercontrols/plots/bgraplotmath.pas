// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRAPlotMath;

{$mode objfpc}{$H+}

interface

uses BGRAPlotTypes;

const
  PlotGeometryTolerance = 1E-9; // absolute distance in world units

type
  TBGRAPlotIntersection = (piNone, piPoint, piOverlap);

function PlotClipInfiniteLine(const A, B: TBGRAPlotPoint;
  const Bounds: TBGRAPlotBounds; out S: TBGRAPlotSegment): boolean;

function PlotClipSegment(var A, B: TBGRAPlotPoint;
  const Bounds: TBGRAPlotBounds): boolean;
function PlotClipPolygon(const Points: array of TBGRAPlotPoint;
  const Bounds: TBGRAPlotBounds): TBGRAPlotPoints;
function PlotDistance(const A, B: TBGRAPlotPoint): double;
function PlotMidpoint(const A, B: TBGRAPlotPoint): TBGRAPlotPoint;
function PlotAngle(const A, B: TBGRAPlotPoint): double;
function PlotProjection(const P, A, B: TBGRAPlotPoint;
  ClampToSegment: boolean = False): TBGRAPlotPoint;
function PlotSegmentDistance(const P, A, B: TBGRAPlotPoint): double;
function PlotLineIntersection(const A, B, C, D: TBGRAPlotPoint;
  out P: TBGRAPlotPoint; Tolerance: double = PlotGeometryTolerance): boolean;
function PlotSegmentIntersection(const A, B, C, D: TBGRAPlotPoint;
  out P, Q: TBGRAPlotPoint; Tolerance: double = PlotGeometryTolerance):
  TBGRAPlotIntersection;
function PlotPointInPolygon(const P: TBGRAPlotPoint;
  const Points: array of TBGRAPlotPoint;
  Tolerance: double = PlotGeometryTolerance): boolean;
function PlotPointInCircle(const P, Center: TBGRAPlotPoint; Radius: double;
  Tolerance: double = PlotGeometryTolerance): boolean;
function PlotPolygonArea(const Points: array of TBGRAPlotPoint): double;
function PlotPolygonPerimeter(const Points: array of TBGRAPlotPoint): double;
function PlotPointsBounds(const Points: array of TBGRAPlotPoint;
  out B: TBGRAPlotBounds): boolean;
function PlotTransformPoint(const P: TBGRAPlotPoint;
  M11, M12, M21, M22, DX, DY: double): TBGRAPlotPoint;

implementation

uses Math;

procedure CheckPoint(const P: TBGRAPlotPoint);
begin
  if not PlotPointFinite(P) then
    raise EBGRAPlotError.Create('Geometry requires finite coordinates');
end;

procedure CheckTolerance(T: double);
begin
  if not PlotFinite(T) or (T < 0) then
    raise EBGRAPlotError.Create('Invalid geometry tolerance');
end;

procedure CheckClipBounds(const B: TBGRAPlotBounds);
begin
  CheckPoint(PlotPoint(B.XMin, B.YMin));
  CheckPoint(PlotPoint(B.XMax, B.YMax));
  if (B.XMax <= B.XMin) or (B.YMax <= B.YMin) then
    raise EBGRAPlotError.Create('Clip bounds must increase');
end;

function PlotClipInfiniteLine(const A, B: TBGRAPlotPoint;
  const Bounds: TBGRAPlotBounds; out S: TBGRAPlotSegment): boolean;
var
  DX, DY, C: extended;
  Count: integer;

  procedure Candidate(X, Y: extended);
  var
    P: TBGRAPlotPoint;
  begin
    if (X < Bounds.XMin) or (X > Bounds.XMax) or (Y < Bounds.YMin) or
      (Y > Bounds.YMax) then Exit;
    P := PlotPoint(X, Y);
    if Count = 0 then S.A := P
    else if (P.X = S.A.X) and (P.Y = S.A.Y) then Exit;
    S.B := P;
    Inc(Count);
  end;

begin
  CheckClipBounds(Bounds);
  S := Default(TBGRAPlotSegment);
  if not PlotPointFinite(A) or not PlotPointFinite(B) then Exit(False);
  DX := extended(B.X) - A.X;
  DY := extended(B.Y) - A.Y;
  if (DX = 0) and (DY = 0) then Exit(False);
  // Intersect DX*y - DY*x = C with the four sides, in world coordinates.
  C := DX * A.Y - DY * A.X;
  Count := 0;
  if DX <> 0 then
  begin
    Candidate(Bounds.XMin, (C + DY * Bounds.XMin) / DX);
    Candidate(Bounds.XMax, (C + DY * Bounds.XMax) / DX);
  end;
  if (DY <> 0) and (Count < 2) then
  begin
    Candidate((DX * Bounds.YMin - C) / DY, Bounds.YMin);
    if Count < 2 then Candidate((DX * Bounds.YMax - C) / DY, Bounds.YMax);
  end;
  Result := Count > 0;
end;

function ClipInside(const P: TBGRAPlotPoint; Edge: integer;
  const B: TBGRAPlotBounds): boolean;
begin
  case Edge of
    0: Result := P.X >= B.XMin;
    1: Result := P.X <= B.XMax;
    2: Result := P.Y >= B.YMin;
    else
      Result := P.Y <= B.YMax;
  end;
end;

function ClipIntersection(const A, B: TBGRAPlotPoint; Edge: integer;
  const Bounds: TBGRAPlotBounds): TBGRAPlotPoint;
var
  U, V, Limit, Scale, T, DU, DV: double;
  P, Q: TBGRAPlotPoint;
begin
  if Edge < 2 then
  begin
    U := A.X;
    V := B.X;
    if Edge = 0 then Limit := Bounds.XMin
    else
      Limit := Bounds.XMax;
  end
  else
  begin
    U := A.Y;
    V := B.Y;
    if Edge = 2 then Limit := Bounds.YMin
    else
      Limit := Bounds.YMax;
  end;
  // Normalize before subtraction to avoid overflowing opposite distant endpoints.
  Scale := Max(Abs(U), Max(Abs(V), Abs(Limit)));
  DU := Limit / Scale - U / Scale;
  DV := Limit / Scale - V / Scale;
  P := A;
  Q := B;
  // Interpolate from the nearer endpoint: 1-t can round to zero on long rays.
  if Abs(DU) > Abs(DV) then
  begin
    P := B;
    Q := A;
    T := DV / (DV - DU);
  end
  else
    T := DU / (DU - DV);
  T := EnsureRange(T, 0, 1);
  Result := PlotPoint(P.X * (1 - T) + Q.X * T, P.Y * (1 - T) + Q.Y * T);
  if Edge < 2 then Result.X := Limit
  else
    Result.Y := Limit;
end;

function PlotClipSegment(var A, B: TBGRAPlotPoint;
  const Bounds: TBGRAPlotBounds): boolean;
var
  Edge: integer;
  IA, IB: boolean;
begin
  Result := False;
  CheckClipBounds(Bounds);
  if not PlotPointFinite(A) or not PlotPointFinite(B) then Exit;
  for Edge := 0 to 3 do
  begin
    IA := ClipInside(A, Edge, Bounds);
    IB := ClipInside(B, Edge, Bounds);
    if not IA and not IB then Exit;
    if IA <> IB then
      if IA then B := ClipIntersection(A, B, Edge, Bounds)
      else
        A := ClipIntersection(A, B, Edge, Bounds);
  end;
  Result := True;
end;

function PlotClipPolygon(const Points: array of TBGRAPlotPoint;
  const Bounds: TBGRAPlotBounds): TBGRAPlotPoints;
var
  Input: TBGRAPlotPoints;
  A, B: TBGRAPlotPoint;
  Edge, I, N: integer;
  IA, IB: boolean;

  procedure Append(const P: TBGRAPlotPoint);
  begin
    if N = Length(Result) then SetLength(Result, Max(16, N * 2));
    Result[N] := P;
    Inc(N);
  end;

begin
  Result := nil;
  CheckClipBounds(Bounds);
  for I := 0 to High(Points) do if not PlotPointFinite(Points[I]) then Exit;
  SetLength(Result, Length(Points));
  for I := 0 to High(Points) do Result[I] := Points[I];
  for Edge := 0 to 3 do
  begin
    if Length(Result) = 0 then Exit;
    Input := Result;
    Result := nil;
    N := 0;
    A := Input[High(Input)];
    IA := ClipInside(A, Edge, Bounds);
    for I := 0 to High(Input) do
    begin
      B := Input[I];
      IB := ClipInside(B, Edge, Bounds);
      if IA <> IB then Append(ClipIntersection(A, B, Edge, Bounds));
      if IB then Append(B);
      A := B;
      IA := IB;
    end;
    SetLength(Result, N);
  end;
end;

function Cross(X, Y, U, V: double): double;
begin
  Result := X * V - Y * U;
end;

function PlotDistance(const A, B: TBGRAPlotPoint): double;
begin
  CheckPoint(A);
  CheckPoint(B);
  Result := Hypot(B.X - A.X, B.Y - A.Y);
end;

function PlotMidpoint(const A, B: TBGRAPlotPoint): TBGRAPlotPoint;
begin
  CheckPoint(A);
  CheckPoint(B);
  Result := PlotPoint(A.X / 2 + B.X / 2, A.Y / 2 + B.Y / 2);
end;

function PlotAngle(const A, B: TBGRAPlotPoint): double;
begin
  CheckPoint(A);
  CheckPoint(B);
  Result := ArcTan2(B.Y - A.Y, B.X - A.X);
end;

function PlotProjection(const P, A, B: TBGRAPlotPoint;
  ClampToSegment: boolean): TBGRAPlotPoint;
var
  L, T, DX, DY: double;
begin
  CheckPoint(P);
  L := PlotDistance(A, B);
  if L = 0 then Exit(A);
  DX := (B.X - A.X) / L;
  DY := (B.Y - A.Y) / L;
  T := (P.X - A.X) * DX + (P.Y - A.Y) * DY;
  if ClampToSegment then T := EnsureRange(T, 0, L);
  Result := PlotPoint(A.X + T * DX, A.Y + T * DY);
end;

function PlotSegmentDistance(const P, A, B: TBGRAPlotPoint): double;
begin
  Result := PlotDistance(P, PlotProjection(P, A, B, True));
end;

function PlotLineIntersection(const A, B, C, D: TBGRAPlotPoint;
  out P: TBGRAPlotPoint; Tolerance: double): boolean;
var
  L1, L2, UX, UY, VX, VY, Den, T: double;
begin
  CheckTolerance(Tolerance);
  L1 := PlotDistance(A, B);
  L2 := PlotDistance(C, D);
  P := PlotPoint(0, 0);
  Result := False;
  if (L1 <= Tolerance) or (L2 <= Tolerance) then Exit;
  UX := (B.X - A.X) / L1;
  UY := (B.Y - A.Y) / L1;
  VX := (D.X - C.X) / L2;
  VY := (D.Y - C.Y) / L2;
  Den := Cross(UX, UY, VX, VY);
  // Directions closer than floating-point angular resolution are parallel.
  if Abs(Den) <= 1E-14 then Exit;
  T := Cross(C.X - A.X, C.Y - A.Y, VX, VY) / Den;
  P := PlotPoint(A.X + T * UX, A.Y + T * UY);
  Result := PlotPointFinite(P);
end;

function PlotSegmentIntersection(const A, B, C, D: TBGRAPlotPoint;
  out P, Q: TBGRAPlotPoint; Tolerance: double): TBGRAPlotIntersection;
var
  L1, L2, UX, UY, T0, T1, Lo, Hi: double;
begin
  CheckTolerance(Tolerance);
  L1 := PlotDistance(A, B);
  L2 := PlotDistance(C, D);
  P := PlotPoint(0, 0);
  Q := P;
  Result := piNone;
  if L1 <= Tolerance then
  begin
    if PlotSegmentDistance(A, C, D) <= Tolerance then
    begin
      P := A;
      Q := A;
      Result := piPoint;
    end;
    Exit;
  end;
  if L2 <= Tolerance then
  begin
    if PlotSegmentDistance(C, A, B) <= Tolerance then
    begin
      P := C;
      Q := C;
      Result := piPoint;
    end;
    Exit;
  end;
  if PlotLineIntersection(A, B, C, D, P, Tolerance) then
  begin
    if (PlotSegmentDistance(P, A, B) <= Tolerance) and
      (PlotSegmentDistance(P, C, D) <= Tolerance) then
    begin
      Q := P;
      Result := piPoint;
    end;
    Exit;
  end;
  UX := (B.X - A.X) / L1;
  UY := (B.Y - A.Y) / L1;
  if (Abs(Cross(C.X - A.X, C.Y - A.Y, UX, UY)) > Tolerance) or
    (Abs(Cross(D.X - A.X, D.Y - A.Y, UX, UY)) > Tolerance) then Exit;
  T0 := (C.X - A.X) * UX + (C.Y - A.Y) * UY;
  T1 := (D.X - A.X) * UX + (D.Y - A.Y) * UY;
  Lo := Max(0, Min(T0, T1));
  Hi := Min(L1, Max(T0, T1));
  if Lo > Hi + Tolerance then Exit;
  P := PlotPoint(A.X + Lo * UX, A.Y + Lo * UY);
  Q := PlotPoint(A.X + Hi * UX, A.Y + Hi * UY);
  if Hi - Lo <= Tolerance then
  begin
    P := PlotMidpoint(P, Q);
    Q := P;
    Result := piPoint;
  end
  else
    Result := piOverlap;
end;

function PlotPointInPolygon(const P: TBGRAPlotPoint;
  const Points: array of TBGRAPlotPoint; Tolerance: double): boolean;
var
  I, J: integer;
begin
  CheckTolerance(Tolerance);
  Result := False;
  if (Length(Points) < 3) or not PlotPointFinite(P) then Exit;
  for I := 0 to High(Points) do if not PlotPointFinite(Points[I]) then Exit;
  // A degenerate closed chain has no interior, but its boundary is included.
  J := High(Points);
  for I := 0 to High(Points) do
  begin
    if PlotSegmentDistance(P, Points[J], Points[I]) <= Tolerance then Exit(True);
    if ((Points[I].Y > P.Y) <> (Points[J].Y > P.Y)) and
      (P.X < (Points[J].X - Points[I].X) * (P.Y - Points[I].Y) /
      (Points[J].Y - Points[I].Y) + Points[I].X) then Result := not Result;
    J := I;
  end;
end;

function PlotPointInCircle(const P, Center: TBGRAPlotPoint; Radius: double;
  Tolerance: double): boolean;
begin
  CheckTolerance(Tolerance);
  if not PlotFinite(Radius) or (Radius < 0) then
    raise EBGRAPlotError.Create('Invalid radius');
  Result := PlotDistance(P, Center) <= Radius + Tolerance;
end;

function PlotPolygonArea(const Points: array of TBGRAPlotPoint): double;
var
  I: integer;
begin
  Result := 0;
  for I := 0 to High(Points) do CheckPoint(Points[I]);
  // Triangulate relative to the first point, reducing cancellation on translation.
  for I := 1 to High(Points) - 1 do
    Result := Result + Cross(Points[I].X - Points[0].X, Points[I].Y -
      Points[0].Y, Points[I + 1].X - Points[0].X, Points[I + 1].Y - Points[0].Y) / 2;
  Result := Abs(Result);
end;

function PlotPolygonPerimeter(const Points: array of TBGRAPlotPoint): double;
var
  I, J: integer;
begin
  Result := 0;
  J := High(Points);
  for I := 0 to High(Points) do
  begin
    Result := Result + PlotDistance(Points[J], Points[I]);
    J := I;
  end;
end;

function PlotPointsBounds(const Points: array of TBGRAPlotPoint;
  out B: TBGRAPlotBounds): boolean;
var
  P: TBGRAPlotPoint;
begin
  B := PlotBounds(0, 0, 0, 0);
  Result := Length(Points) > 0;
  if not Result then Exit;
  B := PlotBounds(Points[0].X, Points[0].Y, Points[0].X, Points[0].Y);
  for P in Points do
  begin
    CheckPoint(P);
    B.XMin := Min(B.XMin, P.X);
    B.XMax := Max(B.XMax, P.X);
    B.YMin := Min(B.YMin, P.Y);
    B.YMax := Max(B.YMax, P.Y);
  end;
end;

function PlotTransformPoint(const P: TBGRAPlotPoint;
  M11, M12, M21, M22, DX, DY: double): TBGRAPlotPoint;
begin
  CheckPoint(P);
  Result := PlotPoint(M11 * P.X + M12 * P.Y + DX, M21 * P.X + M22 * P.Y + DY);
  CheckPoint(Result);
end;

end.
