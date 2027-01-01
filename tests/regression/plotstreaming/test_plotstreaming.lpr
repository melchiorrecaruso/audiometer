program test_plotstreaming;

{ LFM schema of TBGRAPlotter: the published properties are frozen in
  schema.inc, and everything published survives a write and a read.
  After an intended change of the schema, regenerate the list with
    test_plotstreaming --schema > schema.inc }

{$mode objfpc}{$H+}

uses Interfaces, Classes, SysUtils, StrUtils, TypInfo, Forms, Controls, Graphics,
  LResources, BCColors, BGRACustomPlotter, BGRAPlotter, BGRAPlotTypes,
  BGRAPlotCanvas, BGRAPlotShapes;

const
  Schema: array of string = (
  {$I schema.inc}
  );

type
  { In place of the form: what the plotters of the LFM files refer to. Not a
    TForm, which cannot be created without a GUI. }
  TStreamHost = class(TCustomControl)
  published
    procedure DrawPlot(Sender: TObject; ACanvas: TBGRAPlotCanvas);
  end;

  { Specialized diagram: publishes only what defines it. }
  TTestDiagram = class(TCustomBGRAPlotter)
  private
    FSides: integer;
  public
    constructor Create(AOwner: TComponent); override;
  published
    property Title;
    property Sides: integer read FSides write FSides default 3;
  end;

  TPlotClass = class of TCustomBGRAPlotter;

constructor TTestDiagram.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FSides := 3;
end;

procedure TStreamHost.DrawPlot(Sender: TObject; ACanvas: TBGRAPlotCanvas);
begin
end;

procedure Fail(const Msg: string; const Args: array of const);
begin
  raise Exception.CreateFmt(Msg, Args);
end;

{ --- RTTI walk --- }

{ Classes of the component itself; the others (fonts, LCL) are leaves. }
function IsPlotPart(Obj: TObject): boolean;
begin
  Result := (Obj <> nil) and (Pos('TBGRAPlot', Obj.ClassName) = 1);
end;

{ The name of a specialized generic ends with a compiler-dependent part. }
function TypeText(Info: PTypeInfo): string;
begin
  Result := Info^.Name;
  if Pos('<', Result) > 0 then Result := Copy(Result, 1, Pos('<', Result) - 1);
  if Pos('$', Result) > 0 then Result := Copy(Result, 1, Pos('$', Result) - 1);
end;

function DefaultText(P: PPropInfo): string;
var
  Settings: TFormatSettings;
begin
  Settings := DefaultFormatSettings;
  Settings.DecimalSeparator := '.';
  Result := '';
  case P^.PropType^.Kind of
    tkInteger, tkChar, tkEnumeration, tkBool, tkSet, tkFloat:
      if P^.Default = longint($80000000) then Result := ' nodefault'
      else if P^.PropType^.Kind in [tkEnumeration, tkBool] then
        Result := ' default ' + GetEnumName(P^.PropType, P^.Default)
      else if P^.PropType^.Kind = tkFloat then
        Result := ' default ' + FloatToStrF(PSingle(@P^.Default)^, ffGeneral, 7, 0, Settings)
      else
        Result := ' default ' + IntToStr(P^.Default);
  end;
  if (P^.PropProcs shr 4) and 3 <> ptConst then Result := Result + ' stored by method'
  else if P^.StoredProc = nil then Result := Result + ' stored False';
end;

{ Properties in streaming order: "Path: Type default Value". Values: also
  the enumerations; otherwise only the paths of the leaves. }
procedure Walk(Obj: TObject; const Path: string; Lines, Leaves, Enums: TStrings);
var
  List: PPropList;
  P: PPropInfo;
  I, J: integer;
  Child: TObject;
  Name, S: string;
begin
  for I := 0 to GetPropList(Obj, List) - 1 do
  begin
    P := List^[I];
    Name := Path + P^.Name;
    if Lines <> nil then Lines.Add(Name + ': ' + TypeText(P^.PropType) + DefaultText(P));
    if P^.PropType^.Kind = tkClass then
    begin
      Child := GetObjectProp(Obj, P);
      if IsPlotPart(Child) then
      begin
        if Child is TCollection then
          for J := 0 to TCollection(Child).Count - 1 do
            Walk(TCollection(Child).Items[J], Name + '[' + IntToStr(J) + '].', Lines, Leaves, Enums)
        else
          Walk(Child, Name + '.', Lines, Leaves, Enums);
        Continue;
      end;
    end
    else if (Enums <> nil) and (P^.PropType^.Kind = tkEnumeration) and
      (Pos('TBGRAPlot', P^.PropType^.Name) = 1) then
    begin
      S := '';
      for J := 0 to GetEnumNameCount(P^.PropType) - 1 do
        S := S + ', ' + GetEnumName(P^.PropType, J);
      S := P^.PropType^.Name + ' = (' + Copy(S, 3, MaxInt) + ')';
      if Enums.IndexOf(S) < 0 then Enums.Add(S);
    end;
    if Leaves <> nil then Leaves.Add(Name);
  end;
  if List <> nil then FreeMem(List);
end;

{ The object that has the last property of Path. }
function Resolve(Obj: TObject; Path: string; out P: PPropInfo): TObject;
var
  Name: string;
  I, Index: integer;
begin
  Result := Obj;
  repeat
    I := Pos('.', Path);
    if I = 0 then Name := Path
    else
      Name := Copy(Path, 1, I - 1);
    Delete(Path, 1, Length(Name) + 1);
    Index := -1;
    if Pos('[', Name) > 0 then
    begin
      Index := StrToInt(Copy(Name, Pos('[', Name) + 1, Length(Name) - Pos('[', Name) - 1));
      Name := Copy(Name, 1, Pos('[', Name) - 1);
    end;
    P := GetPropInfo(Result, Name);
    if P = nil then Fail('No property %s', [Name]);
    if Path = '' then Exit;
    Result := GetObjectProp(Result, P);
    if Index >= 0 then Result := TCollection(Result).Items[Index];
  until False;
end;

function ValueOf(Plot: TObject; const Path: string): string;
var
  P: PPropInfo;
  Obj, V: TObject;
  Q: TBCColorValue;
begin
  Obj := Resolve(Plot, Path, P);
  case P^.PropType^.Kind of
    { The text form of the LCL keeps 15 digits. }
    tkFloat: Str(GetFloatProp(Obj, P): 21, Result);
    tkSString, tkLString, tkAString: Result := GetStrProp(Obj, P);
    tkMethod: Result := HexStr(GetMethodProp(Obj, P).Code);
    tkClass:
    begin
      V := GetObjectProp(Obj, P);
      if V is TBCCustomColor then
      begin
        Q := TBCCustomColor(V).Value;
        Result := GetEnumName(TypeInfo(TBCSymbolicColor), Ord(Q.Kind)) +
          Format(' %d %d %d %d', [Q.Red, Q.Green, Q.Blue, Q.Alpha]);
      end
      else if V is TFont then
        Result := TFont(V).Name + ' ' + IntToStr(TFont(V).Height) + ' ' +
          ColorToString(TFont(V).Color) + ' ' + IntToStr(longint(TFont(V).Style))
      else if V = nil then Result := 'nil'
      else
        Result := V.ClassName;
    end;
    else
      Result := IntToStr(GetOrdProp(Obj, P));
  end;
end;

{ --- Streaming, with the reader and writer of the IDE --- }

function ToText(Root: TComponent; Ancestor: TComponent = nil): string;
var
  Bin: TMemoryStream;
  Txt: TStringStream;
  Writer: TWriter;
  DestroyDriver: boolean;
begin
  Bin := TMemoryStream.Create;
  Txt := TStringStream.Create('');
  try
    DestroyDriver := False;
    Writer := CreateLRSWriter(Bin, DestroyDriver);
    try
      Writer.WriteDescendent(Root, Ancestor);
    finally
      if DestroyDriver then Writer.Driver.Free;
      Writer.Free;
    end;
    Bin.Position := 0;
    LRSObjectBinaryToText(Bin, Txt);
    Result := Txt.DataString;
  finally
    Txt.Free;
    Bin.Free;
  end;
end;

procedure FromText(const S: string; Root: TComponent);
var
  Bin: TMemoryStream;
  Txt: TStringStream;
  Reader: TReader;
  DestroyDriver: boolean;
begin
  Txt := TStringStream.Create(S);
  Bin := TMemoryStream.Create;
  try
    LRSObjectTextToBinary(Txt, Bin);
    Bin.Position := 0;
    DestroyDriver := False;
    Reader := CreateLRSReader(Bin, DestroyDriver);
    try
      Reader.ReadRootComponent(Root);
    finally
      if DestroyDriver then Reader.Driver.Free;
      Reader.Free;
    end;
  finally
    Bin.Free;
    Txt.Free;
  end;
end;

procedure CheckSameText(const Step, Expected, Actual: string);
var
  A, B: TStringList;
  I: integer;
  SA, SB: string;
begin
  A := TStringList.Create;
  B := TStringList.Create;
  try
    A.Text := Expected;
    B.Text := Actual;
    for I := 0 to A.Count + B.Count do
    begin
      SA := '(end)';
      SB := '(end)';
      if I < A.Count then SA := A[I];
      if I < B.Count then SB := B[I];
      if SA <> SB then Fail('%s, line %d: "%s", expected "%s"', [Step, I + 1, SB, SA]);
      if (I >= A.Count) and (I >= B.Count) then Break;
    end;
  finally
    B.Free;
    A.Free;
  end;
end;

{ Writes and reads Plot: same text and same values. Comparing the values
  too catches properties that the writer omits. }
procedure CheckRoundTrip(const Step: string; Plot: TCustomBGRAPlotter);
var
  Copied: TCustomBGRAPlotter;
  Leaves, Found: TStringList;
  Text, Leaf: string;
begin
  Text := ToText(Plot);
  Copied := TPlotClass(Plot.ClassType).Create(nil);
  Leaves := TStringList.Create;
  Found := TStringList.Create;
  try
    FromText(Text, Copied);
    CheckSameText(Step, Text, ToText(Copied));
    Walk(Plot, '', nil, Leaves, nil);
    Walk(Copied, '', nil, Found, nil);
    CheckSameText(Step + ', properties', Leaves.Text, Found.Text);
    for Leaf in Leaves do
      if ValueOf(Plot, Leaf) <> ValueOf(Copied, Leaf) then
        Fail('%s: %s loaded as "%s", expected "%s"',
          [Step, Leaf, ValueOf(Copied, Leaf), ValueOf(Plot, Leaf)]);
  finally
    Found.Free;
    Leaves.Free;
    Copied.Free;
  end;
end;

{ --- Tests --- }

{ A plotter with one shape. The limits are valid for every scale. }
function NewPlot: TBGRAPlotter;
var
  Shape: TBGRAPlotShape;
begin
  Result := TBGRAPlotter.Create(nil);
  Result.Name := 'Plot';
  Result.Viewport.SetRanges(PlotBounds(1, 1, 10, 10), PlotBounds(1, 1, 10, 10));
  Shape := Result.Shapes.Add(shPolyline);
  Shape.AddPoint(0, 3);
end;

{ Without the properties of every LCL control: they depend on the LCL and on
  the target (e.g. the type of Tag). }
procedure GetSchema(Lines: TStrings);
var
  Plot: TBGRAPlotter;
  Enums: TStringList;
  I: integer;
begin
  Plot := NewPlot;
  Enums := TStringList.Create;
  try
    Walk(Plot, '', Lines, nil, Enums);
    for I := Lines.Count - 1 downto 0 do
      if GetPropInfo(TCustomControl, Copy(Lines[I], 1, Pos(':', Lines[I]) - 1)) <> nil then
        Lines.Delete(I);
    Lines.AddStrings(Enums);
  finally
    Enums.Free;
    Plot.Free;
  end;
end;

procedure PrintSchema;
var
  Lines: TStringList;
  I: integer;
begin
  Lines := TStringList.Create;
  try
    GetSchema(Lines);
    for I := 0 to Lines.Count - 1 do
      if I < Lines.Count - 1 then WriteLn('  ', QuotedStr(Lines[I]), ',')
      else
        WriteLn('  ', QuotedStr(Lines[I]));
  finally
    Lines.Free;
  end;
end;

procedure CheckSchema;
var
  Expected, Actual: TStringList;
  S: string;
  Separator: char;
begin
  Expected := TStringList.Create;
  Actual := TStringList.Create;
  Separator := DefaultFormatSettings.DecimalSeparator;
  try
    for S in Schema do Expected.Add(S);
    GetSchema(Actual);
    CheckSameText('Published schema', Expected.Text, Actual.Text);
    { Whatever the locale. }
    DefaultFormatSettings.DecimalSeparator := ',';
    Actual.Clear;
    GetSchema(Actual);
    CheckSameText('Published schema, decimal comma', Expected.Text, Actual.Text);
  finally
    DefaultFormatSettings.DecimalSeparator := Separator;
    Actual.Free;
    Expected.Free;
  end;
end;

{ What the RTTI does not tell: the initial values of strings and fonts, and
  when the properties "stored by method" are written. A new initial value
  would change the files that omit the old one. }
procedure CheckConditional;
var
  Plot: TBGRAPlotter;
  Shape: TBGRAPlotShape;
  Axis: string;

  procedure CheckValue(const Path, Expected: string);
  begin
    if ValueOf(Plot, Path) <> Expected then
      Fail('Initial %s is "%s", expected "%s"', [Path, ValueOf(Plot, Path), Expected]);
  end;

  procedure CheckWritten(const Step, Name: string; Written: boolean);
  begin
    if (Pos('  ' + Name, ToText(Plot)) > 0) <> Written then
      Fail('%s: %s written is %s', [Step, Name, BoolToStr(not Written, True)]);
  end;

begin
  Plot := TBGRAPlotter.Create(nil);
  try
    for Axis in ['PrimaryAxes.X', 'PrimaryAxes.Y', 'SecondaryAxes.X', 'SecondaryAxes.Y'] do
    begin
      CheckValue(Axis + '.Ticks.LabelFormat', '0.###');
      CheckWritten('Initial format', Axis + '.Ticks.LabelFormat', False);
      SetStrProp(GetObjectProp(GetObjectProp(GetObjectProp(Plot, Copy(Axis, 1, Length(Axis) - 2)),
        Axis[Length(Axis)]), 'Ticks'), 'LabelFormat', '0.#');
      CheckWritten('Changed format', Axis + '.Ticks.LabelFormat', True);
    end;
    for Axis in ['Font', 'ValueTip.Font', 'PrimaryAxes.Font', 'SecondaryAxes.Font',
      'Title.Font', 'Legend.Font'] do
    begin
      CheckValue(Axis, 'default 0 clDefault 0');
      CheckWritten('Initial font', Axis + '.', False);
    end;
    Plot.Title.Font.Height := -20;
    CheckWritten('Own font', 'Title.Font.Height', True);
    Plot.Title.ParentFont := True;
    CheckWritten('ParentFont', 'Title.Font.', False);

    CheckWritten('Never used', 'Shapes', False);
    if Plot.Shapes.Count <> 0 then Fail('Shapes not empty', []); // creates them
    CheckWritten('Empty', 'Shapes', False);
    Shape := Plot.Shapes.Add(shText);
    CheckWritten('One shape', 'Shapes', True);
    CheckValue('Shapes[0].TextStyle.Font.Name', 'default');
    CheckValue('Shapes[0].TextStyle.Font.Style', '0');
    CheckWritten('Initial shape font', '    TextStyle.Font.', False);
    Shape.TextStyle.Font.Height := 20;
    CheckWritten('Own shape font', '    TextStyle.Font.Height', True);
    Plot.Shapes.Clear;
    CheckWritten('Emptied', 'Shapes', False);
  finally
    Plot.Free;
  end;
end;

{ Gives a property its value number Index; False after the last one. }
function SetCandidate(Plot: TObject; const Path: string; Index: integer): boolean;
const
  Floats: array[0..4] of double = (0, 1, 2.5, 7, 20);
var
  P: PPropInfo;
  Obj, V: TObject;
begin
  Obj := Resolve(Plot, Path, P);
  Result := False;
  case P^.PropType^.Kind of
    tkSet:
    begin
      Result := Index <= 1;
      if Result then SetOrdProp(Obj, P, Index);
    end;
    tkInteger:
    begin
      Result := Index <= 2;
      if Result then SetOrdProp(Obj, P, Index * 5);
    end;
    tkEnumeration:
    begin
      Result := Index < GetEnumNameCount(P^.PropType);
      if Result then SetOrdProp(Obj, P, Index);
    end;
    tkBool:
    begin
      Result := Index <= 1;
      if Result then SetOrdProp(Obj, P, Index);
    end;
    tkFloat:
    begin
      Result := Index <= High(Floats);
      if Result then SetFloatProp(Obj, P, Floats[Index]);
    end;
    tkSString, tkLString, tkAString:
    begin
      { An empty string is never written: Ticks.LabelFormat and the font name
        of a shape, initially not empty, would load their initial value. }
      Result := Index = 0;
      if Result then SetStrProp(Obj, P, '0.00 ''quoted'' '#$C3#$A8);
    end;
    tkClass:
    begin
      V := GetObjectProp(Obj, P);
      Result := Index <= 4;
      if not Result then Exit;
      if V is TBCCustomColor then
        case Index of
          0: TBCCustomColor(V).Assign(clDefault, 255);
          1: TBCCustomColor(V).Assign(clDefault, 17);
          2: TBCCustomColor(V).Assign(clNone, 0);
          3: TBCCustomColor(V).Assign(clHighlight, 200);
          4: TBCCustomColor(V).Assign(TColor($00112233), 128);
        end
      else if V is TFont then
        case Index of
          0: TFont(V).Name := 'Arial';
          1: TFont(V).Height := -21;
          2: TFont(V).Height := 0;
          3: TFont(V).Style := [fsBold, fsItalic];
          4: TFont(V).Color := clRed;
        end
      else
        Fail('No test values for %s', [Path]);
    end;
    else
      Fail('No test values for %s', [Path]);
  end;
end;

{ Every property of the component with several values, one at a time and
  then all together. }
procedure CheckEveryProperty;
var
  Sample, Plot, Full: TBGRAPlotter;
  Leaves: TStringList;
  Leaf, Before: string;
  I, Changes: integer;
  More: boolean;
begin
  Sample := NewPlot;
  Full := NewPlot;
  Leaves := TStringList.Create;
  try
    Walk(Sample, '', nil, Leaves, nil);
    for Leaf in Leaves do
    begin
      { Only the plotter: the LCL properties are not ours. }
      if (Pos('.', Leaf) = 0) and (Leaf <> 'PlotColor') and (Leaf <> 'PlotMargin') then
        Continue;
      if (Pos('BorderSpacing.', Leaf) = 1) or (Pos('Constraints.', Leaf) = 1) then Continue;
      Before := ValueOf(Sample, Leaf);
      Changes := 0;
      I := 0;
      repeat
        Plot := NewPlot;
        More := True;
        try
          try
            More := SetCandidate(Plot, Leaf, I);
            { With ParentFont the font is not stored: leave it False. }
            if More and ((I = 0) or (RightStr(Leaf, 10) <> 'ParentFont')) then
              SetCandidate(Full, Leaf, I);
          except
            on EBGRAPlotError do // not a valid value
            begin
              Inc(I);
              Continue;
            end;
          end;
          if More then
          begin
            if ValueOf(Plot, Leaf) <> Before then Inc(Changes);
            CheckRoundTrip(Format('%s, value %d', [Leaf, I]), Plot);
          end;
        finally
          Plot.Free;
        end;
        Inc(I);
      until not More;
      if Changes = 0 then Fail('%s never changed', [Leaf]);
    end;
    CheckRoundTrip('All properties', Full);
  finally
    Leaves.Free;
    Full.Free;
    Sample.Free;
  end;
end;

procedure CheckFullPlot;
var
  Plot: TBGRAPlotter;
  Kind: TBGRAPlotShapeKind;
  Shape: TBGRAPlotShape;
  Coordinates: TBGRAPlotCoordinates;
begin
  Plot := TBGRAPlotter.Create(nil);
  try
    CheckRoundTrip('Default plotter', Plot);
    Plot.Name := 'Plot';
    Plot.Font.Height := -17;
    Plot.Viewport.SetRanges(PlotBounds(0, -5, 8, 0), PlotBounds(0, 1, 1, 1000));
    Plot.SecondaryAxes.X.Visible := True;
    Plot.SecondaryAxes.Y.Visible := True;
    Plot.SecondaryAxes.Y.Scale := psLog10;
    Plot.SecondaryAxes.X.Inverted := True;
    Plot.PrimaryAxes.Font.Name := 'Arial';
    Plot.PrimaryAxes.Font.Name := Plot.Font.Name;
    Plot.PrimaryAxes.ParentFont := True;
    Plot.Legend.Font.Style := [fsBold];
    Plot.PlotColor.Assign(clHighlight, 128);
    Plot.Title.Text := 'Title';
    for Kind in TBGRAPlotShapeKind do
      for Coordinates in TBGRAPlotCoordinates do
      begin
        Shape := Plot.Shapes.Add(Kind);
        Shape.AddPoint(0, 0);
        Shape.AddPoint(0.5, -0.25);
        Shape.AddPoint(1 / 3, 1e-300);
        Shape.AddPoint(1e300, 0);
        Shape.Coordinates := Coordinates;
        Shape.Stroke.Color.Assign(TColor($00332211), 1 + Ord(Kind));
        Shape.Fill.Color.Assign(clDefault, 0);
        Shape.Text := 'Shape';
      end;
    CheckRoundTrip('Full plotter', Plot);
  finally
    Plot.Free;
  end;
end;

{ In an inherited form a color set back to the default must be written, or
  the one of the ancestor would be loaded: colors cannot be simply "stored"
  when they differ from the default. }
procedure CheckInheritedForm;
var
  Ancestor, Plot, Loaded: TBGRAPlotter;
  Text: string;
begin
  Ancestor := NewPlot;
  Plot := NewPlot;
  Loaded := TBGRAPlotter.Create(nil);
  try
    Ancestor.PlotColor.Assign(clRed);
    Ancestor.Legend.Color.Assign(clRed);
    Plot.Legend.Color.Assign(clRed);
    Text := ToText(Plot, Ancestor);
    if (Pos('PlotColor.Color', Text) = 0) or (Pos('Legend', Text) > 0) then
      Fail('Wrong differences from the ancestor: %s', [Text]);
    FromText(ToText(Ancestor), Loaded);
    FromText(Text, Loaded);
    CheckSameText('Inherited form', ToText(Plot), ToText(Loaded));
  finally
    Loaded.Free;
    Plot.Free;
    Ancestor.Free;
  end;
end;

{ "object ...: TBGRAPlotter" blocks of an LFM, without their indentation. }
function PlotBlocks(const Text: string; out Count: integer): string;
var
  Lines: TStringList;
  S: string;
  Indent: integer;
begin
  Result := '';
  Count := 0;
  Indent := -1;
  Lines := TStringList.Create;
  try
    Lines.Text := Text;
    for S in Lines do
    begin
      if (Indent < 0) and (Pos('object ', TrimLeft(S)) = 1) and
        (Pos(': TBGRAPlotter', S) > 0) then
      begin
        Indent := Length(S) - Length(TrimLeft(S));
        Inc(Count);
      end;
      if (Indent < 0) or (Pos('PopupMenu =', TrimLeft(S)) = 1) then Continue;
      Result := Result + Copy(S, Indent + 1, MaxInt) + LineEnding;
      if S = StringOfChar(' ', Indent) + 'end' then Indent := -1;
    end;
  finally
    Lines.Free;
  end;
end;

{ The plotters of an existing LFM are written back unchanged, but for the
  PopupMenu: menus cannot be created without a GUI. }
procedure CheckFile(const FileName: string; AWidth, AHeight, Plots: integer);
var
  Host: TStreamHost;
  Source: TStringList;
  Dir, Blocks: string;
  Count: integer;
begin
  Dir := ExtractFilePath(ExpandFileName(ParamStr(0)));
  while not FileExists(Dir + FileName) do
  begin
    if Dir = ExtractFilePath(ExcludeTrailingPathDelimiter(Dir)) then
      Fail('%s not found above the test program', [FileName]);
    Dir := ExtractFilePath(ExcludeTrailingPathDelimiter(Dir));
  end;
  Source := TStringList.Create;
  Host := TStreamHost.Create(nil);
  try
    Source.LoadFromFile(Dir + FileName);
    Blocks := PlotBlocks(Source.Text, Count);
    if Count <> Plots then Fail('%s: %d plotters, expected %d', [FileName, Count, Plots]);
    FromText(Format('object Host: TStreamHost'#10'Height = %d'#10'Width = %d'#10,
      [AHeight, AWidth]) + Blocks +
      'end'#10, Host);
    CheckSameText(FileName, Blocks, PlotBlocks(ToText(Host), Count));
  finally
    Host.Free;
    Source.Free;
  end;
end;

{ A diagram derived from TCustomBGRAPlotter publishes, and streams, only
  what it chooses besides the properties of every LCL control. }
procedure CheckDiagram;
var
  Diagram: TTestDiagram;
  Base: TCustomControl;
  Expected, Actual: TStringList;
  S: string;
begin
  Diagram := TTestDiagram.Create(nil);
  Base := TCustomControl.Create(nil);
  Expected := TStringList.Create;
  Actual := TStringList.Create;
  try
    Walk(Base, '', nil, Expected, nil);
    for S in ['Title.Text', 'Title.Alignment', 'Title.Font', 'Title.ParentFont', 'Sides'] do
      Expected.Add(S);
    Walk(Diagram, '', nil, Actual, nil);
    CheckSameText('Published by the diagram', Expected.Text, Actual.Text);
    Diagram.Name := 'Diagram';
    Diagram.Title.Text := 'Hexagon';
    Diagram.Title.Font.Color := clRed;
    Diagram.Sides := 6;
    CheckRoundTrip('Diagram', Diagram);
    S := ToText(Diagram);
    if (Pos('Sides = 6', S) = 0) or (Pos('Title.Text = ''Hexagon''', S) = 0) or
      (Pos('Viewport', S) > 0) or (Pos('PrimaryAxes', S) > 0) then
      Fail('Wrong LFM of the diagram: %s', [S]);
  finally
    Actual.Free;
    Expected.Free;
    Base.Free;
    Diagram.Free;
  end;
end;

begin
  Application.Initialize;
  try
    RegisterClass(TBGRAPlotter);
    if ParamStr(1) = '--schema' then
    begin
      PrintSchema;
      Exit;
    end;
    CheckSchema;
    CheckConditional;
    CheckFullPlot;
    CheckEveryProperty;
    CheckInheritedForm;
    CheckFile('src/mainfrm.lfm', 1140, 725, 6);
    CheckFile('tests/bgraplotter_demo/dynamicrangemain.lfm', 1145, 448, 1);
    CheckDiagram;
    WriteLn('Plot streaming checks passed');
  except
    on E: Exception do
    begin
      WriteLn(StdErr, E.Message);
      Halt(1);
    end;
  end;
end.
