{
  Регрессия #1482: чистая логика HTTP-команд DRAW_SUPERLINE / DRAW_CIRCLE.
  Проверяет разбор запросов (объект и короткая форма), режимы круга
  CR/CD/2P/3P как у команды Circle, геометрию (длины, окружность по трём
  точкам), коды ошибок, контракты JSON-ответов и то, что имена переменных
  суперлинии совпадают с юнитом superline.pas.
  Исходник в UTF-8 без $codepage: литералы остаются байтами UTF-8, как в ZCAD.
  Запуск: fpc -Fu../../cad_source/zcad/velec/IPCserver test_draw.pas
}
program test_draw;

{$mode objfpc}{$H+}

uses
  SysUtils, Classes, Math, fpjson, jsonparser, uzvhttpdraw;

const
  SUPERLINE_UNIT =
    'environment/runtimefiles/AllCPU-AllOS/zcadelectrotech/data/rtl/objdefunits/superline.pas';
  METHOD2LT_SCRIPT =
    'environment/runtimefiles/AllCPU-AllOS/zcadelectrotech/data/preload/scripts/method2lt.sls';

var
  Failures: Integer = 0;
  Checks: Integer = 0;

{ Фиксирует результат одной проверки }
procedure Check(ACondition: Boolean; const AName: string);
begin
  Inc(Checks);
  if ACondition then
    Exit;
  Inc(Failures);
  WriteLn('FAIL: ', AName);
end;

procedure CheckEq(const AActual, AExpected, AName: string);
begin
  Check(AActual = AExpected, Format('%s: expected "%s", got "%s"',
    [AName, AExpected, AActual]));
end;

procedure CheckNum(AActual, AExpected: Double; const AName: string);
begin
  Check(SameValue(AActual, AExpected, 1e-6), Format('%s: expected %s, got %s',
    [AName, DrawFloatToStr(AExpected), DrawFloatToStr(AActual)]));
end;

// Разбирает args так же, как диспетчер POST /ipc
function SuperLine(const AArgsJSON: string): TDrawSuperLineRequest;
var
  Args: TJSONArray;
begin
  Args := TJSONArray(GetJSON(AArgsJSON));
  try
    Result := DrawSuperLineParse(Args);
  finally
    Args.Free;
  end;
end;

function Circle(const AArgsJSON: string): TDrawCircleRequest;
var
  Args: TJSONArray;
begin
  Args := TJSONArray(GetJSON(AArgsJSON));
  try
    Result := DrawCircleParse(Args);
  finally
    Args.Free;
  end;
end;

{ Код ошибки разбора или '' при успехе }
function SuperLineError(const AArgsJSON: string): string;
begin
  Result := '';
  try
    SuperLine(AArgsJSON);
  except
    on E: EDrawRequest do
      Result := E.Code;
  end;
end;

function CircleError(const AArgsJSON: string): string;
begin
  Result := '';
  try
    Circle(AArgsJSON);
  except
    on E: EDrawRequest do
      Result := E.Code;
  end;
end;

function Pt(AX, AY, AZ: Double): TDrawPoint;
begin
  Result.X := AX;
  Result.Y := AY;
  Result.Z := AZ;
end;

procedure TestGeometry;
var
  Pts: TDrawPoints;
  C: TDrawPoint;
  R: Double;
begin
  CheckNum(DrawDistance(Pt(0, 0, 0), Pt(3, 4, 0)), 5, 'distance 3-4-5');
  CheckNum(DrawDistance(Pt(1, 2, 3), Pt(1, 2, 3)), 0, 'distance zero');
  Pts := nil;
  SetLength(Pts, 3);
  Pts[0] := Pt(0, 0, 0);
  Pts[1] := Pt(1000, 0, 0);
  Pts[2] := Pt(1000, 500, 0);
  CheckNum(DrawPolylineLength(Pts), 1500, 'polyline length');
  SetLength(Pts, 1);
  CheckNum(DrawPolylineLength(Pts), 0, 'one point has no length');

  CheckEq(DrawSuperLineLayerName('EL_', 'L1'), 'EL_L1', 'layer prefix + name');
  CheckEq(DrawSuperLineLayerName('', 'Кабель'), 'Кабель', 'empty prefix');

  DrawCircleFrom2Points(Pt(0, 0, 0), Pt(10, 0, 4), C, R);
  CheckNum(C.X, 5, '2P center x');
  CheckNum(C.Y, 0, '2P center y');
  CheckNum(C.Z, 2, '2P center z');
  CheckNum(R, 5, '2P radius');

  Check(DrawCircleFrom3Points(Pt(5, 0, 0), Pt(0, 5, 0), Pt(-5, 0, 0), C, R),
    '3P circle exists');
  CheckNum(C.X, 0, '3P center x');
  CheckNum(C.Y, 0, '3P center y');
  CheckNum(R, 5, '3P radius');
  { Большие координаты: считаем относительно первой точки }
  Check(DrawCircleFrom3Points(Pt(1e6 + 3, 2e6, 0), Pt(1e6, 2e6 + 3, 0),
    Pt(1e6 - 3, 2e6, 0), C, R), '3P far circle exists');
  CheckNum(C.X, 1e6, '3P far center x');
  CheckNum(C.Y, 2e6, '3P far center y');
  CheckNum(R, 3, '3P far radius');
  Check(DrawCircleFrom3Points(Pt(0, 0, 0), Pt(1, 1, 0), Pt(0, 2, 3), C, R),
    '3P with z');
  CheckNum(C.Z, 1, '3P center z is the average');
  Check(not DrawCircleFrom3Points(Pt(0, 0, 0), Pt(1, 1, 0), Pt(2, 2, 0), C, R),
    '3P collinear');
  Check(not DrawCircleFrom3Points(Pt(0, 0, 0), Pt(0, 0, 0), Pt(2, 2, 0), C, R),
    '3P coincide');
  Check(not DrawCircleFrom3Points(Pt(0, 0, 0), Pt(1000, 0, 0),
    Pt(2000, 1e-9, 0), C, R), '3P almost collinear');

  CheckEq(DrawFloatToStr(1.5), '1.5', 'float uses dot');
  CheckEq(DrawCommandName('DRAW_CIRCLE'), 'draw_circle', 'circle command name');
  CheckEq(DrawCommandName('draw_superline'), 'draw_superline', 'superline name');
end;

procedure TestSuperLineObject;
var
  R: TDrawSuperLineRequest;
begin
  R := SuperLine('[{"points": [[0,0],[1000,0],[1000,500,10]]}]');
  Check(Length(R.Points) = 3, 'three vertices');
  CheckNum(R.Points[2].Z, 10, 'z kept');
  CheckNum(R.TotalLength, 1000 + Sqrt(500 * 500 + 10 * 10), 'total length');
  Check((R.Preset = 0) and not R.HasName and not R.HasMethod and
    not R.HasChangeLayer and not R.HasChangeLineType and not R.HasLayerPrefix,
    'defaults are taken from ZCAD');
  Check(not R.Style.HasLayer and not R.Style.HasColor and not R.Style.HasLineType
    and not R.Style.Select, 'default style');
  CheckEq(R.Command, 'draw_superline', 'command');

  R := SuperLine('[{"points": [{"x":0,"y":0},{"x":5,"y":0,"z":1}],' +
    '"preset": 2, "name": "  Л1  ", "mounting_method": "open~inMetalTray",' +
    '"change_layer": true, "change_linetype": false, "layer_prefix": "EL_",' +
    '"layer": "0", "color": 256, "linetype": "Continuous", "select": true,' +
    '"values": {"CABLE_VSLMarking": "ВВГнг 3x2.5", "CABLE_VSLType": 7,' +
    '"Flag": true, "Ratio": 0.25}}]');
  Check(R.Preset = 2, 'preset');
  Check(R.HasName and (R.Name = 'Л1'), 'name trimmed (cyrillic)');
  Check(R.HasMethod and (R.Method = 'open~inMetalTray'), 'method');
  Check(R.HasChangeLayer and R.ChangeLayer, 'change_layer');
  Check(R.HasChangeLineType and not R.ChangeLineType, 'change_linetype');
  Check(R.HasLayerPrefix and (R.LayerPrefix = 'EL_'), 'prefix');
  Check(R.Style.HasLayer and (R.Style.Layer = '0'), 'layer');
  Check(R.Style.HasColor and (R.Style.Color = 256), 'color');
  Check(R.Style.HasLineType and (R.Style.LineType = 'Continuous'), 'linetype');
  Check(R.Style.Select, 'select');
  Check(Length(R.Values) = 4, 'four values');
  CheckEq(R.Values[0].VarName, 'CABLE_VSLMarking', 'value 0 name');
  CheckEq(R.Values[0].Value, 'ВВГнг 3x2.5', 'value 0 string');
  CheckEq(R.Values[1].Value, '7', 'value 1 integer');
  CheckEq(R.Values[2].Value, 'True', 'value 2 boolean');
  CheckEq(R.Values[3].Value, '0.25', 'value 3 float with dot');

  { Пустой префикс допустим: слой будет просто <имя> }
  R := SuperLine('[{"points": [[0,0],[1,0]], "layer_prefix": ""}]');
  Check(R.HasLayerPrefix and (R.LayerPrefix = ''), 'empty prefix allowed');

  { null - то же, что отсутствие поля }
  R := SuperLine('[{"points": [[0,0],[1,0]], "name": null, "color": null}]');
  Check(not R.HasName and not R.Style.HasColor, 'null means absent');

  { args[0] строкой с JSON - как у остальных команд }
  R := SuperLine('["{\"points\": [[0,0],[0,7]], \"name\": \"L2\"}"]');
  Check((Length(R.Points) = 2) and (R.Name = 'L2'), 'object in a string');
  CheckNum(R.TotalLength, 7, 'string object length');
end;

procedure TestSuperLinePositional;
var
  R: TDrawSuperLineRequest;
begin
  R := SuperLine('[0, 0, 3000, 0]');
  Check(Length(R.Points) = 2, 'positional 2 points');
  CheckNum(R.Points[1].X, 3000, 'positional x2');
  Check(not R.HasName, 'positional without name');

  R := SuperLine('[0, 0, 3000, 0, 3000, 2000, "Гр1"]');
  Check(Length(R.Points) = 3, 'positional 3 points');
  Check(R.HasName and (R.Name = 'Гр1'), 'positional name');
  CheckNum(R.TotalLength, 5000, 'positional length');
end;

procedure TestSuperLineErrors;
begin
  CheckEq(SuperLineError('[]'), DRAW_ERR_INVALID_REQUEST, 'no args');
  CheckEq(SuperLineError('[42]'), DRAW_ERR_INVALID_REQUEST, 'number instead of object');
  CheckEq(SuperLineError('["{bad"]'), DRAW_ERR_INVALID_REQUEST, 'bad json string');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "colour": 1}]'),
    DRAW_ERR_INVALID_REQUEST, 'unknown field');
  CheckEq(SuperLineError('[{}]'), DRAW_ERR_INVALID_POINTS, 'no points');
  CheckEq(SuperLineError('[{"points": [[0,0]]}]'), DRAW_ERR_INVALID_POINTS,
    'one point');
  CheckEq(SuperLineError('[{"points": [[0,0],[0,0]]}]'), DRAW_ERR_INVALID_POINTS,
    'zero-length segment');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0],[1,0]]}]'),
    DRAW_ERR_INVALID_POINTS, 'zero-length second segment');
  CheckEq(SuperLineError('[{"points": [[0,"a"],[1,0]]}]'), DRAW_ERR_INVALID_POINTS,
    'string coordinate');
  CheckEq(SuperLineError('[{"points": [[0],[1,0]]}]'), DRAW_ERR_INVALID_POINTS,
    'short point');
  CheckEq(SuperLineError('[{"points": [[0,0,0,0],[1,0]]}]'), DRAW_ERR_INVALID_POINTS,
    'long point');
  CheckEq(SuperLineError('[{"points": [{"x":0},{"x":1,"y":0}]}]'),
    DRAW_ERR_INVALID_POINTS, 'object point without y');
  CheckEq(SuperLineError('[{"points": [{"x":0,"y":0,"w":1},{"x":1,"y":0}]}]'),
    DRAW_ERR_INVALID_POINTS, 'object point with unknown key');
  CheckEq(SuperLineError('[{"points": "0,0"}]'), DRAW_ERR_INVALID_POINTS,
    'points not an array');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "preset": 4}]'),
    DRAW_ERR_INVALID_VALUE, 'preset 4');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "preset": 1.5}]'),
    DRAW_ERR_INVALID_VALUE, 'float preset');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "name": "  "}]'),
    DRAW_ERR_INVALID_VALUE, 'blank name');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "name": "a\nb"}]'),
    DRAW_ERR_INVALID_VALUE, 'multi-line name');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "name": 5}]'),
    DRAW_ERR_INVALID_REQUEST, 'numeric name');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "mounting_method": ""}]'),
    DRAW_ERR_INVALID_VALUE, 'empty method');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "change_layer": 1}]'),
    DRAW_ERR_INVALID_REQUEST, 'change_layer not boolean');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "color": 257}]'),
    DRAW_ERR_INVALID_VALUE, 'color 257');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "color": -1}]'),
    DRAW_ERR_INVALID_VALUE, 'color -1');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "color": 1.5}]'),
    DRAW_ERR_INVALID_VALUE, 'float color');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "values": []}]'),
    DRAW_ERR_INVALID_REQUEST, 'values not an object');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "values": {"1x": "a"}}]'),
    DRAW_ERR_INVALID_VALUE, 'bad variable name');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "values": {"Имя": "a"}}]'),
    DRAW_ERR_INVALID_VALUE, 'cyrillic variable name');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "values": {"A": [1]}}]'),
    DRAW_ERR_INVALID_VALUE, 'array value');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "values": {"A": "x\ny"}}]'),
    DRAW_ERR_INVALID_VALUE, 'multi-line value');
  CheckEq(SuperLineError('[{"points": [[0,0],[1,0]], "values": {"nmo_name": "a"}}]'),
    DRAW_ERR_INVALID_REQUEST, 'NMO_Name only with field name');
  CheckEq(SuperLineError(
    '[{"points": [[0,0],[1,0]], "values": {"CABLE_MountingMethod": "-"}}]'),
    DRAW_ERR_INVALID_REQUEST, 'method only with field mounting_method');
  CheckEq(SuperLineError('[0, 0, 1]'), DRAW_ERR_INVALID_REQUEST,
    'positional odd count');
  CheckEq(SuperLineError('[0, 0, "L1"]'), DRAW_ERR_INVALID_REQUEST,
    'positional one point');
  CheckEq(SuperLineError('[0, 0, 1, "y"]'), DRAW_ERR_INVALID_REQUEST,
    'positional string coordinate');
  CheckEq(SuperLineError('[0, 0, 1, 0, 5, "L"]'), DRAW_ERR_INVALID_REQUEST,
    'positional odd count before name');
  CheckEq(SuperLineError('[0, 0, true, 1]'), DRAW_ERR_INVALID_POINTS,
    'positional boolean coordinate');
  CheckEq(SuperLineError('[0, 0, 0, 0]'), DRAW_ERR_INVALID_POINTS,
    'positional zero length');
  CheckEq(SuperLineError('[0, 0, 1, 0, " "]'), DRAW_ERR_INVALID_VALUE,
    'positional blank name');
end;

procedure TestSuperLineLimit;
var
  S: TStringBuilder;
  I: Integer;
begin
  S := TStringBuilder.Create;
  try
    S.Append('[{"points": [');
    for I := 0 to DRAW_MAX_POINTS do begin
      if I > 0 then
        S.Append(',');
      S.Append(Format('[%d,0]', [I]));
    end;
    S.Append(']}]');
    CheckEq(SuperLineError(S.ToString), DRAW_ERR_INVALID_POINTS, 'too many points');
  finally
    S.Free;
  end;
end;

procedure TestCircle;
var
  R: TDrawCircleRequest;
begin
  R := Circle('[{"center": [100, 200], "radius": 50}]');
  CheckEq(R.Mode, 'CR', 'inferred CR');
  CheckNum(R.Center.X, 100, 'CR center x');
  CheckNum(R.Radius, 50, 'CR radius');
  CheckEq(R.Command, 'draw_circle', 'circle command');

  R := Circle('[{"mode": "cd", "center": {"x":1,"y":2,"z":3}, "diameter": 30,' +
    '"layer": "EL", "color": 1, "linetype": "DASHED", "select": true}]');
  CheckEq(R.Mode, 'CD', 'explicit cd upper-cased');
  CheckNum(R.Radius, 15, 'CD radius');
  CheckNum(R.Center.Z, 3, 'CD center z');
  Check(R.Style.HasLayer and (R.Style.Layer = 'EL') and R.Style.HasColor and
    (R.Style.Color = 1) and R.Style.HasLineType and (R.Style.LineType = 'DASHED')
    and R.Style.Select, 'circle style');

  R := Circle('[{"diameter": 8, "center": [0,0]}]');
  CheckEq(R.Mode, 'CD', 'inferred CD');
  CheckNum(R.Radius, 4, 'inferred CD radius');

  R := Circle('[{"points": [[0,0],[0,10]]}]');
  CheckEq(R.Mode, '2P', 'inferred 2P');
  CheckNum(R.Center.Y, 5, '2P center');
  CheckNum(R.Radius, 5, '2P radius');
  Check(Length(R.Points) = 2, '2P keeps points');

  R := Circle('[{"mode": "3P", "points": [[10,0],[0,10],[-10,0]]}]');
  CheckEq(R.Mode, '3P', 'explicit 3P');
  CheckNum(R.Center.X, 0, '3P center x');
  CheckNum(R.Radius, 10, '3P radius');

  R := Circle('[{"points": [[10,0],[0,10],[-10,0]]}]');
  CheckEq(R.Mode, '3P', 'inferred 3P');

  { Короткая форма как у старой CIRCLE }
  R := Circle('[5, 6, 7]');
  CheckEq(R.Mode, 'CR', 'positional CR');
  CheckNum(R.Center.X, 5, 'positional x');
  CheckNum(R.Radius, 7, 'positional radius');

  R := Circle('["{\"center\": [0,0], \"radius\": 2}"]');
  CheckNum(R.Radius, 2, 'object in a string');
end;

procedure TestCircleErrors;
begin
  CheckEq(CircleError('[]'), DRAW_ERR_INVALID_REQUEST, 'no args');
  CheckEq(CircleError('[1, 2]'), DRAW_ERR_INVALID_REQUEST, 'two positional');
  CheckEq(CircleError('[1, 2, 3, 4]'), DRAW_ERR_INVALID_REQUEST, 'four positional');
  CheckEq(CircleError('[1, "a", 3]'), DRAW_ERR_INVALID_REQUEST, 'string positional');
  CheckEq(CircleError('[1, 2, 0]'), DRAW_ERR_INVALID_RADIUS, 'positional zero radius');
  CheckEq(CircleError('[1, 2, -3]'), DRAW_ERR_INVALID_RADIUS, 'negative radius');
  CheckEq(CircleError('[{"center": [0,0], "radius": 1, "r": 1}]'),
    DRAW_ERR_INVALID_REQUEST, 'unknown field');
  CheckEq(CircleError('[{"center": [0,0]}]'), DRAW_ERR_INVALID_RADIUS, 'no radius');
  CheckEq(CircleError('[{"radius": 5}]'), DRAW_ERR_INVALID_POINTS, 'no center');
  CheckEq(CircleError('[{"center": [0,0], "radius": 0}]'), DRAW_ERR_INVALID_RADIUS,
    'zero radius');
  CheckEq(CircleError('[{"center": [0,0], "radius": "5"}]'), DRAW_ERR_INVALID_RADIUS,
    'string radius');
  CheckEq(CircleError('[{"center": [0,0], "radius": 5, "diameter": 10}]'),
    DRAW_ERR_INVALID_MODE, 'radius and diameter');
  CheckEq(CircleError('[{"mode": "CD", "center": [0,0], "radius": 5}]'),
    DRAW_ERR_INVALID_MODE, 'CD with radius');
  CheckEq(CircleError('[{"mode": "CR", "center": [0,0], "diameter": 5}]'),
    DRAW_ERR_INVALID_MODE, 'CR with diameter');
  CheckEq(CircleError('[{"mode": "TTR", "center": [0,0], "radius": 5}]'),
    DRAW_ERR_INVALID_MODE, 'unknown mode');
  CheckEq(CircleError('[{"mode": "CR", "points": [[0,0],[1,0]], "radius": 5}]'),
    DRAW_ERR_INVALID_MODE, 'CR with points');
  CheckEq(CircleError('[{"points": [[0,0],[1,0]], "center": [0,0]}]'),
    DRAW_ERR_INVALID_MODE, 'points with center');
  CheckEq(CircleError('[{"points": [[0,0],[1,0]], "radius": 3}]'),
    DRAW_ERR_INVALID_MODE, 'points with radius');
  CheckEq(CircleError('[{"points": [[0,0]]}]'), DRAW_ERR_INVALID_POINTS, 'one point');
  CheckEq(CircleError('[{"points": [[0,0],[1,0],[2,1],[3,3]]}]'),
    DRAW_ERR_INVALID_POINTS, 'four points');
  CheckEq(CircleError('[{"mode": "3P", "points": [[0,0],[1,0]]}]'),
    DRAW_ERR_INVALID_POINTS, '3P with two points');
  CheckEq(CircleError('[{"mode": "2P", "points": [[0,0],[1,0],[0,1]]}]'),
    DRAW_ERR_INVALID_POINTS, '2P with three points');
  CheckEq(CircleError('[{"points": [[1,1,0],[1,1,5]]}]'), DRAW_ERR_INVALID_RADIUS,
    '2P coincide in XY');
  CheckEq(CircleError('[{"points": [[0,0],[1,1],[2,2]]}]'),
    DRAW_ERR_COLLINEAR_POINTS, '3P collinear');
  CheckEq(CircleError('[{"points": [[0,0],[0,0],[2,2]]}]'),
    DRAW_ERR_COLLINEAR_POINTS, '3P coincide');
  CheckEq(CircleError('[{"center": [0,0], "radius": 1, "color": 300}]'),
    DRAW_ERR_INVALID_VALUE, 'circle color');
  CheckEq(CircleError('[{"center": [0,0], "radius": 1, "layer": ""}]'),
    DRAW_ERR_INVALID_VALUE, 'circle empty layer');
  CheckEq(CircleError('[{"center": [0,0], "radius": 1, "select": "yes"}]'),
    DRAW_ERR_INVALID_REQUEST, 'circle select not boolean');
end;

procedure TestJSON;
var
  SL: TDrawSuperLineRequest;
  C: TDrawCircleRequest;
  A: TDrawApplied;
  Data: TJSONData;
  Obj: TJSONObject;
begin
  SL := SuperLine('[{"points": [[0,0],[3000,0],[3000,4000]], "preset": 1,' +
    '"values": {"CABLE_VSLMarking": "M1"}}]');
  A := Default(TDrawApplied);
  A.Name := 'Л1';
  A.Method := 'open~inMetalTray';
  A.Layer := 'EL_Л1';
  A.LineType := 'cablotok';
  A.Color := 256;
  A.ChangeLayer := True;
  A.ChangeLineType := True;
  DrawAddWarning(A, 'Layer "x" not found');
  Data := GetJSON(DrawSuperLineSuccessJSON(SL, A, False));
  try
    Obj := TJSONObject(Data);
    Check(Obj.Booleans['ok'], 'superline ok');
    CheckEq(Obj.Strings['command'], 'draw_superline', 'superline command');
    Check(Obj.Integers['count'] = 2, 'superline count');
    Check(Obj.Arrays['points'].Count = 3, 'superline points');
    Check(Obj.Arrays['segments'].Count = 2, 'superline segments');
    CheckNum(Obj.Arrays['segments'].Objects[1].Floats['length'], 4000,
      'segment length');
    CheckNum(Obj.Arrays['segments'].Objects[1].Arrays['start'].Floats[0], 3000,
      'segment start');
    CheckNum(Obj.Floats['total_length'], 7000, 'total length');
    Check(Obj.Integers['preset'] = 1, 'preset in json');
    CheckEq(Obj.Strings['name'], 'Л1', 'name in json');
    CheckEq(Obj.Strings['mounting_method'], 'open~inMetalTray', 'method in json');
    CheckEq(Obj.Strings['layer'], 'EL_Л1', 'layer in json');
    CheckEq(Obj.Strings['linetype'], 'cablotok', 'linetype in json');
    Check(Obj.Integers['color'] = 256, 'color in json');
    Check(Obj.Booleans['change_layer'] and Obj.Booleans['change_linetype'],
      'flags in json');
    CheckEq(Obj.Objects['variables'].Strings['NMO_Name'], 'Л1', 'variables name');
    CheckEq(Obj.Objects['variables'].Strings['CABLE_MountingMethod'],
      'open~inMetalTray', 'variables method');
    CheckEq(Obj.Objects['variables'].Strings['CABLE_VSLMarking'], 'M1',
      'variables value');
    Check(Obj.Arrays['warnings'].Count = 1, 'warnings');
    Check(not Obj.Booleans['batch'], 'batch false');
    CheckEq(Obj.Strings['message'], 'Superlines created', 'message');
  finally
    Data.Free;
  end;

  SL := SuperLine('[0, 0, 1, 0]');
  Data := GetJSON(DrawSuperLineSuccessJSON(SL, Default(TDrawApplied), True));
  try
    Obj := TJSONObject(Data);
    Check(Obj.Booleans['batch'], 'batch true');
    Check(Obj.Nulls['preset'], 'no preset is null');
    CheckEq(Obj.Strings['message'], 'Superline queued, it will be added by END_BATCH',
      'batch message');
  finally
    Data.Free;
  end;

  C := Circle('[{"points": [[0,0],[10,0]]}]');
  A := Default(TDrawApplied);
  A.Layer := '0';
  A.LineType := 'ByLayer';
  A.Color := 256;
  Data := GetJSON(DrawCircleSuccessJSON(C, A, False));
  try
    Obj := TJSONObject(Data);
    Check(Obj.Booleans['ok'], 'circle ok');
    CheckEq(Obj.Strings['command'], 'draw_circle', 'circle command json');
    CheckEq(Obj.Strings['mode'], '2P', 'circle mode json');
    CheckNum(Obj.Arrays['center'].Floats[0], 5, 'circle center json');
    CheckNum(Obj.Floats['radius'], 5, 'circle radius json');
    CheckNum(Obj.Floats['diameter'], 10, 'circle diameter json');
    CheckNum(Obj.Floats['circumference'], 10 * Pi, 'circumference');
    CheckNum(Obj.Floats['area'], 25 * Pi, 'area');
    CheckNum(Obj.Objects['bbox'].Arrays['min'].Floats[1], -5, 'bbox min');
    CheckNum(Obj.Objects['bbox'].Arrays['max'].Floats[0], 10, 'bbox max');
    Check(Obj.Arrays['points'].Count = 2, 'circle points json');
    CheckEq(Obj.Strings['layer'], '0', 'circle layer json');
    Check(Obj.Arrays['warnings'].Count = 0, 'no warnings');
    CheckEq(Obj.Strings['message'], 'Circle created', 'circle message');
  finally
    Data.Free;
  end;

  C := Circle('[0, 0, 1]');
  Data := GetJSON(DrawCircleSuccessJSON(C, A, True));
  try
    Obj := TJSONObject(Data);
    Check(Obj.Find('points') = nil, 'CR has no points');
    Check(Obj.Booleans['batch'], 'circle batch');
  finally
    Data.Free;
  end;

  CheckEq(DrawErrorCodeOf(DrawErrorJSON('draw_circle', 'NO_DOCUMENT', 'x')),
    'NO_DOCUMENT', 'error json code');
  CheckEq(DrawErrorCodeOf(DrawCircleSuccessJSON(C, A, False)), '',
    'success has no code');
  CheckEq(DrawErrorCodeOf('not json'), '', 'garbage has no code');
end;

{ Имена переменных, которые задают поля name и mounting_method, должны
  существовать в юните superline - иначе ZCAD их не найдёт }
procedure TestSuperLineUnit;
var
  Lines: TStringList;
  Path: string;
begin
  Path := SUPERLINE_UNIT;
  if not FileExists(Path) then
    Path := '../../' + SUPERLINE_UNIT;
  Check(FileExists(Path), 'superline.pas found');
  if not FileExists(Path) then
    Exit;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(Path);
    Check(Pos(DRAW_SL_VAR_NAME + ':String', Lines.Text) > 0,
      'superline.pas declares NMO_Name');
    Check(Pos(DRAW_SL_VAR_METHOD + ':TDCableMountingMethod', Lines.Text) > 0,
      'superline.pas declares CABLE_MountingMethod');
    Check(Pos(DRAW_SL_VAR_METHOD + ':=''' + DRAW_SL_METHOD_NONE + '''', Lines.Text) > 0,
      'superline.pas default method is "-"');
  finally
    Lines.Free;
  end;
end;

{ Тип линии по методу монтажа берётся скриптом method2lt (как в DrawSuperLine);
  проверяем, что скрипт на месте и соответствия из DRAW_SUPERLINE.md в нём есть }
procedure TestMethod2ltScript;
const
  PAIRS: array[0..10, 0..1] of string = (
    ('hidden~inPipeMetal', 'cabtruba'),
    ('hidden~underPlaster', 'ByLayer'),
    ('open~inMetalTray', 'cablotok'),
    ('open~inCableChannel', 'cabkorob'),
    ('open~inPipePVC', 'cabtruba'),
    ('land~lowCable', 'Cable_N'),
    ('land~highCable', 'Cable_W'),
    ('land~OutLight', 'Cable_V'),
    ('land~inPipeFutlyr', 'Futlyr'),
    ('land~lowWire', 'Wire_0.4kV'),
    ('land~highWire', 'Wire_10kV'));
var
  Lines: TStringList;
  Path, Text, Rule: string;
  i, P: Integer;
begin
  Path := METHOD2LT_SCRIPT;
  if not FileExists(Path) then
    Path := '../../' + METHOD2LT_SCRIPT;
  Check(FileExists(Path), 'method2lt.sls found');
  if not FileExists(Path) then
    Exit;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(Path);
    Text := Lines.Text;
    for i := Low(PAIRS) to High(PAIRS) do begin
      Rule := 'Input = ''' + PAIRS[i, 0] + '''';
      P := Pos(Rule, Text);
      Check(P > 0, 'method2lt.sls handles ' + PAIRS[i, 0]);
      if P > 0 then
        Check(Pos('Output:=''' + PAIRS[i, 1] + '''', Copy(Text, P, 80)) > 0,
          'method2lt.sls maps ' + PAIRS[i, 0] + ' to ' + PAIRS[i, 1]);
    end;
    Check(Pos('Input = ''' + DRAW_SL_METHOD_NONE + '''', Text) = 0,
      'method2lt.sls has no linetype for "-"');
  finally
    Lines.Free;
  end;
end;

begin
  { ZCAD работает с UTF-8 строками RTL (LazUTF8); повторяем это в тесте }
  SetMultiByteConversionCodePage(CP_UTF8);
  DefaultSystemCodePage := CP_UTF8;
  TestGeometry;
  TestSuperLineObject;
  TestSuperLinePositional;
  TestSuperLineErrors;
  TestSuperLineLimit;
  TestCircle;
  TestCircleErrors;
  TestJSON;
  TestSuperLineUnit;
  TestMethod2ltScript;
  WriteLn(Format('%d checks, %d failures', [Checks, Failures]));
  if Failures > 0 then
    Halt(1);
end.
