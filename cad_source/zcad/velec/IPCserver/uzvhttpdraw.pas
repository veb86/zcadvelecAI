{
*****************************************************************************
*                                                                           *
*  This file is part of the ZCAD                                            *
*                                                                           *
*  See the file COPYING.txt, included in this distribution,                 *
*  for details about the copyright.                                         *
*                                                                           *
*  This program is distributed in the hope that it will be useful,          *
*  but WITHOUT ANY WARRANTY; without even the implied warranty of           *
*  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.                     *
*                                                                           *
*****************************************************************************
}
{
@author(Vladimir Bobrov)
}
{
  Чистая логика HTTP-команд DRAW_SUPERLINE и DRAW_CIRCLE (issue #1482).

  DRAW_SUPERLINE рисует суперлинию так же, как интерактивная команда
  DrawSuperLine: цепочка отрезков-суперлиний с переменными юнита
  «superline» (NMO_Name, CABLE_MountingMethod, ...), слоем
  <префикс><имя> и типом линии по методу монтажа (скрипт method2lt).

  DRAW_CIRCLE рисует круг так же, как интерактивная команда Circle в
  режимах CR (центр и радиус), CD (центр и диаметр), 2P (две точки
  диаметра) и 3P (три точки на окружности).

  Модуль не зависит от ZCAD: здесь разбор и проверка запроса, геометрия
  (длины, окружность по трём точкам) и JSON-ответы. Поэтому он проверяется
  обычным fpc в CI (experiments/issue1482), а создание примитивов вынесено
  в uzvhttpcmddraw.
}

{$mode objfpc}{$H+}

unit uzvhttpdraw;

interface

uses
  SysUtils, Classes, Math, fpjson, jsonparser;

const
  { Имена команд HTTP IPC и операций в JSON-ответе }
  DRAW_IPC_SUPERLINE = 'DRAW_SUPERLINE';
  DRAW_IPC_CIRCLE = 'DRAW_CIRCLE';
  DRAW_COMMAND_SUPERLINE = 'draw_superline';
  DRAW_COMMAND_CIRCLE = 'draw_circle';

  { Коды ошибок }
  DRAW_ERR_INVALID_REQUEST = 'INVALID_REQUEST';
  DRAW_ERR_INVALID_POINTS = 'INVALID_POINTS';
  DRAW_ERR_INVALID_VALUE = 'INVALID_VALUE';
  DRAW_ERR_INVALID_MODE = 'INVALID_MODE';
  DRAW_ERR_INVALID_RADIUS = 'INVALID_RADIUS';
  DRAW_ERR_COLLINEAR_POINTS = 'COLLINEAR_POINTS';
  DRAW_ERR_LAYER_NOT_FOUND = 'LAYER_NOT_FOUND';
  DRAW_ERR_LINETYPE_NOT_FOUND = 'LINETYPE_NOT_FOUND';
  DRAW_ERR_NO_DOCUMENT = 'NO_DOCUMENT';
  DRAW_ERR_CREATE_FAILED = 'CREATE_FAILED';
  DRAW_ERR_INTERNAL_ERROR = 'INTERNAL_ERROR';

  { Цвет: индекс палитры ACI, 0 = ByBlock, 256 = ByLayer }
  DRAW_COLOR_BYBLOCK = 0;
  DRAW_COLOR_BYLAYER = 256;
  DRAW_COLOR_MIN = 0;
  DRAW_COLOR_MAX = 256;

  { Ограничения геометрии }
  DRAW_MAX_POINTS = 4096;
  DRAW_EPSILON = 1e-9;
  { Относительный допуск коллинеарности для круга по трём точкам }
  DRAW_COLLINEAR_TOLERANCE = 1e-9;

  { Переменные юнита superline, которые задаются полями запроса }
  DRAW_SL_VAR_NAME = 'NMO_Name';
  DRAW_SL_VAR_METHOD = 'CABLE_MountingMethod';
  { Метод монтажа «не задан» - значение по умолчанию в superline.pas }
  DRAW_SL_METHOD_NONE = '-';
  { Номера сохранённых настроек: кнопки DrawSuperLine 1, 2, 3 }
  DRAW_SL_PRESET_MIN = 1;
  DRAW_SL_PRESET_MAX = 3;

  { Режимы круга: как в интерактивной команде Circle }
  DRAW_CIRCLE_MODE_CR = 'CR';
  DRAW_CIRCLE_MODE_CD = 'CD';
  DRAW_CIRCLE_MODE_2P = '2P';
  DRAW_CIRCLE_MODE_3P = '3P';

type
  { Ошибка разбора или выполнения с кодом для JSON-ответа }
  EDrawRequest = class(Exception)
  public
    Code: string;
    constructor CreateCode(const ACode, AMessage: string);
  end;

  { Точка в координатах чертежа }
  TDrawPoint = record
    X, Y, Z: Double;
  end;
  TDrawPoints = array of TDrawPoint;

  { Значение переменной суперлинии в виде строки для SetValueFromString }
  TDrawValue = record
    VarName: string;
    Value: string;
  end;
  TDrawValues = array of TDrawValue;

  TDrawStrings = array of string;

  { Явные свойства примитива. Не заданное поле - свойство текущего чертежа }
  TDrawStyle = record
    HasLayer: Boolean;
    Layer: string;
    HasColor: Boolean;
    Color: Integer;
    HasLineType: Boolean;
    LineType: string;
    Select: Boolean;
  end;

  { Проверенный запрос DRAW_SUPERLINE }
  TDrawSuperLineRequest = record
    Command: string;
    { Вершины цепочки: суперлиния на каждый отрезок, как в DrawSuperLine }
    Points: TDrawPoints;
    { Сохранённая настройка 1..3 (кнопки DrawSuperLine 1/2/3), 0 - нет }
    Preset: Integer;
    HasName: Boolean;
    Name: string;
    HasMethod: Boolean;
    Method: string;
    HasChangeLayer: Boolean;
    ChangeLayer: Boolean;
    HasChangeLineType: Boolean;
    ChangeLineType: Boolean;
    HasLayerPrefix: Boolean;
    LayerPrefix: string;
    { Остальные переменные юнита superline }
    Values: TDrawValues;
    Style: TDrawStyle;
    TotalLength: Double;
  end;

  { Проверенный запрос DRAW_CIRCLE }
  TDrawCircleRequest = record
    Command: string;
    Mode: string;
    { Исходные точки режима 2P/3P }
    Points: TDrawPoints;
    Center: TDrawPoint;
    Radius: Double;
    Style: TDrawStyle;
  end;

  { Что ZCAD фактически применил к созданным примитивам }
  TDrawApplied = record
    Name: string;
    Method: string;
    Layer: string;
    LineType: string;
    Color: Integer;
    ChangeLayer: Boolean;
    ChangeLineType: Boolean;
    Warnings: TDrawStrings;
  end;

function DrawCommandName(const AIPCCommand: string): string;
function DrawFloatToStr(AValue: Double): string;
function DrawDistance(const A, B: TDrawPoint): Double;
function DrawPolylineLength(const APoints: TDrawPoints): Double;
function DrawSuperLineLayerName(const APrefix, AName: string): string;
procedure DrawCircleFrom2Points(const A, B: TDrawPoint; out ACenter: TDrawPoint;
  out ARadius: Double);
function DrawCircleFrom3Points(const A, B, C: TDrawPoint; out ACenter: TDrawPoint;
  out ARadius: Double): Boolean;
procedure DrawAddWarning(var AApplied: TDrawApplied; const AMessage: string);
function DrawSuperLineParse(AArgs: TJSONArray): TDrawSuperLineRequest;
function DrawCircleParse(AArgs: TJSONArray): TDrawCircleRequest;
function DrawSuperLineSuccessJSON(const ARequest: TDrawSuperLineRequest;
  const AApplied: TDrawApplied; ABatch: Boolean): string;
function DrawCircleSuccessJSON(const ARequest: TDrawCircleRequest;
  const AApplied: TDrawApplied; ABatch: Boolean): string;
function DrawErrorJSON(const ACommand, ACode, AMessage: string): string;
function DrawErrorCodeOf(const AJSON: string): string;

implementation

const
  SUPERLINE_FIELDS: array[0..11] of string = (
    'points', 'preset', 'name', 'mounting_method', 'change_layer',
    'change_linetype', 'layer_prefix', 'layer', 'color', 'linetype', 'values',
    'select');

  CIRCLE_FIELDS: array[0..8] of string = (
    'mode', 'center', 'radius', 'diameter', 'points', 'layer', 'color',
    'linetype', 'select');

var
  { Точка как десятичный разделитель независимо от локали }
  DrawFormat: TFormatSettings;

constructor EDrawRequest.CreateCode(const ACode, AMessage: string);
begin
  inherited Create(AMessage);
  Code := ACode;
end;

procedure Fail(const ACode, AMessage: string);
begin
  raise EDrawRequest.CreateCode(ACode, AMessage);
end;

function DrawCommandName(const AIPCCommand: string): string;
begin
  if SameText(AIPCCommand, DRAW_IPC_CIRCLE) then
    Result := DRAW_COMMAND_CIRCLE
  else
    Result := DRAW_COMMAND_SUPERLINE;
end;

function DrawFloatToStr(AValue: Double): string;
begin
  Result := FloatToStr(AValue, DrawFormat);
end;

function DrawDistance(const A, B: TDrawPoint): Double;
begin
  Result := Sqrt(Sqr(B.X - A.X) + Sqr(B.Y - A.Y) + Sqr(B.Z - A.Z));
end;

function DrawPolylineLength(const APoints: TDrawPoints): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 1 to High(APoints) do
    Result := Result + DrawDistance(APoints[I - 1], APoints[I]);
end;

function DrawSuperLineLayerName(const APrefix, AName: string): string;
begin
  { Как createline в DrawSuperLine: LayerNamePrefix + NMO_Name }
  Result := APrefix + AName;
end;

procedure DrawCircleFrom2Points(const A, B: TDrawPoint; out ACenter: TDrawPoint;
  out ARadius: Double);
begin
  { Как режим 2P команды Circle: точки - концы диаметра }
  ACenter.X := (A.X + B.X) / 2;
  ACenter.Y := (A.Y + B.Y) / 2;
  ACenter.Z := (A.Z + B.Z) / 2;
  ARadius := Hypot(B.X - A.X, B.Y - A.Y) / 2;
end;

function DrawCircleFrom3Points(const A, B, C: TDrawPoint; out ACenter: TDrawPoint;
  out ARadius: Double): Boolean;
var
  BX, BY, CX, CY, D, B2, C2, UX, UY, Scale: Double;
begin
  ACenter := Default(TDrawPoint);
  ARadius := 0;
  { Описанная окружность в плоскости XY; считаем относительно A,
    чтобы не терять точность на больших координатах }
  BX := B.X - A.X;
  BY := B.Y - A.Y;
  CX := C.X - A.X;
  CY := C.Y - A.Y;
  D := 2 * (BX * CY - BY * CX);
  B2 := BX * BX + BY * BY;
  C2 := CX * CX + CY * CY;
  Scale := Sqrt(B2) * Sqrt(C2);
  { Совпадающие или лежащие на одной прямой точки не задают окружность }
  if (Scale <= DRAW_EPSILON) or (Abs(D) <= 2 * DRAW_COLLINEAR_TOLERANCE * Scale) then
    Exit(False);
  UX := (CY * B2 - BY * C2) / D;
  UY := (BX * C2 - CX * B2) / D;
  ACenter.X := A.X + UX;
  ACenter.Y := A.Y + UY;
  ACenter.Z := (A.Z + B.Z + C.Z) / 3;
  ARadius := Hypot(UX, UY);
  Result := not (IsNan(ARadius) or IsInfinite(ARadius));
end;

procedure DrawAddWarning(var AApplied: TDrawApplied; const AMessage: string);
begin
  SetLength(AApplied.Warnings, Length(AApplied.Warnings) + 1);
  AApplied.Warnings[High(AApplied.Warnings)] := AMessage;
end;

{ Число из JSON: целое и дробное значения, конечное }
function JSONNumber(AData: TJSONData; out AValue: Double): Boolean;
begin
  AValue := 0;
  Result := (AData <> nil) and (AData.JSONType = jtNumber);
  if not Result then
    Exit;
  AValue := AData.AsFloat;
  Result := not (IsNan(AValue) or IsInfinite(AValue));
end;

function IsPresent(AData: TJSONData): Boolean;
begin
  Result := (AData <> nil) and (AData.JSONType <> jtNull);
end;

{ Имя переменной: латинский идентификатор, как в юнитах ZCAD }
function IsIdentifier(const S: string): Boolean;
var
  I: Integer;
begin
  Result := (S <> '') and (S[1] in ['A'..'Z', 'a'..'z', '_']);
  if not Result then
    Exit;
  for I := 2 to Length(S) do
    if not (S[I] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) then
      Exit(False);
end;

function IsSingleLine(const S: string): Boolean;
begin
  Result := (Pos(#10, S) = 0) and (Pos(#13, S) = 0) and (Pos(#0, S) = 0);
end;

// Точка: [x,y], [x,y,z] или объект с полями x, y и необязательным z
function ParsePoint(AData: TJSONData; const AWhat: string): TDrawPoint;
var
  Arr: TJSONArray;
  Obj: TJSONObject;
  I: Integer;

  function Coord(AItem: TJSONData; const AName: string; ARequired: Boolean): Double;
  begin
    Result := 0;
    if (AItem = nil) and not ARequired then
      Exit;
    if not JSONNumber(AItem, Result) then
      Fail(DRAW_ERR_INVALID_POINTS, Format(
        '%s: coordinate %s must be a finite number', [AWhat, AName]));
  end;

begin
  if (AData <> nil) and (AData.JSONType = jtArray) then begin
    Arr := TJSONArray(AData);
    if (Arr.Count < 2) or (Arr.Count > 3) then
      Fail(DRAW_ERR_INVALID_POINTS, Format(
        '%s must be [x, y] or [x, y, z]', [AWhat]));
    Result.X := Coord(Arr.Items[0], 'x', True);
    Result.Y := Coord(Arr.Items[1], 'y', True);
    if Arr.Count = 3 then
      Result.Z := Coord(Arr.Items[2], 'z', True)
    else
      Result.Z := 0;
  end else if (AData <> nil) and (AData.JSONType = jtObject) then begin
    Obj := TJSONObject(AData);
    for I := 0 to Obj.Count - 1 do
      if (Obj.Names[I] <> 'x') and (Obj.Names[I] <> 'y') and (Obj.Names[I] <> 'z') then
        Fail(DRAW_ERR_INVALID_POINTS, Format(
          '%s: unknown coordinate "%s"', [AWhat, Obj.Names[I]]));
    Result.X := Coord(Obj.Find('x'), 'x', True);
    Result.Y := Coord(Obj.Find('y'), 'y', True);
    Result.Z := Coord(Obj.Find('z'), 'z', False);
  end else
    Fail(DRAW_ERR_INVALID_POINTS, Format(
      '%s must be [x, y] or {"x": .., "y": ..}', [AWhat]));
end;

function ParsePoints(AData: TJSONData; AMin, AMax: Integer): TDrawPoints;
var
  Arr: TJSONArray;
  I: Integer;
begin
  Result := nil;
  if (AData = nil) or (AData.JSONType <> jtArray) then
    Fail(DRAW_ERR_INVALID_POINTS, 'Field "points" must be an array of points');
  Arr := TJSONArray(AData);
  if (Arr.Count < AMin) or (Arr.Count > AMax) then begin
    if AMin = AMax then
      Fail(DRAW_ERR_INVALID_POINTS, Format(
        'Field "points" must contain %d points, got %d', [AMin, Arr.Count]))
    else
      Fail(DRAW_ERR_INVALID_POINTS, Format(
        'Field "points" must contain %d..%d points, got %d', [AMin, AMax, Arr.Count]));
  end;
  SetLength(Result, Arr.Count);
  for I := 0 to Arr.Count - 1 do
    Result[I] := ParsePoint(Arr.Items[I], Format('Point %d', [I]));
end;

{ Объект параметров: args[0] - объект или строка с JSON объекта }
function ParamsObject(AArgs: TJSONArray; out AOwned: TJSONData): TJSONObject;
var
  Item: TJSONData;
begin
  AOwned := nil;
  Item := AArgs.Items[0];
  if Item.JSONType = jtString then begin
    try
      AOwned := GetJSON(Item.AsString);
    except
      on E: Exception do
        Fail(DRAW_ERR_INVALID_REQUEST, 'args[0] is not valid JSON: ' + E.Message);
    end;
    Item := AOwned;
  end;
  if (Item = nil) or (Item.JSONType <> jtObject) then begin
    FreeAndNil(AOwned);
    Fail(DRAW_ERR_INVALID_REQUEST,
      'args must contain one JSON object with drawing parameters');
  end;
  Result := TJSONObject(Item);
end;

procedure CheckFields(AParams: TJSONObject; const AKnown: array of string);
var
  I: Integer;
  Field: string;
  Known: Boolean;
begin
  for I := 0 to AParams.Count - 1 do begin
    Known := False;
    for Field in AKnown do
      if Field = AParams.Names[I] then
        Known := True;
    if not Known then
      Fail(DRAW_ERR_INVALID_REQUEST, Format('Unknown field "%s"', [AParams.Names[I]]));
  end;
end;

{ Строковое поле: одна строка, при ANonEmpty - не пустая после Trim }
function StringField(AParams: TJSONObject; const AName: string; ANonEmpty: Boolean;
  out AValue: string): Boolean;
var
  Data: TJSONData;
begin
  AValue := '';
  Data := AParams.Find(AName);
  Result := IsPresent(Data);
  if not Result then
    Exit;
  if Data.JSONType <> jtString then
    Fail(DRAW_ERR_INVALID_REQUEST, Format('Field "%s" must be a string', [AName]));
  AValue := Data.AsString;
  if not IsSingleLine(AValue) then
    Fail(DRAW_ERR_INVALID_VALUE, Format('Field "%s" must be a single line', [AName]));
  if ANonEmpty then begin
    AValue := Trim(AValue);
    if AValue = '' then
      Fail(DRAW_ERR_INVALID_VALUE, Format('Field "%s" must not be empty', [AName]));
  end;
end;

function BooleanField(AParams: TJSONObject; const AName: string;
  out AValue: Boolean): Boolean;
var
  Data: TJSONData;
begin
  AValue := False;
  Data := AParams.Find(AName);
  Result := IsPresent(Data);
  if not Result then
    Exit;
  if Data.JSONType <> jtBoolean then
    Fail(DRAW_ERR_INVALID_REQUEST, Format('Field "%s" must be a boolean', [AName]));
  AValue := Data.AsBoolean;
end;

{ Слой, цвет, тип линии и выделение - общие поля обеих команд }
procedure ParseStyle(AParams: TJSONObject; var AStyle: TDrawStyle);
var
  Data: TJSONData;
begin
  AStyle.HasLayer := StringField(AParams, 'layer', True, AStyle.Layer);
  AStyle.HasLineType := StringField(AParams, 'linetype', True, AStyle.LineType);
  Data := AParams.Find('color');
  if IsPresent(Data) then begin
    if (Data.JSONType <> jtNumber) or (TJSONNumber(Data).NumberType = ntFloat) or
       (Data.AsInt64 < DRAW_COLOR_MIN) or (Data.AsInt64 > DRAW_COLOR_MAX) then
      Fail(DRAW_ERR_INVALID_VALUE, Format(
        'Field "color" must be an integer %d..%d (0 = ByBlock, 256 = ByLayer)',
        [DRAW_COLOR_MIN, DRAW_COLOR_MAX]));
    AStyle.HasColor := True;
    AStyle.Color := Data.AsInteger;
  end;
  BooleanField(AParams, 'select', AStyle.Select);
end;

{ Значение JSON в строку для SetValueFromString переменной суперлинии }
function ValueToString(const AVarName: string; AData: TJSONData): string;
begin
  case AData.JSONType of
    jtString:
      Result := AData.AsString;
    jtBoolean:
      Result := BoolToStr(AData.AsBoolean, True);
    jtNumber:
      if TJSONNumber(AData).NumberType = ntFloat then
        Result := DrawFloatToStr(AData.AsFloat)
      else
        Result := IntToStr(AData.AsInt64);
  else
    Fail(DRAW_ERR_INVALID_VALUE, Format(
      'Value of "%s" must be a string, number or boolean', [AVarName]));
  end;
  if not IsSingleLine(Result) then
    Fail(DRAW_ERR_INVALID_VALUE, Format(
      'Value of "%s" must be a single line', [AVarName]));
end;

procedure ParseSuperLineValues(var ARequest: TDrawSuperLineRequest; AData: TJSONData);
var
  Values: TJSONObject;
  I, J: Integer;
  VarName: string;
begin
  if not IsPresent(AData) then
    Exit;
  if AData.JSONType <> jtObject then
    Fail(DRAW_ERR_INVALID_REQUEST, 'Field "values" must be an object');
  Values := TJSONObject(AData);
  for I := 0 to Values.Count - 1 do begin
    VarName := Values.Names[I];
    if not IsIdentifier(VarName) then
      Fail(DRAW_ERR_INVALID_VALUE, Format(
        'Variable name "%s" must be a latin identifier', [VarName]));
    { Имя и метод монтажа управляют слоем и типом линии - только своими полями }
    if SameText(VarName, DRAW_SL_VAR_NAME) then
      Fail(DRAW_ERR_INVALID_REQUEST, Format(
        'Set %s with field "name", not in "values"', [DRAW_SL_VAR_NAME]));
    if SameText(VarName, DRAW_SL_VAR_METHOD) then
      Fail(DRAW_ERR_INVALID_REQUEST, Format(
        'Set %s with field "mounting_method", not in "values"', [DRAW_SL_VAR_METHOD]));
    for J := 0 to High(ARequest.Values) do
      if SameText(ARequest.Values[J].VarName, VarName) then
        Fail(DRAW_ERR_INVALID_VALUE, Format('Variable "%s" is set twice', [VarName]));
    SetLength(ARequest.Values, Length(ARequest.Values) + 1);
    ARequest.Values[High(ARequest.Values)].VarName := VarName;
    ARequest.Values[High(ARequest.Values)].Value := ValueToString(VarName, Values.Items[I]);
  end;
end;

{ Отрезок нулевой длины не нужен ни интерактивно, ни по HTTP }
procedure CheckSuperLinePoints(const APoints: TDrawPoints);
var
  I: Integer;
begin
  if Length(APoints) < 2 then
    Fail(DRAW_ERR_INVALID_POINTS, 'A superline needs at least 2 points');
  if Length(APoints) > DRAW_MAX_POINTS then
    Fail(DRAW_ERR_INVALID_POINTS, Format(
      'Too many points: %d (maximum %d)', [Length(APoints), DRAW_MAX_POINTS]));
  for I := 1 to High(APoints) do
    if DrawDistance(APoints[I - 1], APoints[I]) <= DRAW_EPSILON then
      Fail(DRAW_ERR_INVALID_POINTS, Format(
        'Segment %d has zero length: points %d and %d coincide', [I - 1, I - 1, I]));
end;

{ Короткая форма: [x1, y1, x2, y2, ... (, "имя")] }
procedure ParseSuperLinePositional(var ARequest: TDrawSuperLineRequest; AArgs: TJSONArray);
var
  Count, I: Integer;
  Value: Double;
  Coords: array of Double;
begin
  Count := AArgs.Count;
  if AArgs.Items[Count - 1].JSONType = jtString then begin
    ARequest.Name := Trim(AArgs.Items[Count - 1].AsString);
    if (ARequest.Name = '') or not IsSingleLine(ARequest.Name) then
      Fail(DRAW_ERR_INVALID_VALUE, 'Superline name must be a non-empty single line');
    ARequest.HasName := True;
    Dec(Count);
  end;
  if (Count < 4) or Odd(Count) then
    Fail(DRAW_ERR_INVALID_REQUEST,
      'DRAW_SUPERLINE expects a JSON object or x1 y1 x2 y2 [x3 y3 ...] [name]');
  Coords := nil;
  SetLength(Coords, Count);
  for I := 0 to Count - 1 do begin
    if not JSONNumber(AArgs.Items[I], Value) then
      Fail(DRAW_ERR_INVALID_POINTS, Format(
        'Argument %d must be a finite number', [I]));
    Coords[I] := Value;
  end;
  SetLength(ARequest.Points, Count div 2);
  for I := 0 to High(ARequest.Points) do begin
    ARequest.Points[I].X := Coords[2 * I];
    ARequest.Points[I].Y := Coords[2 * I + 1];
    ARequest.Points[I].Z := 0;
  end;
end;

procedure ParseSuperLineObject(var ARequest: TDrawSuperLineRequest; AParams: TJSONObject);
var
  Data: TJSONData;
begin
  CheckFields(AParams, SUPERLINE_FIELDS);
  ARequest.Points := ParsePoints(AParams.Find('points'), 0, MaxInt);

  Data := AParams.Find('preset');
  if IsPresent(Data) then begin
    if (Data.JSONType <> jtNumber) or (TJSONNumber(Data).NumberType = ntFloat) or
       (Data.AsInt64 < DRAW_SL_PRESET_MIN) or (Data.AsInt64 > DRAW_SL_PRESET_MAX) then
      Fail(DRAW_ERR_INVALID_VALUE, Format(
        'Field "preset" must be an integer %d..%d (DrawSuperLine 1/2/3)',
        [DRAW_SL_PRESET_MIN, DRAW_SL_PRESET_MAX]));
    ARequest.Preset := Data.AsInteger;
  end;

  ARequest.HasName := StringField(AParams, 'name', True, ARequest.Name);
  ARequest.HasMethod := StringField(AParams, 'mounting_method', True, ARequest.Method);
  ARequest.HasChangeLayer := BooleanField(AParams, 'change_layer', ARequest.ChangeLayer);
  ARequest.HasChangeLineType := BooleanField(AParams, 'change_linetype',
    ARequest.ChangeLineType);
  ARequest.HasLayerPrefix := StringField(AParams, 'layer_prefix', False,
    ARequest.LayerPrefix);
  ParseSuperLineValues(ARequest, AParams.Find('values'));
  ParseStyle(AParams, ARequest.Style);
end;

function DrawSuperLineParse(AArgs: TJSONArray): TDrawSuperLineRequest;
var
  Params: TJSONObject;
  Owned: TJSONData;
begin
  Result := Default(TDrawSuperLineRequest);
  Result.Command := DRAW_COMMAND_SUPERLINE;
  if (AArgs = nil) or (AArgs.Count = 0) then
    Fail(DRAW_ERR_INVALID_REQUEST,
      'DRAW_SUPERLINE expects a JSON object or x1 y1 x2 y2 [x3 y3 ...] [name]');
  if AArgs.Count = 1 then begin
    Params := ParamsObject(AArgs, Owned);
    try
      ParseSuperLineObject(Result, Params);
    finally
      Owned.Free;
    end;
  end else
    ParseSuperLinePositional(Result, AArgs);
  CheckSuperLinePoints(Result.Points);
  Result.TotalLength := DrawPolylineLength(Result.Points);
end;

procedure CheckRadius(ARadius: Double);
begin
  if IsNan(ARadius) or IsInfinite(ARadius) or (ARadius <= DRAW_EPSILON) then
    Fail(DRAW_ERR_INVALID_RADIUS, 'Circle radius must be greater than zero');
end;

function PositiveNumberField(AParams: TJSONObject; const AName: string;
  out AValue: Double): Boolean;
var
  Data: TJSONData;
begin
  AValue := 0;
  Data := AParams.Find(AName);
  Result := IsPresent(Data);
  if not Result then
    Exit;
  if not JSONNumber(Data, AValue) then
    Fail(DRAW_ERR_INVALID_RADIUS, Format('Field "%s" must be a finite number', [AName]));
  if AValue <= DRAW_EPSILON then
    Fail(DRAW_ERR_INVALID_RADIUS, Format('Field "%s" must be greater than zero', [AName]));
end;

procedure ParseCircleObject(var ARequest: TDrawCircleRequest; AParams: TJSONObject);
var
  Mode, SizeField: string;
  HasCenter, HasRadius, HasDiameter, HasPoints: Boolean;
  Radius, Diameter: Double;
  PointsData: TJSONData;
  PointCount: Integer;
begin
  CheckFields(AParams, CIRCLE_FIELDS);
  HasCenter := IsPresent(AParams.Find('center'));
  HasRadius := PositiveNumberField(AParams, 'radius', Radius);
  HasDiameter := PositiveNumberField(AParams, 'diameter', Diameter);
  PointsData := AParams.Find('points');
  HasPoints := IsPresent(PointsData);
  PointCount := 0;
  if HasPoints and (PointsData.JSONType = jtArray) then
    PointCount := PointsData.Count;

  { Режим: явный или по набору полей }
  if StringField(AParams, 'mode', True, Mode) then begin
    Mode := UpperCase(Mode);
    if (Mode <> DRAW_CIRCLE_MODE_CR) and (Mode <> DRAW_CIRCLE_MODE_CD) and
       (Mode <> DRAW_CIRCLE_MODE_2P) and (Mode <> DRAW_CIRCLE_MODE_3P) then
      Fail(DRAW_ERR_INVALID_MODE, Format(
        'Unknown circle mode "%s" (CR, CD, 2P, 3P)', [Mode]));
  end else if HasPoints then begin
    if PointCount = 3 then
      Mode := DRAW_CIRCLE_MODE_3P
    else
      Mode := DRAW_CIRCLE_MODE_2P;
  end else if HasDiameter and not HasRadius then
    Mode := DRAW_CIRCLE_MODE_CD
  else
    Mode := DRAW_CIRCLE_MODE_CR;
  ARequest.Mode := Mode;

  if (Mode = DRAW_CIRCLE_MODE_CR) or (Mode = DRAW_CIRCLE_MODE_CD) then begin
    if HasPoints then begin
      if Mode = DRAW_CIRCLE_MODE_CR then
        SizeField := 'radius'
      else
        SizeField := 'diameter';
      Fail(DRAW_ERR_INVALID_MODE, Format(
        'Mode %s uses "center" and "%s", not "points"', [Mode, SizeField]));
    end;
    if not HasCenter then
      Fail(DRAW_ERR_INVALID_POINTS, Format('Mode %s requires field "center"', [Mode]));
    ARequest.Center := ParsePoint(AParams.Find('center'), 'Field "center"');
    if Mode = DRAW_CIRCLE_MODE_CR then begin
      if HasDiameter then
        Fail(DRAW_ERR_INVALID_MODE, 'Mode CR uses "radius", not "diameter"');
      if not HasRadius then
        Fail(DRAW_ERR_INVALID_RADIUS, 'Mode CR requires field "radius"');
      ARequest.Radius := Radius;
    end else begin
      if HasRadius then
        Fail(DRAW_ERR_INVALID_MODE, 'Mode CD uses "diameter", not "radius"');
      if not HasDiameter then
        Fail(DRAW_ERR_INVALID_RADIUS, 'Mode CD requires field "diameter"');
      ARequest.Radius := Diameter / 2;
    end;
  end else begin
    if HasCenter or HasRadius or HasDiameter then
      Fail(DRAW_ERR_INVALID_MODE, Format(
        'Mode %s uses only "points", not "center", "radius" or "diameter"', [Mode]));
    if Mode = DRAW_CIRCLE_MODE_2P then begin
      ARequest.Points := ParsePoints(PointsData, 2, 2);
      DrawCircleFrom2Points(ARequest.Points[0], ARequest.Points[1],
        ARequest.Center, ARequest.Radius);
      if ARequest.Radius <= DRAW_EPSILON then
        Fail(DRAW_ERR_INVALID_RADIUS, 'Mode 2P: the two points coincide in XY');
    end else begin
      ARequest.Points := ParsePoints(PointsData, 3, 3);
      if not DrawCircleFrom3Points(ARequest.Points[0], ARequest.Points[1],
        ARequest.Points[2], ARequest.Center, ARequest.Radius) then
        Fail(DRAW_ERR_COLLINEAR_POINTS,
          'Mode 3P: the points coincide or lie on one line, no circle passes through them');
    end;
  end;
  ParseStyle(AParams, ARequest.Style);
end;

{ Короткая форма как у старой команды CIRCLE: [x, y, radius] }
procedure ParseCirclePositional(var ARequest: TDrawCircleRequest; AArgs: TJSONArray);
var
  Values: array[0..2] of Double;
  I: Integer;
begin
  if AArgs.Count <> 3 then
    Fail(DRAW_ERR_INVALID_REQUEST,
      'DRAW_CIRCLE expects a JSON object or x y radius');
  for I := 0 to 2 do
    if not JSONNumber(AArgs.Items[I], Values[I]) then
      Fail(DRAW_ERR_INVALID_REQUEST, Format(
        'Argument %d must be a finite number', [I]));
  ARequest.Mode := DRAW_CIRCLE_MODE_CR;
  ARequest.Center.X := Values[0];
  ARequest.Center.Y := Values[1];
  ARequest.Center.Z := 0;
  ARequest.Radius := Values[2];
end;

function DrawCircleParse(AArgs: TJSONArray): TDrawCircleRequest;
var
  Params: TJSONObject;
  Owned: TJSONData;
begin
  Result := Default(TDrawCircleRequest);
  Result.Command := DRAW_COMMAND_CIRCLE;
  if (AArgs = nil) or (AArgs.Count = 0) then
    Fail(DRAW_ERR_INVALID_REQUEST, 'DRAW_CIRCLE expects a JSON object or x y radius');
  if AArgs.Count = 1 then begin
    Params := ParamsObject(AArgs, Owned);
    try
      ParseCircleObject(Result, Params);
    finally
      Owned.Free;
    end;
  end else
    ParseCirclePositional(Result, AArgs);
  CheckRadius(Result.Radius);
end;

function PointJSON(const P: TDrawPoint): TJSONArray;
begin
  Result := TJSONArray.Create;
  Result.Add(P.X);
  Result.Add(P.Y);
  Result.Add(P.Z);
end;

function PointsJSON(const APoints: TDrawPoints): TJSONArray;
var
  P: TDrawPoint;
begin
  Result := TJSONArray.Create;
  for P in APoints do
    Result.Add(PointJSON(P));
end;

function StringsJSON(const AStrings: TDrawStrings): TJSONArray;
var
  S: string;
begin
  Result := TJSONArray.Create;
  for S in AStrings do
    Result.Add(S);
end;

procedure AddStyleJSON(AResponse: TJSONObject; const AApplied: TDrawApplied);
begin
  AResponse.Add('layer', AApplied.Layer);
  AResponse.Add('linetype', AApplied.LineType);
  AResponse.Add('color', AApplied.Color);
end;

procedure AddTailJSON(AResponse: TJSONObject; const AApplied: TDrawApplied;
  ABatch: Boolean; const AWhat: string);
begin
  AResponse.Add('warnings', StringsJSON(AApplied.Warnings));
  AResponse.Add('batch', ABatch);
  if ABatch then
    AResponse.Add('message', AWhat + ' queued, it will be added by END_BATCH')
  else
    AResponse.Add('message', AWhat + ' created');
end;

function DrawSuperLineSuccessJSON(const ARequest: TDrawSuperLineRequest;
  const AApplied: TDrawApplied; ABatch: Boolean): string;
var
  Response, Segment, Variables: TJSONObject;
  Segments: TJSONArray;
  Value: TDrawValue;
  I: Integer;
begin
  Response := TJSONObject.Create;
  try
    Response.Add('ok', True);
    Response.Add('command', ARequest.Command);
    Response.Add('count', Length(ARequest.Points) - 1);
    Response.Add('points', PointsJSON(ARequest.Points));
    Segments := TJSONArray.Create;
    for I := 1 to High(ARequest.Points) do begin
      Segment := TJSONObject.Create;
      Segment.Add('start', PointJSON(ARequest.Points[I - 1]));
      Segment.Add('end', PointJSON(ARequest.Points[I]));
      Segment.Add('length', DrawDistance(ARequest.Points[I - 1], ARequest.Points[I]));
      Segments.Add(Segment);
    end;
    Response.Add('segments', Segments);
    Response.Add('total_length', ARequest.TotalLength);
    if ARequest.Preset > 0 then
      Response.Add('preset', ARequest.Preset)
    else
      Response.Add('preset', TJSONNull.Create);
    Response.Add('name', AApplied.Name);
    Response.Add('mounting_method', AApplied.Method);
    Response.Add('change_layer', AApplied.ChangeLayer);
    Response.Add('change_linetype', AApplied.ChangeLineType);
    AddStyleJSON(Response, AApplied);
    Variables := TJSONObject.Create;
    Variables.Add(DRAW_SL_VAR_NAME, AApplied.Name);
    Variables.Add(DRAW_SL_VAR_METHOD, AApplied.Method);
    for Value in ARequest.Values do
      Variables.Add(Value.VarName, Value.Value);
    Response.Add('variables', Variables);
    if Length(ARequest.Points) > 2 then
      AddTailJSON(Response, AApplied, ABatch, 'Superlines')
    else
      AddTailJSON(Response, AApplied, ABatch, 'Superline');
    Result := Response.AsJSON;
  finally
    Response.Free;
  end;
end;

function DrawCircleSuccessJSON(const ARequest: TDrawCircleRequest;
  const AApplied: TDrawApplied; ABatch: Boolean): string;
var
  Response, BBox: TJSONObject;
  Corner: TDrawPoint;
begin
  Response := TJSONObject.Create;
  try
    Response.Add('ok', True);
    Response.Add('command', ARequest.Command);
    Response.Add('mode', ARequest.Mode);
    Response.Add('center', PointJSON(ARequest.Center));
    Response.Add('radius', ARequest.Radius);
    Response.Add('diameter', 2 * ARequest.Radius);
    Response.Add('circumference', 2 * Pi * ARequest.Radius);
    Response.Add('area', Pi * Sqr(ARequest.Radius));
    BBox := TJSONObject.Create;
    Corner := ARequest.Center;
    Corner.X := ARequest.Center.X - ARequest.Radius;
    Corner.Y := ARequest.Center.Y - ARequest.Radius;
    BBox.Add('min', PointJSON(Corner));
    Corner.X := ARequest.Center.X + ARequest.Radius;
    Corner.Y := ARequest.Center.Y + ARequest.Radius;
    BBox.Add('max', PointJSON(Corner));
    Response.Add('bbox', BBox);
    if Length(ARequest.Points) > 0 then
      Response.Add('points', PointsJSON(ARequest.Points));
    AddStyleJSON(Response, AApplied);
    AddTailJSON(Response, AApplied, ABatch, 'Circle');
    Result := Response.AsJSON;
  finally
    Response.Free;
  end;
end;

function DrawErrorJSON(const ACommand, ACode, AMessage: string): string;
var
  Response, Error: TJSONObject;
begin
  Response := TJSONObject.Create;
  try
    Error := TJSONObject.Create;
    Error.Add('code', ACode);
    Error.Add('message', AMessage);
    Response.Add('ok', False);
    Response.Add('command', ACommand);
    Response.Add('error', Error);
    Result := Response.AsJSON;
  finally
    Response.Free;
  end;
end;

function DrawErrorCodeOf(const AJSON: string): string;
var
  Data, Code: TJSONData;
begin
  Result := '';
  try
    Data := GetJSON(AJSON);
  except
    Exit;
  end;
  if Data = nil then
    Exit;
  try
    if Data.JSONType = jtObject then begin
      Code := TJSONObject(Data).FindPath('error.code');
      if (Code <> nil) and (Code.JSONType = jtString) then
        Result := Code.AsString;
    end;
  finally
    Data.Free;
  end;
end;

initialization
  DrawFormat := DefaultFormatSettings;
  DrawFormat.DecimalSeparator := '.';
  DrawFormat.ThousandSeparator := #0;

end.
