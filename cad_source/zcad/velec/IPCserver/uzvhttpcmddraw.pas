{
*****************************************************************************
*                                                                           *
*  This file is part of the ZCAD                                            *
*                                                                           *
*****************************************************************************
}

{
@author(HTTP Draw commands for ZCAD)
@author(Vladimir Bobrov)
}

{$mode objfpc}{$H+}

{**
  HTTP-команды черчения для ИИ (issue #1482):

    DRAW_SUPERLINE - суперлиния (цепочка отрезков), как интерактивная
                     команда DrawSuperLine: переменные юнита superline,
                     слой <префикс><имя>, тип линии по методу монтажа.
    DRAW_CIRCLE    - круг, как интерактивная команда Circle в режимах
                     CR, CD, 2P и 3P.

  Оба вызова принимают JSON-объект (или строку с ним) либо короткую форму
  позиционных аргументов, см. DRAW_SUPERLINE.md и DRAW_CIRCLE.md. Разбор,
  проверка и геометрия - в чистом модуле uzvhttpdraw (покрыт тестами
  experiments/issue1482), здесь только создание примитивов в ZCAD.
}
unit uzvhttpcmddraw;

{$INCLUDE zengineconfig.inc}

interface

uses
  Classes,
  SysUtils,
  fpjson,
  uzclog,
  uzvhttpipc;

{** Регистрация HTTP-команд DRAW_SUPERLINE и DRAW_CIRCLE}
procedure HTTPDrawRegisterCommands;

implementation

uses
  uzcdrawings,
  uzcutils,
  uzcinterface,
  uzeconsts,
  uzegeometrytypes,
  uzeentity,
  uzeentityfactory,
  uzeentcircle,
  uzventsuperline,
  uzestyleslayers,
  uzestyleslinetypes,
  uzcEnitiesVariablesExtender,
  Varman,
  UUnitManager,
  uzbpaths,
  uzcTranslations,
  uzsbVarmanDef,
  uzccommand_drawsuperline,
  uzvhttpcmdbatch,
  uzvhttpdraw;

type
  TEntities = array of PGDBObjEntity;

  {** Свойства, которые будут применены к каждому создаваемому примитиву.
      nil / not HasColor - оставить свойство текущего чертежа}
  TResolvedStyle = record
    Layer: PGDBLayerProp;
    LineType: PGDBLtypeProp;
    HasColor: Boolean;
    Color: Integer;
  end;


{=============================================================================
  ВСПОМОГАТЕЛЬНЫЕ ФУНКЦИИ
=============================================================================}

function ToZCADPoint(const APoint: TDrawPoint): TzePoint3d;
begin
  Result.x := APoint.X;
  Result.y := APoint.Y;
  Result.z := APoint.Z;
end;

procedure CheckDocument;
begin
  if (drawings.GetCurrentDWG = nil) or (drawings.GetCurrentROOT = nil) then
    raise EDrawRequest.CreateCode(DRAW_ERR_NO_DOCUMENT, 'No drawing is open');
end;

{** Слой по имени; nil - нет такого слоя}
function FindLayer(const AName: string): PGDBLayerProp;
begin
  Result := drawings.GetCurrentDWG^.LayerTable.getAddres(AName);
end;

{** Тип линии по имени; как DrawSuperLine, при необходимости копирует его
    из базы загруженных dxf. nil - такого типа линии нет.
    AddLTStyleFromDBIfNeed вызывается только для типа линии, который есть
    в базе: для отсутствующего он показывает модальное окно (MO_SM), и
    главный поток ждал бы его закрытия - HTTP-команда получала бы
    "Command timeout" вместо ошибки LINETYPE_NOT_FOUND}
function FindLineType(const AName: string): PGDBLtypeProp;
begin
  Result := drawings.GetCurrentDWG^.LTypeStyleTable.getAddres(AName);
  if (Result <> nil) or (BlockBaseDWG = nil) or
     (BlockBaseDWG^.LTypeStyleTable.getAddres(AName) = nil) then
    Exit;
  drawings.AddLTStyleFromDBIfNeed(drawings.GetCurrentDWG, AName);
  Result := drawings.GetCurrentDWG^.LTypeStyleTable.getAddres(AName);
end;

{** Явные слой, тип линии и цвет запроса. Не найденный слой или тип линии -
    ошибка до создания примитивов, чтобы ИИ не получил примитив не на том
    слое}
function ResolveExplicitStyle(const AStyle: TDrawStyle): TResolvedStyle;
begin
  Result := Default(TResolvedStyle);
  if AStyle.HasLayer then begin
    Result.Layer := FindLayer(AStyle.Layer);
    if Result.Layer = nil then
      raise EDrawRequest.CreateCode(DRAW_ERR_LAYER_NOT_FOUND,
        Format('Layer "%s" not found', [AStyle.Layer]));
  end;
  if AStyle.HasLineType then begin
    Result.LineType := FindLineType(AStyle.LineType);
    if Result.LineType = nil then
      raise EDrawRequest.CreateCode(DRAW_ERR_LINETYPE_NOT_FOUND,
        Format('Linetype "%s" not found', [AStyle.LineType]));
  end;
  Result.HasColor := AStyle.HasColor;
  Result.Color := AStyle.Color;
end;

procedure ApplyStyle(APEnt: PGDBObjEntity; const AStyle: TResolvedStyle);
begin
  if AStyle.Layer <> nil then
    APEnt^.vp.Layer := AStyle.Layer;
  if AStyle.LineType <> nil then
    APEnt^.vp.LineType := AStyle.LineType;
  if AStyle.HasColor then
    APEnt^.vp.Color := AStyle.Color;
end;

{** Фактические слой, тип линии и цвет созданного примитива для ответа}
procedure ReadAppliedStyle(APEnt: PGDBObjEntity; var AApplied: TDrawApplied);
begin
  if APEnt^.vp.Layer <> nil then
    AApplied.Layer := APEnt^.vp.Layer^.Name
  else
    AApplied.Layer := '';
  if APEnt^.vp.LineType <> nil then
    AApplied.LineType := APEnt^.vp.LineType^.Name
  else
    AApplied.LineType := '';
  AApplied.Color := APEnt^.vp.Color;
end;

procedure FreeEntity(var APEnt: PGDBObjEntity);
begin
  if APEnt = nil then
    Exit;
  APEnt^.done;
  Freemem(Pointer(APEnt));
  APEnt := nil;
end;

procedure FreeEntities(var AEntities: TEntities);
var
  i: Integer;
begin
  for i := 0 to High(AEntities) do
    FreeEntity(AEntities[i]);
  AEntities := nil;
end;

{** Добавление примитивов: в ConstructRoot (BEGIN_BATCH) или в чертёж
    одной операцией Undo, как цепочка отрезков в DrawSuperLine}
procedure PlaceEntities(const AEntities: TEntities; ABatch, ASelect: Boolean;
  const AUndoName: string);
var
  i: Integer;
  LUndoPlaced: Boolean;
begin
  if ABatch then begin
    for i := 0 to High(AEntities) do begin
      zcAddEntToCurrentDrawingConstructRoot(AEntities[i]);
      HTTPBatchIncCount;
    end;
    Exit;
  end;

  LUndoPlaced := False;
  zcPlaceUndoStartMarkerIfNeed(LUndoPlaced, AUndoName);
  try
    for i := 0 to High(AEntities) do
      zcAddEntToCurrentDrawingWithUndo(AEntities[i]);
  finally
    zcPlaceUndoEndMarkerIfNeed(LUndoPlaced);
  end;

  // Выделение, чтобы свойства сразу были видны в инспекторе
  if ASelect then begin
    zcUI.Do_GUIaction(drawings.GetCurrentDWG^.wa, zcMsgUIReturnToDefaultObject);
    for i := 0 to High(AEntities) do
      AEntities[i]^.Select(drawings.GetCurrentDWG^.wa.param.SelDesc.Selectedobjcount,
        @drawings.GetCurrentDWG^.Selector);
    zcUI.Do_GUIaction(drawings.GetCurrentDWG^.wa, zcMsgUIActionSelectionChanged);
  end;
  zcRedrawCurrentDrawing;
end;


{=============================================================================
  DRAW_SUPERLINE
=============================================================================}

{** Рантайм-юнит superline с текущими параметрами суперлинии}
function SuperLineUnit: ptunit;
begin
  Result := units.findunit(GetSupportPaths, @InterfaceTranslate, 'superline');
  if Result = nil then
    raise EDrawRequest.CreateCode(DRAW_ERR_CREATE_FAILED,
      'Runtime unit "superline" not found');
end;

function UnitValue(AUnit: ptunit; const AVarName: string): string;
var
  LVar: pvardesk;
begin
  Result := '';
  LVar := AUnit^.FindVariable(AVarName);
  if (LVar <> nil) and (LVar^.data.PTD <> nil) then
    Result := LVar^.GetValueAsString;
end;

{** Имя и метод монтажа: поле запроса, иначе сохранённая настройка
    (кнопки DrawSuperLine 1/2/3), иначе текущие значения юнита superline -
    то, что нарисовала бы интерактивная DrawSuperLine}
procedure ResolveSuperLineParams(const ARequest: TDrawSuperLineRequest;
  AUnit: ptunit; var AApplied: TDrawApplied);
begin
  AApplied.Name := UnitValue(AUnit, DRAW_SL_VAR_NAME);
  AApplied.Method := UnitValue(AUnit, DRAW_SL_VAR_METHOD);
  case ARequest.Preset of
    1: begin
      AApplied.Name := DrawSuperlineParams.SLSetting1;
      AApplied.Method := DrawSuperlineParams.SLSettingTypeLine1;
    end;
    2: begin
      AApplied.Name := DrawSuperlineParams.SLSetting2;
      AApplied.Method := DrawSuperlineParams.SLSettingTypeLine2;
    end;
    3: begin
      AApplied.Name := DrawSuperlineParams.SLSetting3;
      AApplied.Method := DrawSuperlineParams.SLSettingTypeLine3;
    end;
  end;
  if ARequest.HasName then
    AApplied.Name := ARequest.Name;
  if ARequest.HasMethod then
    AApplied.Method := ARequest.Method;

  AApplied.ChangeLayer := DrawSuperlineParams.ProcessLayer;
  if ARequest.HasChangeLayer then
    AApplied.ChangeLayer := ARequest.ChangeLayer;
  AApplied.ChangeLineType := DrawSuperlineParams.ProcessTypeLine;
  if ARequest.HasChangeLineType then
    AApplied.ChangeLineType := ARequest.ChangeLineType;
end;

{** Слой и тип линии суперлинии. Явные поля запроса важнее всего; иначе, как
    в DrawSuperLine, слой <префикс><имя> и тип линии по скрипту method2lt.
    Если автоматический слой или тип линии не найден, DrawSuperLine пишет
    сообщение и оставляет текущий - здесь это предупреждение в ответе}
function ResolveSuperLineStyle(const ARequest: TDrawSuperLineRequest;
  var AApplied: TDrawApplied): TResolvedStyle;
var
  LPrefix, LLayerName, LLineTypeName: string;
begin
  Result := ResolveExplicitStyle(ARequest.Style);

  if (not ARequest.Style.HasLayer) and AApplied.ChangeLayer then begin
    LPrefix := DrawSuperlineParams.LayerNamePrefix;
    if ARequest.HasLayerPrefix then
      LPrefix := ARequest.LayerPrefix;
    LLayerName := DrawSuperLineLayerName(LPrefix, AApplied.Name);
    Result.Layer := FindLayer(LLayerName);
    if Result.Layer = nil then
      DrawAddWarning(AApplied, Format(
        'Layer "%s" not found, the current layer is used', [LLayerName]));
  end;

  if (not ARequest.Style.HasLineType) and AApplied.ChangeLineType then begin
    try
      LLineTypeName := SuperLineMountingMethodToLineType(AApplied.Method);
    except
      on E: Exception do begin
        LLineTypeName := '';
        DrawAddWarning(AApplied, 'Script method2lt failed: ' + E.Message);
      end;
    end;
    if LLineTypeName <> '' then begin
      Result.LineType := FindLineType(LLineTypeName);
      if Result.LineType = nil then
        DrawAddWarning(AApplied, Format(
          'Linetype "%s" for mounting method "%s" not found, the current linetype is used',
          [LLineTypeName, AApplied.Method]));
    end else if AApplied.Method <> DRAW_SL_METHOD_NONE then
      DrawAddWarning(AApplied, Format(
        'Script method2lt has no linetype for mounting method "%s", the current linetype is used',
        [AApplied.Method]));
  end;
end;

{** Запись переменной в юнит суперлинии; переменная должна существовать}
procedure SetEntityVariable(AVarExt: TVariablesExtender;
  const AVarName, AValue: string);
var
  LVar: pvardesk;
begin
  LVar := AVarExt.entityunit.FindVariable(AVarName);
  if (LVar = nil) or (LVar^.data.PTD = nil) then
    raise EDrawRequest.CreateCode(DRAW_ERR_INVALID_VALUE, Format(
      'Variable "%s" is not declared in unit superline', [AVarName]));
  LVar^.SetValueFromString(AValue);
end;

{** Один отрезок-суперлиния, ещё не добавленный в чертёж: переменные - копия
    юнита superline (как DrawSuperLine), затем имя, метод и values запроса.
    Глобальный юнит superline не меняется}
function BuildSuperLine(const AStart, AEnd: TDrawPoint;
  const ARequest: TDrawSuperLineRequest; AUnit: ptunit;
  const AApplied: TDrawApplied; const AStyle: TResolvedStyle): PGDBObjEntity;
var
  LLine: PGDBObjSuperLine;
  LVarExt: TVariablesExtender;
  i: Integer;
begin
  LLine := AllocEnt(GDBSuperLineID);
  if LLine = nil then
    raise EDrawRequest.CreateCode(DRAW_ERR_CREATE_FAILED,
      'Failed to allocate SuperLine entity');
  LLine^.init(nil, nil, LnWtByLayer, ToZCADPoint(AStart), ToZCADPoint(AEnd));
  Result := LLine;
  try
    LVarExt := LLine^.specialize GetExtension<TVariablesExtender>;
    if LVarExt = nil then
      raise EDrawRequest.CreateCode(DRAW_ERR_CREATE_FAILED,
        'SuperLine has no variables extension');
    LVarExt.entityunit.copyfrom(AUnit);
    zcSetEntPropFromCurrentDrawingProp(LLine);
    SetEntityVariable(LVarExt, DRAW_SL_VAR_NAME, AApplied.Name);
    SetEntityVariable(LVarExt, DRAW_SL_VAR_METHOD, AApplied.Method);
    for i := 0 to High(ARequest.Values) do
      SetEntityVariable(LVarExt, ARequest.Values[i].VarName,
        ARequest.Values[i].Value);
    ApplyStyle(LLine, AStyle);
  except
    FreeEntity(Result);
    raise;
  end;
end;

procedure DrawSuperLine(const ARequest: TDrawSuperLineRequest; ABatch: Boolean;
  var AApplied: TDrawApplied);
var
  LUnit: ptunit;
  LStyle: TResolvedStyle;
  LEntities: TEntities;
  i: Integer;
begin
  CheckDocument;
  LUnit := SuperLineUnit;
  ResolveSuperLineParams(ARequest, LUnit, AApplied);
  LStyle := ResolveSuperLineStyle(ARequest, AApplied);

  LEntities := nil;
  SetLength(LEntities, Length(ARequest.Points) - 1);
  try
    for i := 0 to High(LEntities) do
      LEntities[i] := BuildSuperLine(ARequest.Points[i], ARequest.Points[i + 1],
        ARequest, LUnit, AApplied, LStyle);
  except
    on E: EDrawRequest do begin
      FreeEntities(LEntities);
      raise;
    end;
    on E: Exception do begin
      FreeEntities(LEntities);
      raise EDrawRequest.CreateCode(DRAW_ERR_CREATE_FAILED, E.Message);
    end;
  end;

  ReadAppliedStyle(LEntities[0], AApplied);
  PlaceEntities(LEntities, ABatch, ARequest.Style.Select, 'DrawSuperLine');
end;


{=============================================================================
  DRAW_CIRCLE
=============================================================================}

procedure DrawCircle(const ARequest: TDrawCircleRequest; ABatch: Boolean;
  var AApplied: TDrawApplied);
var
  LStyle: TResolvedStyle;
  LCircle: PGDBObjCircle;
  LEntities: TEntities;
begin
  CheckDocument;
  LStyle := ResolveExplicitStyle(ARequest.Style);

  LCircle := AllocEnt(GDBCircleID);
  if LCircle = nil then
    raise EDrawRequest.CreateCode(DRAW_ERR_CREATE_FAILED,
      'Failed to allocate Circle entity');
  LEntities := nil;
  SetLength(LEntities, 1);
  LEntities[0] := LCircle;
  try
    LCircle^.init(nil, nil, LnWtByLayer, ToZCADPoint(ARequest.Center),
      ARequest.Radius);
    zcSetEntPropFromCurrentDrawingProp(LCircle);
    ApplyStyle(LCircle, LStyle);
  except
    on E: Exception do begin
      FreeEntities(LEntities);
      raise EDrawRequest.CreateCode(DRAW_ERR_CREATE_FAILED, E.Message);
    end;
  end;

  ReadAppliedStyle(LCircle, AApplied);
  PlaceEntities(LEntities, ABatch, ARequest.Style.Select, 'Circle');
end;


{=============================================================================
  ОБРАБОТЧИКИ
=============================================================================}

procedure LogFailure(const AIPCCommand, AError: string);
begin
  ProgramLog.LogOutFormatStr('HTTP %s failed: %s', [AIPCCommand, AError], LM_Info);
end;

{** Обработчик HTTP-команды DRAW_SUPERLINE}
function HTTPCommandDrawSuperLine(
  AArgs: TJSONArray;
  out AResult: string;
  out AError: string
): Boolean;
var
  LRequest: TDrawSuperLineRequest;
  LApplied: TDrawApplied;
  LBatch: Boolean;
begin
  AResult := '';
  AError := '';
  try
    LRequest := DrawSuperLineParse(AArgs);
    LBatch := HTTPBatchMode;
    LApplied := Default(TDrawApplied);
    DrawSuperLine(LRequest, LBatch, LApplied);
    AResult := DrawSuperLineSuccessJSON(LRequest, LApplied, LBatch);
    ProgramLog.LogOutFormatStr(
      'HTTP %s: %d superline(s) "%s", method "%s", layer "%s", linetype "%s", length %s',
      [DRAW_IPC_SUPERLINE, Length(LRequest.Points) - 1, LApplied.Name,
       LApplied.Method, LApplied.Layer, LApplied.LineType,
       DrawFloatToStr(LRequest.TotalLength)], LM_Info);
  except
    on E: EDrawRequest do
      AError := DrawErrorJSON(DRAW_COMMAND_SUPERLINE, E.Code, E.Message);
    on E: Exception do
      AError := DrawErrorJSON(DRAW_COMMAND_SUPERLINE, DRAW_ERR_INTERNAL_ERROR,
        E.ClassName + ': ' + E.Message);
  end;
  if AError <> '' then
    LogFailure(DRAW_IPC_SUPERLINE, AError);
  Result := AError = '';
end;

{** Обработчик HTTP-команды DRAW_CIRCLE}
function HTTPCommandDrawCircle(
  AArgs: TJSONArray;
  out AResult: string;
  out AError: string
): Boolean;
var
  LRequest: TDrawCircleRequest;
  LApplied: TDrawApplied;
  LBatch: Boolean;
begin
  AResult := '';
  AError := '';
  try
    LRequest := DrawCircleParse(AArgs);
    LBatch := HTTPBatchMode;
    LApplied := Default(TDrawApplied);
    DrawCircle(LRequest, LBatch, LApplied);
    AResult := DrawCircleSuccessJSON(LRequest, LApplied, LBatch);
    ProgramLog.LogOutFormatStr('HTTP %s: mode %s, center (%s, %s), radius %s',
      [DRAW_IPC_CIRCLE, LRequest.Mode, DrawFloatToStr(LRequest.Center.X),
       DrawFloatToStr(LRequest.Center.Y), DrawFloatToStr(LRequest.Radius)], LM_Info);
  except
    on E: EDrawRequest do
      AError := DrawErrorJSON(DRAW_COMMAND_CIRCLE, E.Code, E.Message);
    on E: Exception do
      AError := DrawErrorJSON(DRAW_COMMAND_CIRCLE, DRAW_ERR_INTERNAL_ERROR,
        E.ClassName + ': ' + E.Message);
  end;
  if AError <> '' then
    LogFailure(DRAW_IPC_CIRCLE, AError);
  Result := AError = '';
end;


{=============================================================================
  РЕГИСТРАЦИЯ КОМАНД
=============================================================================}

procedure HTTPDrawRegisterCommands;
begin
  RegisterHTTPIPCCommand(
    DRAW_IPC_SUPERLINE,
    @HTTPCommandDrawSuperLine
  );

  RegisterHTTPIPCCommand(
    DRAW_IPC_CIRCLE,
    @HTTPCommandDrawCircle
  );
end;


{=============================================================================
  INITIALIZATION
=============================================================================}

initialization

  ProgramLog.LogOutFormatStr(
    'Unit "%s" initialization',
    [{$INCLUDE %FILE%}],
    LM_Info,
    UnitsInitializeLMId
  );

  HTTPDrawRegisterCommands;


{=============================================================================
  FINALIZATION
=============================================================================}

finalization

  ProgramLog.LogOutFormatStr(
    'Unit "%s" finalization',
    [{$INCLUDE %FILE%}],
    LM_Info,
    UnitsFinalizeLMId
  );

end.
