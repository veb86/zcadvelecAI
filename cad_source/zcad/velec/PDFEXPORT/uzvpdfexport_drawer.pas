{ ZCAD, модуль печати PDF. OpenAI Codex, 2026.
  Преобразует примитивы TZGLCanvasDrawer в объекты fpPDF. }
unit uzvpdfexport_drawer;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, fppdf, uzgldrawercanvas, uzgldrawerabstract,
  uzgvertex3sarray, uzegeometrytypes;

const
  PDFUnitsPerMM = 10;

type
  TPDFDrawer = class(TZGLCanvasDrawer)
  private
    FDoc: TPDFDocument;
    FPage: TPDFPage;
    FFonts: TStringList;
    FHeight: Double;
    function RegisterFont(const Path: string): Integer;
    procedure Fill(const Points: array of Double);
  public
    constructor Create(WidthMM, HeightMM: Integer);
    destructor Destroy; override;
    procedure Save(const Path: string);
    procedure SetPrintClip(const Bounds: TRect); override;
    procedure SetDrawMode(const Mode: TZGLDrawMode); override;
    procedure ClearScreen(Stencil: Boolean); override;
    procedure _createPen; override;
    procedure InternalDrawLine(const X1,Y1,X2,Y2: TStoredType); override;
    procedure InternalDrawPoint(const X,Y: TStoredType); override;
    procedure InternalDrawTriangle(const X1,Y1,X2,Y2,X3,Y3: TStoredType); override;
    procedure InternalDrawQuad(const X1,Y1,X2,Y2,X3,Y3,X4,Y4: TStoredType); override;
    function TryDrawGlyph(Font: Pointer; Code, Spaces: Integer;
      const Transform: TzeTypedMatrix4d): Boolean; override;
  end;

implementation

uses Math, fpttf, uzefont;

const
  PointsPerMM = 72 / 25.4;
  PointsPerUnit = PointsPerMM / PDFUnitsPerMM;

// Размеры MediaBox в fpPDF задаются целыми пунктами.
constructor TPDFDrawer.Create(WidthMM, HeightMM: Integer);
var
  Paper: TPDFPaper;
begin
  inherited Create;
  FFonts := TStringList.Create;
  FFonts.OwnsObjects := True;
  FFonts.CaseSensitive := True;
  FDoc := TPDFDocument.Create(nil);
  FDoc.Options := [poCompressFonts, poCompressText];
  FDoc.DefaultUnitOfMeasure := uomPixels;
  FDoc.StartDocument;
  FPage := FDoc.Pages.AddPage;
  FDoc.Sections.AddSection.AddPage(FPage);
  FHeight := HeightMM * PointsPerMM;
  Paper := Default(TPDFPaper);
  Paper.W := Round(WidthMM * PointsPerMM);
  Paper.H := Round(FHeight);
  FPage.Paper := Paper;
  FPage.PaperType := ptCustom;
end;

// Документ владеет страницей и всеми командами.
destructor TPDFDrawer.Destroy;
begin
  FDoc.Free;
  FFonts.Free;
  inherited;
end;

procedure TPDFDrawer.Save(const Path: string);
begin
  FDoc.SaveToFile(Path);
end;

// Начало координат PDF находится слева внизу.
procedure TPDFDrawer.SetPrintClip(const Bounds: TRect);
begin
  with Bounds do
    FPage.DrawRect(Left * PointsPerUnit, FHeight - Bottom * PointsPerUnit,
      (Right - Left) * PointsPerUnit, (Bottom - Top) * PointsPerUnit, 0, False, False);
  FPage.ClipPath;
end;

// Режимы XOR и очистка экранного буфера для бумаги не нужны.
procedure TPDFDrawer.SetDrawMode(const Mode: TZGLDrawMode);
begin
end;

procedure TPDFDrawer.ClearScreen(Stencil: Boolean);
begin
end;

// LCL хранит каналы цвета в порядке BGR.
procedure TPDFDrawer._createPen;
var
  RGB: Cardinal;
begin
  RGB := ((PenColor and $FF) shl 16) or (PenColor and $FF00) or
    ((PenColor shr 16) and $FF);
  FPage.SetColor(RGB, True);
  FPage.SetColor(RGB, False);
  case PenStyle of
    TPS_Dot: FPage.SetPenStyle(ppsDot);
    TPS_Dash: FPage.SetPenStyle(ppsDash);
  else
    FPage.SetPenStyle(ppsSolid);
  end;
end;

procedure TPDFDrawer.InternalDrawLine(const X1,Y1,X2,Y2: TStoredType);
begin
  FPage.DrawLine(X1 * PointsPerUnit, FHeight - Y1 * PointsPerUnit,
    X2 * PointsPerUnit, FHeight - Y2 * PointsPerUnit, Max(1, LineWidth) * PointsPerUnit);
end;

procedure TPDFDrawer.InternalDrawPoint(const X,Y: TStoredType);
var
  Size: Double;
begin
  Size := Max(1.0, PointSize) * PointsPerUnit;
  FPage.DrawRect(X * PointsPerUnit - Size/2, FHeight - Y * PointsPerUnit - Size/2,
    Size, Size, 0, True, False);
end;

// Заливаем без обводки, чтобы не утолщать края треугольников.
procedure TPDFDrawer.Fill(const Points: array of Double);
var
  I: Integer;
begin
  FPage.MoveTo(Points[0] * PointsPerUnit, FHeight - Points[1] * PointsPerUnit);
  for I := 1 to Length(Points) div 2 - 1 do
    FPage.DrawLine(0, 0, Points[2*I] * PointsPerUnit,
      FHeight - Points[2*I+1] * PointsPerUnit, 0, False);
  FPage.AddObject(TPDFFreeFormString.Create(FDoc, 'f'#10));
end;

procedure TPDFDrawer.InternalDrawTriangle(const X1,Y1,X2,Y2,X3,Y3: TStoredType);
begin
  Fill([X1,Y1,X2,Y2,X3,Y3]);
end;

procedure TPDFDrawer.InternalDrawQuad(const X1,Y1,X2,Y2,X3,Y3,X4,Y4: TStoredType);
begin
  Fill([X1,Y1,X2,Y2,X3,Y3,X4,Y4]);
end;

// Один ресурс на файл, даже при совпадении PostScript-имён.
function TPDFDrawer.RegisterFont(const Path: string): Integer;
var
  Item: TFPFontCacheItem;
  Name: string;
begin
  Result := FFonts.IndexOf(Path);
  if Result >= 0 then Exit;
  Item := TFPFontCacheItem.Create(Path);
  Result := FFonts.AddObject(Path, Item);
  Name := Item.PostScriptName;
  if Name = '' then Name := 'ZCADFont';
  while FDoc.Fonts.FindFont(Name) >= 0 do
    Name := Name + '-' + IntToStr(Result);
  if FDoc.AddFont(ExpandFileName(Path), Name) <> Result then
    raise Exception.Create('Ошибка регистрации TTF: ' + Path);
end;

// Сохраняем матрицу ZCAD, включая наклон, отражение и дробную высоту.
// Размер в один пункт позволяет передать точный масштаб через оператор cm.
function TPDFDrawer.TryDrawGlyph(Font: Pointer; Code, Spaces: Integer;
  const Transform: TzeTypedMatrix4d): Boolean;
var
  Source: PGDBfont;
  Item: TFPFontCacheItem;
  ID: Integer;
  Glyph: UTF8String;
  Origin, AxisX, AxisY: TzePoint3d;
  Em, Width: Double;
  Numbers: TFormatSettings;
begin
  Result := False;
  Source := PGDBfont(Font);
  if (Source = nil) or not SameText(ExtractFileExt(Source^.fontfile), '.ttf') then Exit;
  ID := RegisterFont(Source^.fontfile);
  Item := TFPFontCacheItem(FFonts.Objects[ID]);
  if (Code < 0) or (Code >= Length(Item.FontData.Chars)) or
     (Item.FontData.GetGlyphIndex(Code) = 0) then Exit;
  Glyph := UTF8Encode(WideChar(Code));
  Width := Item.TextWidth(Glyph, 0);
  if Width <= 0 then Exit;
  Em := Source^.GetOrReplaceSymbolInfo(Code)^.NextSymX * Item.FontData.Head.UnitsPerEm / Width;
  pushMatrixAndSetTransform(Transform);
  try
    Origin := TranslatePointWithLocalCS(TzePoint3d.Make(0,0,0));
    AxisX := TranslatePointWithLocalCS(TzePoint3d.Make(Em,0,0));
    AxisY := TranslatePointWithLocalCS(TzePoint3d.Make(0,Em,0));
  finally
    popMatrix;
  end;
  Numbers := DefaultFormatSettings;
  Numbers.DecimalSeparator := '.';
  FPage.PushGraphicsStack;
  FPage.AddObject(TPDFFreeFormString.Create(FDoc,
    Format('%.6f %.6f %.6f %.6f %.6f %.6f cm'#10, [
      (AxisX.x-Origin.x)*PointsPerUnit, (Origin.y-AxisX.y)*PointsPerUnit,
      (AxisY.x-Origin.x)*PointsPerUnit, (Origin.y-AxisY.y)*PointsPerUnit,
      Origin.x*PointsPerUnit, FHeight-Origin.y*PointsPerUnit], Numbers)));
  FPage.SetFont(ID, 1);
  FPage.WriteText(0, 0, Glyph + StringOfChar(' ', Spaces));
  FPage.PopGraphicsStack;
  Result := True;
end;

end.
