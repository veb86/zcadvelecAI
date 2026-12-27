program printjob;

{$mode objfpc}{$H+}
{$codepage utf8}

uses cthreads, Interfaces, Forms, SysUtils, Classes, Controls, StdCtrls, ExtCtrls,
  Printers, PostScriptCanvas, uzcfPrintPreview, uzedrawingsimple, uzcdrawings,
  uzglviewareacanvas, uzgldrawcontext, uzegeometrytypes, uzegeometry,
  uzeentitiestree, uzeentline, uzeenttext, uzestylestexts, uzefontmanager,
  uzeffttf, uzccommandsmanager, uzccommand_print;

type
  // Подменяем только системное устройство, сохраняя TPrinter и его холст.
  TTestPrinter = class(TPrinter)
    procedure DoEnumPrinters(Lst: TStrings); override;
    function DoSetPrinter(Name: string): Integer; override;
    function GetXDPI: Integer; override;
    function GetYDPI: Integer; override;
  end;
  TDialogDriver = class(TTimer)
  public
    Step: Integer;
    procedure SelectItem(Sender: TObject);
  end;

procedure TTestPrinter.DoEnumPrinters(Lst: TStrings);
begin
  Lst.Add('Test printer');
end;

function TTestPrinter.DoSetPrinter(Name: string): Integer;
begin
  Result := 0;
end;

function TTestPrinter.GetXDPI: Integer;
begin
  Result := 254;
end;

function TTestPrinter.GetYDPI: Integer;
begin
  Result := GetXDPI;
end;

// Выбираем устройство и параметры в реальных диалогах LCL.
procedure TDialogDriver.SelectItem(Sender: TObject);
const
  Choices: array[0..2] of string = ('ZCAD PDF','A3','Landscape');
var
  Form: TForm;
  I: Integer;
begin
  Form := Screen.ActiveForm;
  if Form = nil then Exit;
  for I := 0 to Form.ComponentCount-1 do
    if Form.Components[I] is TComboBox then begin
      with TComboBox(Form.Components[I]) do begin
        if (Step=0) and (Items.IndexOf('Test printer')<0) then Halt(3);
        ItemIndex := Items.IndexOf(Choices[Step]);
        if ItemIndex<0 then Halt(4);
      end;
      Inc(Step);
      Enabled := Step<Length(Choices);
      Form.ModalResult := mrOK;
      Exit;
    end;
end;

procedure TestPrint;
var
  SystemPrinter: TPrinter;
  Driver: TDialogDriver;
begin
  SystemPrinter := Printer;
  Printer := TTestPrinter.Create;
  Driver := TDialogDriver.Create(nil);
  try
    Printer.CanvasClass := TPostScriptPrinterCanvas;
    Print.p1 := TzePoint3d.Make(0,0,0);
    Print.p2 := TzePoint3d.Make(150,100,0);
    PrintParam.FitToPage := False;
    PrintParam.Scale := 1;
    Print.OutputPrinter;
    if Printer.Printing then Halt(5);
    TPostScriptPrinterCanvas(Printer.Canvas).SaveToFile(ParamStr(2) + '/printer.ps');
    Driver.Interval := 50;
    Driver.OnTimer := @Driver.SelectItem;
    Driver.Enabled := True;
    Print.SelectPrinter(0);
    if not Print.PDFSelected then Halt(6);
    Print.OutputPDF(ParamStr(2) + '/portrait.pdf');
    Print.SelectPaper(0);
    PrintParam.FitToPage := True;
    Print.Preview(0);
    PreviewForm.Image1.Picture.SaveToFile(ParamStr(2) + '/preview.bmp');
    FreeAndNil(PreviewForm);
    Print.OutputPDF(ParamStr(2) + '/landscape.pdf');
    if Printer.Printers.Count<>1 then Halt(7);
  finally
    Driver.Free;
    Printer.Free;
    Printer := SystemPrinter;
  end;
end;

procedure Run;
var
  Drawing: TSimpleDrawing;
  View: TCanvasViewArea;
  DC: TDrawContext;
  Line: PGDBObjLine;
  LabelObj: PGDBObjText;
  Style: GDBTextStyle;
begin
  Application.Initialize;
  if CommandManager.FindCommand('PRINT') = nil then Halt(1);
  Drawing.Init(nil);
  Drawing.GetPCamera^.modelMatrix := cOneMatrix;
  Drawing.GetPCamera^.projMatrix := cOneMatrix;
  View := TCanvasViewArea.Create(nil);
  Style.Init('PrintTTF');
  try
    Drawing.wa := View;
    View.PDWG := @Drawing;
    Drawings.CurrentDWG := @Drawing;
    DC := Drawing.CreateDrawingRC(True);
    New(Line, Init(Drawing.pObjRoot, Drawing.GetCurrentLayer, 25,
      TzePoint3d.Make(10,20,0), TzePoint3d.Make(110,20,0)));
    Drawing.pObjRoot^.GoodAddObjectToObjArray(Line);
    Line^.FormatEntity(Drawing,DC);
    Style.FontFile := ParamStr(1);
    Style.pfont := FontManager.addFonfByFile(Style.FontFile);
    LabelObj := AllocAndInitText(Drawing.pObjRoot);
    LabelObj^.VP.Layer := Drawing.GetCurrentLayer;
    LabelObj^.TXTStyle := @Style;
    LabelObj^.Content := 'Привет Ёё Йй № 125';
    LabelObj^.TextProp.Size := 5;
    LabelObj^.Local.P_insert := TzePoint3d.Make(10,40,0);
    Drawing.pObjRoot^.GoodAddObjectToObjArray(LabelObj);
    LabelObj^.FormatEntity(Drawing,DC);
    with Drawing.pObjRoot^ do begin
      CalcBB(DC);
      ObjArray.ObjTree.MakeTreeFrom(ObjArray,VP.BoundingBox,nil);
    end;
    TestPrint;
  finally
    Drawings.CurrentDWG := nil;
    Drawing.wa := nil;
    View.Free;
    Drawing.Done;
    Style.Done;
  end;
end;

begin
  try
    Run;
  except
    on E: Exception do begin
      WriteLn(StdErr,E.Message);
      DumpExceptionBackTrace(StdErr);
      Halt(2);
    end;
  end;
end.
