unit LegacyColorChecks;

{$mode objfpc}{$H+}

interface

uses umain;

procedure RunLegacyColorChecks(AForm: TForm1);

implementation

uses
  Forms, Controls, Classes, SysUtils, Graphics, StdCtrls, ExtCtrls,
  BCColors, BCColorUtils, BCColorPicker, BCComboBox, BCButton;

type
  TPickerCheck = class
  private
    FTimer: TTimer;
    FExpected, FError: string;
    FChecks, FPairs, FPickerConfirmations: integer;
    FOpenPicker: boolean;
    procedure Check(OK: boolean; const MessageText: string);
    procedure Tick(Sender: TObject);
    procedure CheckPair(Color: TBCLinkedColor; OldColor: TColor; OldAlpha: byte);
    procedure CheckState(State: TBCButtonState);
    procedure CheckCombo(Combo: TBCComboBox);
    procedure CheckAdditionalControls(AForm: TForm1);
    procedure CheckLoadedForm(AForm: TForm1);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Run(AForm: TForm1);
  end;

constructor TPickerCheck.Create;
begin
  inherited Create;
  FTimer := TTimer.Create(nil);
  FTimer.Enabled := False;
  FTimer.Interval := 20;
  FTimer.OnTimer := @Tick;
end;

destructor TPickerCheck.Destroy;
begin
  FTimer.Free;
  inherited Destroy;
end;

procedure TPickerCheck.Check(OK: boolean; const MessageText: string);
begin
  Inc(FChecks);
  if not OK then raise Exception.Create(MessageText);
end;

{ Read the text shown by the modal picker, then confirm without editing. }
procedure TPickerCheck.Tick(Sender: TObject);
var
  Form: TCustomForm;
  Actual: string;
  i: integer;
begin
  // Creating/scaling a picker can process messages before its value is assigned.
  // Use an open modal picker, not OS focus or a picker already being closed.
  Form := nil;
  for i := 0 to Screen.CustomFormCount-1 do
    if (Screen.CustomForms[i] is TBCColorPickerForm) and
      (fsModal in Screen.CustomForms[i].FormState) and
      (Screen.CustomForms[i].ModalResult = mrNone) then
    begin
      Form := Screen.CustomForms[i];
      break;
    end;
  if Form = nil then Exit;
  FTimer.Enabled := False;
  try
    Actual := TEdit(Form.FindComponent('ColorText')).Text;
    Check(Actual = FExpected, 'picker expected ' + FExpected + ', got ' + Actual);
    TButton(Form.FindComponent('OKButton')).Click;
  except
    on E: Exception do
    begin
      FError := E.Message;
      Form.ModalResult := mrCancel;
    end;
  end;
end;

{ Compare each linked value with its loaded legacy pair and check text round-trip. }
procedure TPickerCheck.CheckPair(Color: TBCLinkedColor; OldColor: TColor; OldAlpha: byte);
var
  Value, Parsed: TBCColorValue;
  Accepted: boolean;
begin
  Inc(FPairs);
  Value := TBCColorValue.New(OldColor, OldAlpha);
  Check(Color.SameValueAs(Value), 'linked value differs from loaded legacy pair');
  FExpected := BCToStr(Value);
  if FPairs mod 25 = 0 then
  begin
    WriteLn('Checking legacy colour pair ', FPairs, ': ', FExpected);
    Flush(Output);
  end;
  Check(TryStrToBC(FExpected, Parsed) and (Parsed = Value), 'text roundtrip: ' + FExpected);
  if not FOpenPicker then Exit;
  Inc(FPickerConfirmations);
  FError := '';
  FTimer.Enabled := True;
  Accepted := ExecuteBCColorPicker(Color);
  Check(Accepted and (FError = ''), 'picker failed: ' + FError);
  Check(Color.SameValueAs(Value), 'picker changed loaded color or alpha');
end;

procedure TPickerCheck.CheckState(State: TBCButtonState);
begin
  with State do
  begin
    CheckPair(Background.AlphaColor, Background.Color, Background.ColorOpacity);
    CheckPair(Border.AlphaColor, Border.Color, Border.ColorOpacity);
    CheckPair(Border.LightAlphaColor, Border.LightColor, Border.LightOpacity);
    CheckPair(FontEx.ShadowAlphaColor, FontEx.ShadowColor, FontEx.ShadowColorOpacity);
    with Background.Gradient1 do
    begin
      CheckPair(StartAlphaColor, StartColor, StartColorOpacity);
      CheckPair(EndAlphaColor, EndColor, EndColorOpacity);
    end;
    with Background.Gradient2 do
    begin
      CheckPair(StartAlphaColor, StartColor, StartColorOpacity);
      CheckPair(EndAlphaColor, EndColor, EndColorOpacity);
    end;
  end;
end;

procedure TPickerCheck.CheckCombo(Combo: TBCComboBox);
begin
  Check((Combo.Items.Count = 3) and (Combo.Items[0] = 'Red') and
    (Combo.Items[1] = 'Green') and (Combo.Items[2] = 'Blue'), 'loaded combo items');
  CheckPair(Combo.FocusBorderAlphaColor, Combo.FocusBorderColor, Combo.FocusBorderOpacity);
  CheckState(Combo.StateNormal);
  CheckState(Combo.StateHover);
  CheckState(Combo.StateClicked);
end;

procedure TPickerCheck.CheckAdditionalControls(AForm: TForm1);
begin
  with AForm do
  begin
    Check((LegacyShape.FillColor = clRed) and (LegacyShape.FillOpacity = 0), 'literal transparent shape fill');
    Check((LegacyShape.BorderColor = clHighlight) and (LegacyShape.BorderOpacity = 255), 'literal shape border');
    Check((LegacyKnob.PositionColor = clHotLight) and (LegacyKnob.PositionOpacity = 1), 'literal knob alpha 1');
    Check((LegacySpinner.PositionSettings.FillColor = 197121) and
      (LegacySpinner.PositionSettings.Opacity = 254), 'literal spinner alpha 254');
    Check((LegacySVG.Color = clForm) and (LegacySVG.ColorOpacity = 128), 'literal SVG background');
    Check((LegacyLED.BorderColor = clDefault) and (LegacyLED.BorderOpacity = 0) and
      (LegacyLED.FillOpacity = 76), 'literal LED border and independent fill alpha');
    Check((LegacyChecks.FocusBorderColor = clMenuHighlight) and
      (LegacyChecks.FocusBorderOpacity = 178), 'literal checklist focus border');
    Check((LegacyChecks.Items.Count = 2) and (LegacyChecks.Items[0] = 'A') and
      (LegacyChecks.Items[1] = 'B'), 'literal checklist items');
    CheckPair(LegacyShape.FillAlphaColor, clRed, 0);
    CheckPair(LegacyShape.BorderAlphaColor, clHighlight, 255);
    CheckPair(LegacyKnob.PositionAlphaColor, clHotLight, 1);
    CheckPair(LegacySpinner.PositionSettings.FillAlphaColor, 197121, 254);
    CheckPair(LegacySVG.AlphaColor, clForm, 128);
    CheckPair(LegacyLED.BorderAlphaColor, clDefault, 0);
    CheckPair(LegacyChecks.FocusBorderAlphaColor, clMenuHighlight, 178);
    Check(LegacyLED.FillOpacity = 76, 'editing LED border leaves fill opacity alone');
  end;
end;

procedure TPickerCheck.CheckLoadedForm(AForm: TForm1);
begin
  Check(AForm.BCComboBox1.FocusBorderColor = 3368601, 'literal focus color');
  Check(AForm.BCComboBox1.FocusBorderOpacity = 200, 'literal focus opacity');
  Check(AForm.BCComboBox3.StateNormal.Background.Color = clBtnFace, 'literal system color');
  Check(AForm.BCComboBox4.StateClicked.Background.ColorOpacity = 76, 'literal alpha 76');
  Check(AForm.BCComboBox4.StateClicked.Border.ColorOpacity = 178, 'literal alpha 178');
  CheckCombo(AForm.BCComboBox1);
  CheckCombo(AForm.BCComboBox2);
  CheckCombo(AForm.BCComboBox3);
  CheckCombo(AForm.BCComboBox4);
  CheckAdditionalControls(AForm);
end;

procedure TPickerCheck.Run(AForm: TForm1);
var
  BinaryStream, TextStream: TMemoryStream;
  SavedText: string;
  Reloaded: TForm1;
begin
  FOpenPicker := True;
  CheckLoadedForm(AForm);
  WriteLn('Picker confirmations completed; saving and reloading the legacy form.');
  Flush(Output);
  BinaryStream := TMemoryStream.Create;
  TextStream := TMemoryStream.Create;
  Reloaded := nil;
  try
    BinaryStream.WriteComponent(AForm);
    BinaryStream.Position := 0;
    ObjectBinaryToText(BinaryStream, TextStream);
    SetLength(SavedText, TextStream.Size);
    if Length(SavedText) > 0 then
    begin
      TextStream.Position := 0;
      TextStream.ReadBuffer(SavedText[1], Length(SavedText));
    end;
    Check(Pos('AlphaColor', SavedText) = 0, 'linked adapters are not written to LFM');
    Reloaded := TForm1.CreateNew(nil);
    BinaryStream.Position := 0;
    BinaryStream.ReadComponent(Reloaded);
    FOpenPicker := False;
    CheckLoadedForm(Reloaded);
  finally
    Reloaded.Free;
    TextStream.Free;
    BinaryStream.Free;
  end;
  WriteLn('PASS: ', FChecks, ' checks; ', FPairs,
    ' linked pair checks; ', FPickerConfirmations, ' picker confirmations');
end;

procedure RunLegacyColorChecks(AForm: TForm1);
var
  Checker: TPickerCheck;
begin
  Checker := TPickerCheck.Create;
  try
    Checker.Run(AForm);
  finally
    Checker.Free;
  end;
end;

end.
