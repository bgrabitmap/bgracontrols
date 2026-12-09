{ Components loaded with legacy TColor and color/opacity properties.
  The optional demo also exercises checked-item lifetime interactively. }
unit umain;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, BCComboBox, BCCheckComboBox,
  BGRAShape, BGRAKnob, SuperSpinner, BCSVGViewer, SuperLED;

type

  { TForm1 }

  TForm1 = class(TForm)
    BCComboBox1: TBCComboBox;
    BCComboBox2: TBCComboBox;
    BCComboBox3: TBCComboBox;
    BCComboBox4: TBCComboBox;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    LegacyShape: TBGRAShape;
    LegacyKnob: TBGRAKnob;
    LegacySpinner: TSuperSpinner;
    LegacySVG: TBCSVGViewer;
    LegacyLED: TSuperLED;
    LegacyChecks: TBCCheckComboBox;
    ExtraLabel: TLabel;
  private
    FStatus: TLabel;
    FChanges: integer;
    procedure DemoAction(Sender: TObject);
    procedure DemoChanged(Sender: TObject);
    procedure UpdateDemoStatus;
  public
    procedure PrepareCompatibilityDemo;
  end;

var
  Form1: TForm1;

implementation

{$R *.lfm}

procedure TForm1.UpdateDemoStatus;
var i: integer; s: string;
begin
  s := '';
  for i := 0 to LegacyChecks.Items.Count-1 do
  begin
    if i > 0 then s := s + ' | ';
    s := s + LegacyChecks.Items[i];
    if LegacyChecks.Checked[i] then s := s + ' [x]' else s := s + ' [ ]';
  end;
  FStatus.Caption := s + LineEnding + 'User change notifications: ' + IntToStr(FChanges);
end;

procedure TForm1.DemoChanged(Sender: TObject);
begin
  Inc(FChanges);
  UpdateDemoStatus;
end;

procedure TForm1.DemoAction(Sender: TObject);
begin
  case TButton(Sender).Tag of
    0: begin
      LegacyChecks.Clear;
      LegacyChecks.Items.Add('A'); LegacyChecks.Items.Add('B');
      LegacyChecks.Checked[1] := True;
      FChanges := 0;
    end;
    1: LegacyChecks.Items.Insert(0,'X');
    2: if LegacyChecks.Items.Count > 0 then LegacyChecks.Items.Delete(0);
    3: begin
      LegacyChecks.Items.Clear;
      LegacyChecks.Items.Add('X'); LegacyChecks.Items.Add('Y');
    end;
  end;
  UpdateDemoStatus;
end;

procedure TForm1.PrepareCompatibilityDemo;
const Captions: array[0..3] of string = ('Reset A/B', 'Insert X first', 'Delete first', 'Clear; add X/Y');
var i: integer; b: TButton; hintLabel: TLabel;
  procedure AddLabel(const ACaption: string; X,Y: integer);
  var labelControl: TLabel;
  begin
    labelControl := TLabel.Create(Self); labelControl.Parent := Self;
    labelControl.Left := Scale96ToForm(X); labelControl.Top := Scale96ToForm(Y);
    labelControl.Caption := ACaption;
  end;
begin
  Caption := 'Legacy LFM colours and checklist compatibility';
  AddLabel('Shape',320,100);
  AddLabel('Knob',430,115);
  AddLabel('Spinner',530,115);
  AddLabel('SVG background',320,190);
  AddLabel('LED',430,205);
  AddLabel('Checked combo (open the dropdown)',320,220);
  ClientHeight := Scale96ToForm(520);
  hintLabel := TLabel.Create(Self); hintLabel.Parent := Self;
  hintLabel.SetBounds(Scale96ToForm(16),Scale96ToForm(354),Scale96ToForm(680),Scale96ToForm(38));
  hintLabel.AutoSize := False;
  hintLabel.WordWrap := True;
  hintLabel.Caption := 'Checklist: B starts checked. Inserting/deleting before B must keep B checked. Clear must remove old checks.';
  FStatus := TLabel.Create(Self); FStatus.Parent := Self;
  FStatus.SetBounds(Scale96ToForm(16),Scale96ToForm(446),Scale96ToForm(680),Scale96ToForm(50));
  FStatus.AutoSize := False;
  for i := 0 to 3 do
  begin
    b := TButton.Create(Self); b.Parent := Self;
    b.SetBounds(Scale96ToForm(16+i*168),Scale96ToForm(400),Scale96ToForm(160),Scale96ToForm(30));
    b.Caption := Captions[i];
    b.Tag := i; b.OnClick := @DemoAction;
    if i = 0 then b.Click;
  end;
  LegacyChecks.OnChange := @DemoChanged;
  UpdateDemoStatus;
end;

end.
