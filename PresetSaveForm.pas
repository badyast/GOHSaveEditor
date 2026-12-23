unit PresetSaveForm;

interface

uses
  Winapi.Windows, Winapi.Messages, System.SysUtils, System.Variants, System.Classes,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls, Vcl.ExtCtrls,
  System.UITypes, AppSettings, AppLanguage, SquadPresets;

type
  TGroupInfo = record
    StageFilter: string;
    DisplayName: string;
    SquadCount: Integer;
    InAllGroups: Boolean; // Teil der Vorlage "Alle Gruppen" (Gruppen 1-5)
  end;

  TFrmPresetSave = class(TForm)
    LblName: TLabel;
    EdtName: TEdit;
    LblGroup: TLabel;
    CmbGroup: TComboBox;
    LblInfo: TLabel;
    BtnOK: TButton;
    BtnCancel: TButton;
    LblExisting: TLabel;
    ListBoxPresets: TListBox;
    BtnDelete: TButton;
    procedure FormCreate(Sender: TObject);
    procedure BtnOKClick(Sender: TObject);
    procedure BtnCancelClick(Sender: TObject);
    procedure EdtNameChange(Sender: TObject);
    procedure CmbGroupChange(Sender: TObject);
    procedure ListBoxPresetsClick(Sender: TObject);
    procedure BtnDeleteClick(Sender: TObject);
  private
    FAvailableGroups: TArray<TGroupInfo>;
    FEntries: TArray<TPresetEntry>;
    procedure LoadPresetList;
    // Index der Vorlage mit dem eingegebenen Namen, -1 = keine
    function FindOverwriteIndex: Integer;
    procedure ApplyLanguage;
    procedure UpdateInfo;
  public
    procedure SetAvailableGroups(const Groups: TArray<TGroupInfo>);
    function GetPresetName: string;
    // True = alle Gruppen 1-5 speichern
    function AllGroupsSelected: Boolean;
    // Nur gueltig, wenn AllGroupsSelected = False
    function GetSelectedStageFilter: string;
    // Datei, die ersetzt werden soll; leer = neue Vorlage
    function GetOverwriteFile: string;
  end;

var
  FrmPresetSave: TFrmPresetSave;

implementation

{$R *.dfm}

procedure TFrmPresetSave.FormCreate(Sender: TObject);
begin
  ApplyLanguage;
  BtnOK.Enabled := False;
  LoadPresetList;
end;

procedure TFrmPresetSave.ApplyLanguage;
var
  Lang: TLanguageStrings;
begin
  Lang := GetLanguageStrings(Settings.Language);
  Caption := Lang.PresetSaveCaption;
  LblName.Caption := Lang.PresetNameLabel;
  LblGroup.Caption := Lang.PresetGroupLabel;
  BtnOK.Caption := Lang.BtnOK;
  BtnCancel.Caption := Lang.BtnCancel;
  LblExisting.Caption := Lang.PresetExistingLabel;
  BtnDelete.Caption := Lang.PresetDeleteButton;
end;

procedure TFrmPresetSave.LoadPresetList;
var
  I: Integer;
begin
  FEntries := GetPresetManager.GetPresetEntries;
  ListBoxPresets.Items.BeginUpdate;
  try
    ListBoxPresets.Items.Clear;
    for I := 0 to High(FEntries) do
      ListBoxPresets.Items.Add(FEntries[I].DisplayName);
  finally
    ListBoxPresets.Items.EndUpdate;
  end;
  ListBoxPresets.ItemIndex := FindOverwriteIndex;
  BtnDelete.Enabled := ListBoxPresets.ItemIndex >= 0;
end;

function TFrmPresetSave.FindOverwriteIndex: Integer;
var
  I: Integer;
begin
  // Bei gleichnamigen Vorlagen zaehlt die in der Liste ausgewaehlte
  I := ListBoxPresets.ItemIndex;
  if (I >= 0) and (I < Length(FEntries)) and FEntries[I].HasName(EdtName.Text) then
    Exit(I);

  for I := 0 to High(FEntries) do
    if FEntries[I].HasName(EdtName.Text) then
      Exit(I);
  Result := -1;
end;

function TFrmPresetSave.GetOverwriteFile: string;
var
  Index: Integer;
begin
  Index := FindOverwriteIndex;
  if Index >= 0 then
    Result := FEntries[Index].FileName
  else
    Result := '';
end;

procedure TFrmPresetSave.ListBoxPresetsClick(Sender: TObject);
var
  Index, I: Integer;
begin
  Index := ListBoxPresets.ItemIndex;
  BtnDelete.Enabled := Index >= 0;
  if (Index < 0) or not FEntries[Index].Valid then
    Exit;

  // Name und Gruppe der Vorlage uebernehmen, damit sie direkt ersetzt werden kann
  EdtName.Text := FEntries[Index].Preset.Name;
  if Length(FEntries[Index].Preset.Groups) > 1 then
    CmbGroup.ItemIndex := 0
  else if Length(FEntries[Index].Preset.Groups) = 1 then
    for I := 0 to High(FAvailableGroups) do
      if SameText(FAvailableGroups[I].StageFilter, FEntries[Index].Preset.Groups[0].StageFilter) then
        CmbGroup.ItemIndex := I + 1;
  UpdateInfo;
end;

procedure TFrmPresetSave.BtnDeleteClick(Sender: TObject);
var
  Index: Integer;
begin
  Index := ListBoxPresets.ItemIndex;
  if Index < 0 then
    Exit;

  if MessageDlg(Format(GetLanguageStrings(Settings.Language).PresetDeleteConfirm,
    [FEntries[Index].DisplayName]), mtConfirmation, [mbYes, mbNo], 0) = mrYes then
  begin
    GetPresetManager.DeletePreset(FEntries[Index].FileName);
    LoadPresetList;
  end;
end;

procedure TFrmPresetSave.SetAvailableGroups(const Groups: TArray<TGroupInfo>);
var
  I: Integer;
  Lang: TLanguageStrings;
begin
  Lang := GetLanguageStrings(Settings.Language);
  FAvailableGroups := Groups;
  CmbGroup.Items.Clear;
  // Index 0 = alle Gruppen, danach die einzelnen Gruppen
  CmbGroup.Items.Add(Lang.PresetAllGroups);
  for I := 0 to Length(Groups) - 1 do
    CmbGroup.Items.Add(Groups[I].DisplayName);
  CmbGroup.ItemIndex := 0;
  UpdateInfo;
end;

procedure TFrmPresetSave.UpdateInfo;
var
  I, Total: Integer;
  Lines: TStringList;
  Lang: TLanguageStrings;
begin
  Lang := GetLanguageStrings(Settings.Language);

  if AllGroupsSelected then
  begin
    Lines := TStringList.Create;
    try
      Total := 0;
      for I := 0 to Length(FAvailableGroups) - 1 do
        if FAvailableGroups[I].InAllGroups then
        begin
          Lines.Add(Format(Lang.PresetGroupLine,
            [FAvailableGroups[I].DisplayName, FAvailableGroups[I].SquadCount]));
          Inc(Total, FAvailableGroups[I].SquadCount);
        end;
      Lines.Add('');
      Lines.Add(Format(Lang.PresetSaveInfo, [Total]));
      LblInfo.Caption := TrimRight(Lines.Text);
    finally
      Lines.Free;
    end;
  end
  else if (CmbGroup.ItemIndex > 0) and (CmbGroup.ItemIndex <= Length(FAvailableGroups)) then
    LblInfo.Caption := Format(Lang.PresetSaveInfo,
      [FAvailableGroups[CmbGroup.ItemIndex - 1].SquadCount])
  else
    LblInfo.Caption := '';
end;

procedure TFrmPresetSave.CmbGroupChange(Sender: TObject);
begin
  UpdateInfo;
  EdtNameChange(Sender);
end;

procedure TFrmPresetSave.EdtNameChange(Sender: TObject);
begin
  BtnOK.Enabled := (Trim(EdtName.Text) <> '') and (CmbGroup.ItemIndex >= 0);
  // Zeigt in der Liste, welche Vorlage ersetzt wuerde
  ListBoxPresets.ItemIndex := FindOverwriteIndex;
  BtnDelete.Enabled := ListBoxPresets.ItemIndex >= 0;
end;

procedure TFrmPresetSave.BtnOKClick(Sender: TObject);
var
  Index: Integer;
begin
  if Trim(EdtName.Text) = '' then
  begin
    EdtName.SetFocus;
    Exit;
  end;

  Index := FindOverwriteIndex;
  if (Index >= 0) and
    (MessageDlg(Format(GetLanguageStrings(Settings.Language).PresetOverwriteConfirm,
      [FEntries[Index].DisplayName]), mtConfirmation, [mbYes, mbNo], 0) <> mrYes) then
    Exit;

  ModalResult := mrOK;
end;

procedure TFrmPresetSave.BtnCancelClick(Sender: TObject);
begin
  ModalResult := mrCancel;
end;

function TFrmPresetSave.GetPresetName: string;
begin
  Result := Trim(EdtName.Text);
end;

function TFrmPresetSave.AllGroupsSelected: Boolean;
begin
  Result := CmbGroup.ItemIndex = 0;
end;

function TFrmPresetSave.GetSelectedStageFilter: string;
begin
  if (CmbGroup.ItemIndex > 0) and (CmbGroup.ItemIndex <= Length(FAvailableGroups)) then
    Result := FAvailableGroups[CmbGroup.ItemIndex - 1].StageFilter
  else
    Result := '';
end;

end.
