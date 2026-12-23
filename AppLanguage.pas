unit AppLanguage;

interface

uses
  System.SysUtils;

type
  TLanguageStrings = record
    // MainForm
    FormCaption: string;
    NoFile: string;
    SourceNoSelection: string;
    TargetNoSelection: string;
    LoadingData: string;
    BtnLoadSave: string;
    BtnTransferDisabled: string;
    BtnSwapUnits: string;
    BtnSaveAs: string;
    BtnExportCsv: string;
    BtnExpandAll: string;
    BtnCollapseAll: string;
    ChkOnlyHumans: string;
    TabGeneral: string;
    TabInventory: string;
    // Inventory columns
    ColItem: string;
    ColType: string;
    ColCount: string;
    ColPosition: string;
    ColNote: string;
    // Menu
    MenuOptions: string;
    MenuBackupOptions: string;
    MenuDebugLevel: string;
    MenuLanguage: string;
    MenuTheme: string;
    ThemeLight: string;
    ThemeDark: string;
    // BackupOptionsForm
    BackupOptionsCaption: string;
    LblBackupFolder: string;
    LblMaxBackups: string;
    BtnBrowse: string;
    BtnOpenFolder: string;
    ChkUnlimited: string;
    BackupInfo: string;
    BtnOK: string;
    BtnCancel: string;
    // Messages
    MsgInvalidNumber: string;
    // Info Panel
    InfoNoUnitSelected: string;
    InfoEmptySlot: string;
    InfoUnitInformation: string;
    InfoUnitId: string;
    InfoType: string;
    InfoUnitClass: string;
    InfoName: string;
    InfoPosition: string;
    InfoVeterancy: string;
    InfoScore: string;
    InfoInfantryKills: string;
    InfoLastWeapon: string;
    InfoLastGrenade: string;
    InfoFsmState: string;
    InfoEquipped: string;
    // Status messages
    StatusLoadingUnitData: string;
    StatusLoadingSave: string;
    StatusSaveLoaded: string;
    StatusErrorLoading: string;
    StatusUnitsSwapped: string;
    StatusSavedSuccessfully: string;
    StatusErrorSaving: string;
    StatusExportingCsv: string;
    StatusCsvExported: string;
    StatusErrorCsvExport: string;
    StatusSortingSquads: string;
    StatusSquadsSorted: string;
    StatusErrorSorting: string;
    // Messages
    MsgUnsavedChanges: string;
    MsgUnsavedChangesTitle: string;
    MsgErrorSorting: string;
    MsgErrorSortingTitle: string;
    MenuSort: string;
    // Sort menu items
    SortByNameAsc: string;
    SortByNameDesc: string;
    SortByStageAsc: string;
    SortByStageDesc: string;
    SortByAvgVetAsc: string;
    SortByAvgVetDesc: string;
    SortByMaxVetAsc: string;
    SortByMaxVetDesc: string;
    // Additional UI strings
    UnitEmpty: string;
    UnitError: string;
    CsvWriting: string;
    StageNoGroup: string;
    GroupPrefix: string;
    GroupSpecial: string;
    SortCriteriaName: string;
    SortCriteriaStage: string;
    SortCriteriaAvgVet: string;
    SortCriteriaMaxVet: string;
    SelectBackupFolder: string;
    // Error messages
    ErrorLoadingTitle: string;
    ErrorLoading: string;
    ErrorSwappingTitle: string;
    ErrorSwapping: string;
    ErrorSavingTitle: string;
    ErrorSaving: string;
    ErrorCsvExportTitle: string;
    ErrorCsvExport: string;
    MsgNoSaveLoadedTitle: string;
    MsgNoSaveLoaded: string;
    MsgBackupFolderNotExist: string;
    // Help menu
    MenuHelp: string;
    MenuHelpContent: string;
    MenuAbout: string;
    // AboutForm
    AboutCaption: string;
    AboutVersion: string;
    AboutAuthor: string;
    AboutCoffee: string;
    AboutLicense: string;
    AboutDevelopment: string;
    BtnClose: string;
    // HelpForm
    HelpCaption: string;
    HelpTitle: string;
    HelpStatus: string;
    HelpIssues: string;
    HelpDisclaimer: string;
    // Preset Feature
    MenuPresets: string;
    MenuSavePreset: string;
    MenuLoadPreset: string;
    PresetSaveCaption: string;
    PresetLoadCaption: string;
    PresetNameLabel: string;
    PresetGroupLabel: string;
    PresetSaveInfo: string;
    PresetGroupLine: string;
    PresetAllGroups: string;
    PresetMissingSquads: string;
    PresetCreatedLabel: string;
    PresetGroupInfo: string;
    PresetSquadCountLabel: string;
    PresetLoadButton: string;
    PresetDeleteButton: string;
    PresetDeleteConfirm: string;
    PresetExistingLabel: string;
    PresetOverwriteConfirm: string;
    PresetNameExists: string;
    PresetRenameButton: string;
    PresetRenamePrompt: string;
    PresetLoadError: string;
    PresetSavedSuccess: string;
    PresetLoadedSuccess: string;
    PresetNoPresetsFound: string;
    // Close warning
    MsgCloseUnsaved: string;
    MsgCloseUnsavedTitle: string;
    ChkDontShowAgain: string;
    MenuWarnOnClose: string;
    // Mods editor
    MenuEditMods: string;
    ModsCaption: string;
    ModsInfo: string;
    ModsAdd: string;
    ModsRemove: string;
    ModsAddPromptTitle: string;
    ModsAddPromptText: string;
    ModsSaved: string;
  end;

function GetLanguageStrings(const LanguageCode: string): TLanguageStrings;
function GetGermanStrings: TLanguageStrings;
function GetEnglishStrings: TLanguageStrings;
function GetSortMenuCaption(Criteria: Integer; Direction: Integer; const LanguageCode: string): string;

implementation

uses
  ConquestSave;

function GetSortMenuCaption(Criteria: Integer; Direction: Integer; const LanguageCode: string): string;
var
  Lang: TLanguageStrings;
begin
  Lang := GetLanguageStrings(LanguageCode);

  // scName = 0, scStage = 1, scAverageVet = 2, scMaxVet = 3
  // sdAscending = 0, sdDescending = 1

  if (Criteria = 0) and (Direction = 0) then
    Result := Lang.SortByNameAsc
  else if (Criteria = 0) and (Direction = 1) then
    Result := Lang.SortByNameDesc
  else if (Criteria = 1) and (Direction = 0) then
    Result := Lang.SortByStageAsc
  else if (Criteria = 1) and (Direction = 1) then
    Result := Lang.SortByStageDesc
  else if (Criteria = 2) and (Direction = 0) then
    Result := Lang.SortByAvgVetAsc
  else if (Criteria = 2) and (Direction = 1) then
    Result := Lang.SortByAvgVetDesc
  else if (Criteria = 3) and (Direction = 0) then
    Result := Lang.SortByMaxVetAsc
  else if (Criteria = 3) and (Direction = 1) then
    Result := Lang.SortByMaxVetDesc
  else
    Result := '';
end;

function GetGermanStrings: TLanguageStrings;
begin
  Result.FormCaption := 'GOH Savegame Editor';
  Result.NoFile := '(kein File)';
  Result.SourceNoSelection := 'Quelle: (keine Auswahl)';
  Result.TargetNoSelection := 'Ziel: (keine Auswahl)';
  Result.LoadingData := 'Lade Daten...';
  Result.BtnLoadSave := 'Save laden'#8230;
  Result.BtnTransferDisabled := '(Transfer deaktiviert)';
  Result.BtnSwapUnits := 'Units tauschen '#8596;
  Result.BtnSaveAs := 'Speichern als'#8230;
  Result.BtnExportCsv := 'CSV exportieren'#8230;
  Result.BtnExpandAll := 'Alles ausklappen';
  Result.BtnCollapseAll := 'Alles einklappen';
  Result.ChkOnlyHumans := 'Nur Menschen verschieben';
  Result.TabGeneral := 'Allgemein';
  Result.TabInventory := 'Inventar';
  Result.ColItem := 'Item';
  Result.ColType := 'Typ';
  Result.ColCount := 'Anzahl';
  Result.ColPosition := 'Position';
  Result.ColNote := 'Anmerkung';
  Result.MenuOptions := 'Optionen';
  Result.MenuBackupOptions := 'Backup-Optionen...';
  Result.MenuDebugLevel := 'Debuglevel';
  Result.MenuLanguage := 'Sprache';
  Result.MenuTheme := 'Design';
  Result.ThemeLight := 'Hell';
  Result.ThemeDark := 'Dunkel';
  Result.BackupOptionsCaption := 'Backup-Optionen';
  Result.LblBackupFolder := 'Backup-Ordner:';
  Result.LblMaxBackups := 'Maximale Anzahl Backups:';
  Result.BtnBrowse := 'Durchsuchen...';
  Result.BtnOpenFolder := 'Ordner öffnen';
  Result.ChkUnlimited := 'Unbegrenzt (alle behalten)';
  Result.BackupInfo := 'Backups werden automatisch beim Überschreiben eines Saves erstellt. '+
    'Ältere Backups werden gelöscht, wenn die maximale Anzahl überschritten wird.';
  Result.BtnOK := 'OK';
  Result.BtnCancel := 'Abbrechen';
  Result.MsgInvalidNumber := 'Bitte geben Sie eine gültige Zahl größer als 0 ein.';
  Result.InfoNoUnitSelected := 'Keine Unit ausgewählt';
  Result.InfoEmptySlot := 'Leerer Slot';
  Result.InfoUnitInformation := '=== UNIT INFORMATIONEN ===';
  Result.InfoUnitId := 'Unit ID:';
  Result.InfoType := 'Typ:';
  Result.InfoUnitClass := 'Unit-Klasse:';
  Result.InfoName := 'Name:';
  Result.InfoPosition := 'Position:';
  Result.InfoVeterancy := 'Veteranenstufe:';
  Result.InfoScore := 'Score:';
  Result.InfoInfantryKills := 'Infantry Kills:';
  Result.InfoLastWeapon := 'Letzte Waffe:';
  Result.InfoLastGrenade := 'Letzte Granate:';
  Result.InfoFsmState := 'FSM-Status:';
  Result.InfoEquipped := 'Ausgerüstet';
  Result.StatusLoadingUnitData := 'Lade Unit-Daten...';
  Result.StatusLoadingSave := 'Lade Savegame...';
  Result.StatusSaveLoaded := 'Save geladen: %s';
  Result.StatusErrorLoading := 'Fehler beim Laden!';
  Result.StatusUnitsSwapped := 'Units getauscht.';
  Result.StatusSavedSuccessfully := '✓ Erfolgreich gespeichert: %s';
  Result.StatusErrorSaving := 'Fehler beim Speichern!';
  Result.StatusExportingCsv := 'Exportiere CSV-Datei...';
  Result.StatusCsvExported := 'CSV exportiert: %s';
  Result.StatusErrorCsvExport := 'Fehler beim CSV-Export!';
  Result.StatusSortingSquads := 'Sortiere Squads...';
  Result.StatusSquadsSorted := 'Squads sortiert nach %s';
  Result.StatusErrorSorting := 'Fehler beim Sortieren!';
  Result.MsgUnsavedChanges := 'Sie haben ungespeicherte Änderungen an den Squad-Zusammenstellungen. '+
    'Diese müssen vor der Sortierung gespeichert werden.'#13#13+
    'Möchten Sie die Änderungen jetzt speichern und dann sortieren?';
  Result.MsgUnsavedChangesTitle := 'Ungespeicherte Änderungen';
  Result.MsgErrorSorting := 'Fehler beim Sortieren: %s';
  Result.MsgErrorSortingTitle := 'Fehler';
  Result.MenuSort := '&Sortieren';
  Result.SortByNameAsc := 'Nach Name (A-Z)';
  Result.SortByNameDesc := 'Nach Name (Z-A)';
  Result.SortByStageAsc := 'Nach Gruppe (aufsteigend)';
  Result.SortByStageDesc := 'Nach Gruppe (absteigend)';
  Result.SortByAvgVetAsc := 'Nach durchschn. Veteranenstufe (aufsteigend)';
  Result.SortByAvgVetDesc := 'Nach durchschn. Veteranenstufe (absteigend)';
  Result.SortByMaxVetAsc := 'Nach max. Veteranenstufe (aufsteigend)';
  Result.SortByMaxVetDesc := 'Nach max. Veteranenstufe (absteigend)';
  Result.UnitEmpty := 'Unbesetzt';
  Result.UnitError := '(Fehler)';
  Result.CsvWriting := 'Schreibe CSV-Datei...';
  Result.StageNoGroup := ' [Keine Gruppe]';
  Result.GroupPrefix := 'Gruppe';
  Result.GroupSpecial := 'Spezial';
  Result.SortCriteriaName := 'Name';
  Result.SortCriteriaStage := 'Gruppe';
  Result.SortCriteriaAvgVet := 'Durchschn. Veteranenstufe';
  Result.SortCriteriaMaxVet := 'Max. Veteranenstufe';
  Result.SelectBackupFolder := 'Backup-Ordner wählen';
  Result.ErrorLoadingTitle := 'Fehler';
  Result.ErrorLoading := 'Fehler beim Laden: %s';
  Result.ErrorSwappingTitle := 'Fehler';
  Result.ErrorSwapping := 'Fehler beim Tauschen: %s';
  Result.ErrorSavingTitle := 'Fehler';
  Result.ErrorSaving := 'Fehler beim Speichern: %s';
  Result.ErrorCsvExportTitle := 'Fehler';
  Result.ErrorCsvExport := 'Fehler beim CSV-Export: %s';
  Result.MsgNoSaveLoadedTitle := 'Kein Save geladen';
  Result.MsgNoSaveLoaded := 'Bitte zuerst einen Save laden!';
  Result.MsgBackupFolderNotExist := 'Der Backup-Ordner existiert noch nicht. Möchten Sie ihn jetzt erstellen?';
  Result.MenuHelp := '?';
  Result.MenuHelpContent := 'Hilfe';
  Result.MenuAbout := 'Über...';
  Result.AboutCaption := 'Über';
  Result.AboutVersion := 'Version:';
  Result.AboutAuthor := 'Autor:';
  Result.AboutCoffee := '☕ Buy me a Coffee (freiwillig)';
  Result.AboutLicense := 'Lizenz: MIT - Hobby-Projekt';
  Result.AboutDevelopment := 'Entwicklung mit Unterstützung von Claude (Anthropic) - einem KI-Assistenten für Code und Design.';
  Result.BtnClose := 'Schließen';
  Result.HelpCaption := 'Hilfe';
  Result.HelpTitle := 'Hilfe';
  Result.HelpStatus := 'Dieses Tool befindet sich in aktiver Entwicklung. Fehler oder Inkompatibilitäten können auftreten. '+
    'Die Nutzung geschieht auf eigene Verantwortung.';
  Result.HelpIssues := 'Fehler, Verbesserungsvorschläge oder Fragen? Bitte erstelle ein Issue auf GitHub:';
  Result.HelpDisclaimer := 'GOH Savegame Editor ist ein inoffizielles Fan-Projekt und steht in keiner Verbindung zu '+
    'Digitalmindsoft/Barbedwire Studios. Alle Rechte an Gates of Hell: Ostfront liegen bei deren jeweiligen Rechteinhabern.';
  // Preset Feature
  Result.MenuPresets := 'Vorlagen';
  Result.MenuSavePreset := 'Vorlage speichern...';
  Result.MenuLoadPreset := 'Vorlage laden...';
  Result.PresetSaveCaption := 'Vorlage speichern';
  Result.PresetLoadCaption := 'Vorlage laden';
  Result.PresetNameLabel := 'Vorlagenname:';
  Result.PresetGroupLabel := 'Gruppe:';
  Result.PresetSaveInfo := '%d Squads werden gespeichert';
  Result.PresetGroupLine := '%s: %d Squads';
  Result.PresetAllGroups := 'Alle Gruppen (1–5, ohne Spezial)';
  Result.PresetMissingSquads := 'Vorlage "%s" geladen. %d Squads wurden nicht gefunden:';
  Result.PresetCreatedLabel := 'Erstellt:';
  Result.PresetGroupInfo := 'Gruppen: %s';
  Result.PresetSquadCountLabel := 'Insgesamt %d Squads';
  Result.PresetLoadButton := 'Laden';
  Result.PresetDeleteButton := 'Löschen';
  Result.PresetDeleteConfirm := 'Vorlage "%s" wirklich löschen?';
  Result.PresetExistingLabel := 'Vorhandene Vorlagen:';
  Result.PresetOverwriteConfirm := 'Die Vorlage "%s" existiert bereits. Soll sie überschrieben werden?';
  Result.PresetNameExists := 'Es gibt bereits eine Vorlage mit dem Namen "%s".';
  Result.PresetRenameButton := 'Umbenennen';
  Result.PresetRenamePrompt := 'Neuer Name für die Vorlage:';
  Result.PresetLoadError := 'Fehler beim Laden';
  Result.PresetSavedSuccess := 'Vorlage gespeichert: %s';
  Result.PresetLoadedSuccess := 'Vorlage geladen: %s';
  Result.PresetNoPresetsFound := 'Keine Vorlagen gefunden.';
  // Close warning
  Result.MsgCloseUnsaved := 'Es gibt ungespeicherte '#196'nderungen. Wirklich beenden?';
  Result.MsgCloseUnsavedTitle := 'Ungespeicherte '#196'nderungen';
  Result.ChkDontShowAgain := 'Diese Meldung nicht mehr anzeigen';
  Result.MenuWarnOnClose := 'Warnung bei ungespeicherten '#196'nderungen';
  // Mods editor
  Result.MenuEditMods := 'Aktive Mods bearbeiten...';
  Result.ModsCaption := 'Aktive Mods bearbeiten';
  Result.ModsInfo := 'Liste der aktiven Steam-Workshop-Mods. Format: mod_XXXXXXXX:0';
  Result.ModsAdd := 'Hinzuf'#252'gen...';
  Result.ModsRemove := 'Entfernen';
  Result.ModsAddPromptTitle := 'Mod hinzuf'#252'gen';
  Result.ModsAddPromptText := 'Steam Workshop ID (nur Zahlen, z.B. 3215727318):';
  Result.ModsSaved := 'Mod-Liste gespeichert.';
end;

function GetEnglishStrings: TLanguageStrings;
begin
  Result.FormCaption := 'GOH Savegame Editor';
  Result.NoFile := '(no file)';
  Result.SourceNoSelection := 'Source: (no selection)';
  Result.TargetNoSelection := 'Target: (no selection)';
  Result.LoadingData := 'Loading data...';
  Result.BtnLoadSave := 'Load save'#8230;
  Result.BtnTransferDisabled := '(Transfer disabled)';
  Result.BtnSwapUnits := 'Swap units '#8596;
  Result.BtnSaveAs := 'Save as'#8230;
  Result.BtnExportCsv := 'Export CSV'#8230;
  Result.BtnExpandAll := 'Expand all';
  Result.BtnCollapseAll := 'Collapse all';
  Result.ChkOnlyHumans := 'Move humans only';
  Result.TabGeneral := 'General';
  Result.TabInventory := 'Inventory';
  Result.ColItem := 'Item';
  Result.ColType := 'Type';
  Result.ColCount := 'Count';
  Result.ColPosition := 'Position';
  Result.ColNote := 'Note';
  Result.MenuOptions := 'Options';
  Result.MenuBackupOptions := 'Backup Options...';
  Result.MenuDebugLevel := 'Debug Level';
  Result.MenuLanguage := 'Language';
  Result.MenuTheme := 'Theme';
  Result.ThemeLight := 'Light';
  Result.ThemeDark := 'Dark';
  Result.BackupOptionsCaption := 'Backup Options';
  Result.LblBackupFolder := 'Backup folder:';
  Result.LblMaxBackups := 'Maximum backup count:';
  Result.BtnBrowse := 'Browse...';
  Result.BtnOpenFolder := 'Open folder';
  Result.ChkUnlimited := 'Unlimited (keep all)';
  Result.BackupInfo := 'Backups are automatically created when overwriting a save file. '+
    'Older backups will be deleted when the maximum count is exceeded.';
  Result.BtnOK := 'OK';
  Result.BtnCancel := 'Cancel';
  Result.MsgInvalidNumber := 'Please enter a valid number greater than 0.';
  Result.InfoNoUnitSelected := 'No unit selected';
  Result.InfoEmptySlot := 'Empty slot';
  Result.InfoUnitInformation := '=== UNIT INFORMATION ===';
  Result.InfoUnitId := 'Unit ID:';
  Result.InfoType := 'Type:';
  Result.InfoUnitClass := 'Unit Class:';
  Result.InfoName := 'Name:';
  Result.InfoPosition := 'Position:';
  Result.InfoVeterancy := 'Veterancy:';
  Result.InfoScore := 'Score:';
  Result.InfoInfantryKills := 'Infantry Kills:';
  Result.InfoLastWeapon := 'Last Weapon:';
  Result.InfoLastGrenade := 'Last Grenade:';
  Result.InfoFsmState := 'FSM State:';
  Result.InfoEquipped := 'Equipped';
  Result.StatusLoadingUnitData := 'Loading unit data...';
  Result.StatusLoadingSave := 'Loading savegame...';
  Result.StatusSaveLoaded := 'Save loaded: %s';
  Result.StatusErrorLoading := 'Error loading!';
  Result.StatusUnitsSwapped := 'Units swapped.';
  Result.StatusSavedSuccessfully := '✓ Successfully saved: %s';
  Result.StatusErrorSaving := 'Error saving!';
  Result.StatusExportingCsv := 'Exporting CSV file...';
  Result.StatusCsvExported := 'CSV exported: %s';
  Result.StatusErrorCsvExport := 'Error exporting CSV!';
  Result.StatusSortingSquads := 'Sorting squads...';
  Result.StatusSquadsSorted := 'Squads sorted by %s';
  Result.StatusErrorSorting := 'Error sorting!';
  Result.MsgUnsavedChanges := 'You have unsaved changes to the squad compositions. '+
    'These must be saved before sorting.'#13#13+
    'Do you want to save the changes now and then sort?';
  Result.MsgUnsavedChangesTitle := 'Unsaved Changes';
  Result.MsgErrorSorting := 'Error sorting: %s';
  Result.MsgErrorSortingTitle := 'Error';
  Result.MenuSort := '&Sort';
  Result.SortByNameAsc := 'By Name (A-Z)';
  Result.SortByNameDesc := 'By Name (Z-A)';
  Result.SortByStageAsc := 'By Group (ascending)';
  Result.SortByStageDesc := 'By Group (descending)';
  Result.SortByAvgVetAsc := 'By Avg. Veterancy (ascending)';
  Result.SortByAvgVetDesc := 'By Avg. Veterancy (descending)';
  Result.SortByMaxVetAsc := 'By Max. Veterancy (ascending)';
  Result.SortByMaxVetDesc := 'By Max. Veterancy (descending)';
  Result.UnitEmpty := 'Empty';
  Result.UnitError := '(Error)';
  Result.CsvWriting := 'Writing CSV file...';
  Result.StageNoGroup := ' [No Group]';
  Result.GroupPrefix := 'Group';
  Result.GroupSpecial := 'Special';
  Result.SortCriteriaName := 'Name';
  Result.SortCriteriaStage := 'Group';
  Result.SortCriteriaAvgVet := 'Avg. Veterancy';
  Result.SortCriteriaMaxVet := 'Max. Veterancy';
  Result.SelectBackupFolder := 'Select Backup Folder';
  Result.ErrorLoadingTitle := 'Error';
  Result.ErrorLoading := 'Error loading: %s';
  Result.ErrorSwappingTitle := 'Error';
  Result.ErrorSwapping := 'Error swapping: %s';
  Result.ErrorSavingTitle := 'Error';
  Result.ErrorSaving := 'Error saving: %s';
  Result.ErrorCsvExportTitle := 'Error';
  Result.ErrorCsvExport := 'Error exporting CSV: %s';
  Result.MsgNoSaveLoadedTitle := 'No Save Loaded';
  Result.MsgNoSaveLoaded := 'Please load a save first!';
  Result.MsgBackupFolderNotExist := 'The backup folder does not exist yet. Would you like to create it now?';
  Result.MenuHelp := '?';
  Result.MenuHelpContent := 'Help';
  Result.MenuAbout := 'About...';
  Result.AboutCaption := 'About';
  Result.AboutVersion := 'Version:';
  Result.AboutAuthor := 'Author:';
  Result.AboutCoffee := '☕ Buy me a Coffee (optional)';
  Result.AboutLicense := 'License: MIT - Hobby Project';
  Result.AboutDevelopment := 'Developed with support from Claude (Anthropic) - an AI assistant for code and design.';
  Result.BtnClose := 'Close';
  Result.HelpCaption := 'Help';
  Result.HelpTitle := 'Help';
  Result.HelpStatus := 'This tool is in active development. Errors or incompatibilities may occur. '+
    'Use at your own risk.';
  Result.HelpIssues := 'Bugs, suggestions or questions? Please create an issue on GitHub:';
  Result.HelpDisclaimer := 'GOH Savegame Editor is an unofficial fan project and is not affiliated with '+
    'Digitalmindsoft/Barbedwire Studios. All rights to Gates of Hell: Ostfront belong to their respective owners.';
  // Preset Feature
  Result.MenuPresets := 'Presets';
  Result.MenuSavePreset := 'Save preset...';
  Result.MenuLoadPreset := 'Load preset...';
  Result.PresetSaveCaption := 'Save Preset';
  Result.PresetLoadCaption := 'Load Preset';
  Result.PresetNameLabel := 'Preset name:';
  Result.PresetGroupLabel := 'Group:';
  Result.PresetSaveInfo := '%d squads will be saved';
  Result.PresetGroupLine := '%s: %d squads';
  Result.PresetAllGroups := 'All groups (1–5, excluding special)';
  Result.PresetMissingSquads := 'Preset "%s" loaded. %d squads were not found:';
  Result.PresetCreatedLabel := 'Created:';
  Result.PresetGroupInfo := 'Groups: %s';
  Result.PresetSquadCountLabel := '%d squads in total';
  Result.PresetLoadButton := 'Load';
  Result.PresetDeleteButton := 'Delete';
  Result.PresetDeleteConfirm := 'Really delete preset "%s"?';
  Result.PresetExistingLabel := 'Existing presets:';
  Result.PresetOverwriteConfirm := 'The preset "%s" already exists. Do you want to overwrite it?';
  Result.PresetNameExists := 'A preset named "%s" already exists.';
  Result.PresetRenameButton := 'Rename';
  Result.PresetRenamePrompt := 'New name for the preset:';
  Result.PresetLoadError := 'Error loading';
  Result.PresetSavedSuccess := 'Preset saved: %s';
  Result.PresetLoadedSuccess := 'Preset loaded: %s';
  Result.PresetNoPresetsFound := 'No presets found.';
  // Close warning
  Result.MsgCloseUnsaved := 'There are unsaved changes. Really quit?';
  Result.MsgCloseUnsavedTitle := 'Unsaved Changes';
  Result.ChkDontShowAgain := 'Don''t show this message again';
  Result.MenuWarnOnClose := 'Warn on unsaved changes when closing';
  // Mods editor
  Result.MenuEditMods := 'Edit Active Mods...';
  Result.ModsCaption := 'Edit Active Mods';
  Result.ModsInfo := 'List of active Steam Workshop mods. Format: mod_XXXXXXXX:0';
  Result.ModsAdd := 'Add...';
  Result.ModsRemove := 'Remove';
  Result.ModsAddPromptTitle := 'Add Mod';
  Result.ModsAddPromptText := 'Steam Workshop ID (numbers only, e.g. 3215727318):';
  Result.ModsSaved := 'Mod list saved.';
end;

function GetLanguageStrings(const LanguageCode: string): TLanguageStrings;
begin
  if SameText(LanguageCode, 'en') then
    Result := GetEnglishStrings
  else
    Result := GetGermanStrings; // Default
end;

end.
