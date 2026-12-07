const
  constKindPcb = 'PCB';
  epPredictOutputFileNames = 'epPredictOutputFileNames';
  epConfigure = 'epConfigure';
  epGenerate = 'epGenerate';
  epRunGUI = 'epRunGUI';

  SCannotCreateDir = 'Unable to create the folder ''%s''';
  DegToRadFactor = 0.0174532925199433; // Pi / 180

var
  CurrWorkSpace: IWorkSpace; // An Interface handle to the current workspace
  CurrProject: IProject; // An Interface handle to the current Project
  ProjectVariant: IProjectVariant; // An Interface handle to the current Variant
  FlattenedDoc: IDocument; // An Interface handle to the "flattened" document
  CurrComponent: IComponent; // An Interface handle to the current Component
  TargetFileName: String;
  // System parameter supplied by OutJob : desired output file name, if any
  TargetFolder: String;
  // System parameter supplied by OutJob : desired output folder
  TargetPrefix: String;
  // System parameter supplied by OutJob : desired output file name prefix, if any
  LayerFilterIndex: Integer;
  FormatIndex: Integer;
  FieldSeparatorIndex: Integer;
  DarkMode: Boolean;
  AddNets: Boolean;
  AddTracks: Boolean;
  Highlighting1Pin: Boolean;
  FabLayer: Boolean;
  Title: String;
  Company: String;
  Revision: String;
  ValueParameterName: String;
  ColumnsParametersNames: TStringList;
  GroupParametersNames: TStringList;
  Nets: TStringList;
  EntryPoint: String;
  BaseFullDir: String;
  OpenOutput: Boolean; // Open the generated file when done
  DNPCount: Integer; // Number of not fitted (DNP) components found
  OutlineEdges: String; // Board outline and cutouts as ibom edges (JSON)
  OutlinePoints: String; // Points of the contour being parsed (JSON)
  OutlineEdgeCount: Integer;
  NotFittedDes: TStringList; // Physical designators of not fitted variations
  NotFittedIds: TStringList; // Unique IDs of not fitted variations
  NotFittedHit: TStringList; // '1' when the variation was found on the PCB
  NotFittedError: String; // Set when the variation list could not be read
  DebugLines: TStringList; // PCB components, for the debug file

procedure SetupProjectVariant(Dummy: Integer); forward;
function UnmatchedNotFittedCount(Dummy: Integer): Integer; forward;
procedure WriteDebugFile(Filename: String); forward;
function GetBoard(Dummy: Integer): IPCB_Board; forward;
function GenerateNativeConfig(Dummy: Integer): String; forward;
function GenerateAltiumConfig(Dummy: Integer): String; forward;
procedure PopulateChoiceFields(Dummy: Integer); forward;
procedure PopulateStaticFields(Dummy: Integer); forward;
procedure PopulateDynamicFields(Board: IPCB_Board); forward;
procedure InitializeProject(Dummy: Integer); forward;
function GetSelectedFields(Dummy: Integer): TStringList; forward;
function GetSelectedGroupParameters(Dummy: Integer): TStringList; forward;
function GetState_FromParameters(Dummy: Integer): String; forward;

{ ..................................................................................................................... }
{ .                                              Global Variable Mapping                                              . }
{ ..................................................................................................................... }

function GetSeparator(Dummy: Integer): String;
var
  Separator: TString;
begin
  case FieldSeparatorIndex of
    0:
      Separator := ',';
    1:
      Separator := ';';
    2:
      Separator := ' ';
    3:
      Separator := #9;
    // else
  end;

  Result := Separator;
end;

{ ..................................................................................................................... }
{ .                                            Path and Filename Handling                                             . }
{ ..................................................................................................................... }

Function GetOutputFileNameWithExtension(Ext: String): String;
Begin
  If TargetFolder = '' Then
    TargetFolder := CurrProject.DM_GetOutputPath;
  If TargetFileName = '' Then
    TargetFileName := CurrProject.DM_ProjectFileName;
  Result := AddSlash(TargetFolder) + TargetPrefix +
    ChangeFileExt(TargetFileName, Ext);
  // CurrString := StringReplace( CurrString, '<DATE>',    DateStr,    MkSet( rfReplaceAll, rfIgnoreCase ) );
end;

function GetWDFileName(FF: String): String;
begin
  Result := FF;
  if not IsPathRelative(FF) then
    Exit;

  Result := BaseFullDir + '\' + FF;
end;

{
  SetStatus shows what the script is doing in the dialog, so the user knows
  it is busy. Only when run from the GUI.
}
procedure SetStatus(Text: String);
begin
  if EntryPoint <> epRunGUI then
    Exit;
  try
    OpenOutputChk.Visible := False;
    StatusLbl.Visible := True;
    StatusLbl.Caption := Text;
    StatusLbl.Update;
    MainFrm.Update;
  except
    EntryPoint := EntryPoint;
  end;
end;

procedure SetBusyCursor(Busy: Boolean);
begin
  try
    if Busy then
      Screen.Cursor := crHourGlass
    else
      Screen.Cursor := crDefault;
  except
    Busy := Busy;
  end;
end;

{
  ReportOutputFile tells the user where the output was saved. Only when the
  script is run from the GUI; OutJob shows its own result.
}
procedure ReportOutputFile(Filename: String);
var
  VariantText: String;
  DebugText: String;
begin
  if OpenOutput then
  begin
    try
      // Opens the file with its default program (the browser for .html)
      RunApplication('explorer.exe "' + ExpandFileName(Filename) + '"');
    except
      ShowMessage('Could not open ' + ExpandFileName(Filename));
    end;
  end;

  if EntryPoint = epRunGUI then
  begin
    if ProjectVariant = nil then
      VariantText := 'none (no variant selected in the Projects panel)'
    else
      VariantText := ProjectVariant.DM_Description;
    DebugText := '';
    if (NotFittedIds <> nil) and ((UnmatchedNotFittedCount(0) > 0) or
      (NotFittedError <> '')) then
    begin
      WriteDebugFile(ChangeFileExt(ExpandFileName(Filename),
        '.altibom-debug.txt'));
      DebugText := #13#10 + #13#10 + IntToStr(UnmatchedNotFittedCount(0)) +
        ' not fitted variant entries were not found on the PCB. Details in:' +
        #13#10 + ChangeFileExt(ExpandFileName(Filename), '.altibom-debug.txt');
      if NotFittedError <> '' then
        DebugText := DebugText + #13#10 + NotFittedError;
    end;
    if NotFittedIds <> nil then
      VariantText := VariantText + #13#10 + 'Not fitted entries in variant: ' +
        IntToStr(NotFittedIds.Count);
    ShowMessage('AltiBOM output saved to:' + #13#10 +
      ExpandFileName(Filename) + #13#10 + #13#10 +
      'Variant: ' + VariantText + #13#10 +
      'Not fitted (DNP) components found on the PCB: ' + IntToStr(DNPCount) +
      DebugText);
  end;
end;

// TODO: Crash in Release Manager
procedure MyAbort(Value: string);
begin
  // Empty
end;

{ ***************************************************************************
  * function FindProjectPcbDocFile()
  *  Find the PcbDoc file associated with this project.
  *  Panic if we find any number not equal to 1 (eg 0 or 2).
  *
  *  Returns full path to this project's PcbDoc file in var parm pcbDocPath.
  *  Returns:  0 on success, 1 if not successful.
  *************************************************************************** }
function FindProjectPcbDocFile(Project: IProject;
  flagRequirePcbDocFile: Boolean; var pcbDocPath: TDynamicString;): Integer;
var
  Document: IDocument;
  k: Integer;
  numPcbDocs: Integer;

begin
  // NOTE: This code should return the path to the primary PCB document
  Document := Project.DM_PrimaryImplementationDocument;
  If (Document <> Nil) and (Document.DM_DocumentKind = constKindPcb) Then
  begin
    pcbDocPath := Document.DM_FullPath;
    Exit;
  end;

  // NOTE: This code is a legacy fallback

  { For now, assume/hope/pray that we will succeed. }
  Result := 0;

  { Flag that we haven't yet found the PcbDoc file. }
  pcbDocPath := '';

  { Init number of PcbDoc files found to be 0. }
  numPcbDocs := 0;

  { *** Find name of this project's .PcbDoc file. *** }
  { Loop over all logical documents in the project.... }
  for k := 0 to Project.DM_LogicalDocumentCount - 1 do
  begin
    Document := Project.DM_LogicalDocuments(k);

    { See if this document is a PcbDoc file. }
    if (Document.DM_DocumentKind = constKindPcb) then
    begin

      { Increment number of PcbDoc files that we've found. }
      numPcbDocs := numPcbDocs + 1;

      { Record name of this PcbDoc file to return to caller. }
      pcbDocPath := Document.DM_FullPath;
      // ShowMessage('Found PCB document with full path ' + pcbDocPath);
    end;

  end; { endfor loop over all logical documents in project }

  { Make sure there is at least one PcbDoc file. }
  if (numPcbDocs < 1) then
  begin

    { See if the user has requested operations that require a PcbDoc file. }
    if (flagRequirePcbDocFile) then
    begin
      MyAbort('Found ' + IntToStr(numPcbDocs) +
        ' PcbDoc files in your project.  This number should have been exactly 1!');
    end

    { Else just issue a warning. }
    else
    begin
      { Issue warning modal dialog box with specified warning message,
        no reply after clicking Ok, and specified reply after clicking Cancel. }
      IssueWarningWithOkOrCancel
        ('Unable to find a PcbDoc file within this project.' + constLineBreak +
        'However, since you have not requested operations that require a PcbDoc file, I will proceed to generate other OutJob outputs if you click OK.',
        '', 'Aborting script at user request due to missing PcbDoc file ' +
        constPcbVersionParm + '.');
    end; { endelse }

  end; { endif }

  { Make sure there is no more than 1 PcbDoc file. }
  if (numPcbDocs > 1) then
  begin
    MyAbort('Found ' + IntToStr(numPcbDocs) +
      ' PcbDoc files in your project.  This script currently only supports having 1 PcbDoc file per project!');
  end;

  // ShowMessage('About to leave FindProjectPcbDocFile(), pcbDocPath is ' + pcbDocPath);

end; { end FindProjectPcbDocFile() }

{ ..................................................................................................................... }
{ .                                               Workspace Interaction                                               . }
{ ..................................................................................................................... }

Function GetBoard(Dummy: Integer): IPCB_Board;
Var
  Board: IPCB_Board; // document board object
  Document: IServerDocument;
  pcbDocPath: TString;
  flagRequirePcbDocFile: Boolean;
Begin
  // Make sure the current Workspace opens or else quit this script
  CurrWorkSpace := GetWorkSpace;
  If (CurrWorkSpace = Nil) Then
    Exit;

  // Make sure the currently focussed Project in this Workspace opens or else
  // quit this script
  CurrProject := CurrWorkSpace.DM_FocusedProject;
  If CurrProject = Nil Then
    Exit;

  flagRequirePcbDocFile := True;

  FindProjectPcbDocFile(CurrProject, flagRequirePcbDocFile, pcbDocPath);

  // TODO: Close
  Document := Client.OpenDocument('pcb', pcbDocPath);
  Board := PCBServer.GetPCBBoardByPath(pcbDocPath);

  If Not Assigned(Board) Then // check of active document
  Begin
    ShowMessage('The Current Document is not a PCB Document.');
    Exit;
  end;

  Result := Board;
end;

{ ..................................................................................................................... }
{ .                                              JSON String Conversions                                              . }
{ ..................................................................................................................... }

function JSONFloatToStr(v: Single): String;
begin
  Result := StringReplace(FloatToStr(v), ',', '.',
    MkSet(rfReplaceAll, rfIgnoreCase));
end;

function JSONBoolToStr(v: Boolean): String;
begin
  if v then
    Result := 'true'
  else
    Result := 'false';
end;

function JSONStrToStr(v: String): String;
var
  i: Integer;
begin
  Result := '"';
  for i := 1 to Length(v) do
  begin
    case v[i] of
      '"':
        Result := Result + '\"';
      '\':
        Result := Result + '\\';
      #$08:
        Result := Result + '\b';
      #$09:
        Result := Result + '\t';
      #$0a:
        Result := Result + '\n';
      #$0b:
        Result := Result + '\v';
      #$0c:
        Result := Result + '\f';
      #$0d:
        Result := Result + '\r';
      #$00 .. #$07, #$0e .. #$1f, #$7e .. #$7f:
        begin
          Result := Result + '\u' + IntToHex(Ord(v[i]), 4);
        end;
    else
      Result := Result + '\u' + IntToHex(Ord(v[i]), 4);
    end;
  end;
  Result := Result + '"';
end;

function _String_(v: String): String;
var
  i: Integer;
begin
  Result := '';
  for i := 1 to Length(v) do
  begin
    case v[i] of
      '.', '-', '_':
        Result := Result + v[i];
      '0' .. '9':
        Result := Result + v[i];
      'A' .. 'W':
        Result := Result + v[i];
    else
      Result := Result + '';
    end;
  end;
end;

function GetCompFromComp(pcbc: IPCB_Component): IComponent;
begin
  // Make sure the current Workspace opens or else quit this script
  CurrWorkSpace := GetWorkSpace;
  If (CurrWorkSpace = Nil) Then
    Exit;

  // Make sure the currently focussed Project in this Workspace opens or else
  // quit this script
  CurrProject := CurrWorkSpace.DM_FocusedProject;
  If CurrProject = Nil Then
    Exit;

  Result := nil;
end;

function GetFlatDoc(Dummy: Integer): IDocument;
Begin
  Result := CurrProject.DM_DocumentFlattened;

  If (Result = Nil) Then
  Begin
    // First try compiling the project
    AddStringParameter('Action', 'Compile');
    AddStringParameter('ObjectKind', 'Project');
    RunProcess('WorkspaceManager:Compile');

    // Try Again to open the flattened document
    Result := CurrProject.DM_DocumentFlattened;
  end;
end;

procedure ListAllFields(Dummy: Integer);
Var
  CompIndex: Integer; // An Index for pullin out components
  PhysCompCount: Integer; // A count of the number of components in document
  PhysComponent: IComponent; // An Interface handle to the current Component
  PhysCompIndex: Integer; // An index for pulling out Physical Parts
  CurrPart: IPart; // An Interface handle to the current Part of a Component
  CurrSortStr: String; // A String to hold the sorting field
  CurrPhysDesStr: String; // A String to hold the current Physical Designator
  CurrFootprintStr: String; // A String to hold the current Footprint
  CurrDescrStr: String; // A String to hold the current Description
  CurrLibRefStr: String; // A String to hold the current Library Reference
  CurrStuffedStr: String;

  // Flag for processing the rest of the designator characters
  SortIndex: Integer; // Temporary Index for chars in the Designator
  CompCount: Integer; // The Number of Components Flattened Document
  CompListIndex: Integer; // An index for strings in CompList
  i: Integer;
  _n: IParameter;
  _nn: string;
  _vv: string;
  _ss: TStringList;
  _pp: TStringList;
  ParmIndex: Integer;
  ParmCount: Integer; // The Number of Parameters in Component
  CurrParm: IParameter; // An interface handle to a Parameter
  iii: Integer;
  Line: String;
  ComponentVariation: IComponentVariation;

Begin
  FlattenedDoc := GetFlatDoc(0);

  CompCount := FlattenedDoc.DM_ComponentCount;

  _pp := TStringList.Create;
  _pp.Sorted := True;
  _pp.Duplicates := dupIgnore;
  For CompIndex := 0 To CompCount - 1 Do
  Begin
    CurrComponent := FlattenedDoc.DM_Components[CompIndex];
    ParmCount := CurrComponent.DM_ParameterCount;
    For ParmIndex := 0 To ParmCount - 1 Do
    Begin
      CurrParm := CurrComponent.DM_Parameters(ParmIndex);
      _pp.Add(CurrParm.DM_Name);
    end;
  end;
  _pp.Free;
end;

function GetCompFromCompEx(pcbc: IPCB_Component): IComponent;
Var
  CompIndex: Integer; // An Index for pullin out components
  PhysCompCount: Integer; // A count of the number of components in document
  PhysComponent: IComponent; // An Interface handle to the current Component
  PhysCompIndex: Integer; // An index for pulling out Physical Parts
  CurrPart: IPart; // An Interface handle to the current Part of a Component
  CurrSortStr: String; // A String to hold the sorting field
  CurrPhysDesStr: String; // A String to hold the current Physical Designator
  CurrFootprintStr: String; // A String to hold the current Footprint
  CurrDescrStr: String; // A String to hold the current Description
  CurrLibRefStr: String; // A String to hold the current Library Reference
  CurrStuffedStr: String;

  // Flag for processing the rest of the designator characters
  SortIndex: Integer; // Temporary Index for chars in the Designator
  CompCount: Integer; // The Number of Components Flattened Document
  CompListIndex: Integer; // An index for strings in CompList
  i: Integer;
  _n: IParameter;
  _nn: string;
  _vv: string;
  _ss: TStringList;
  _pp: TStringList;
  ParmIndex: Integer;
  ParmCount: Integer; // The Number of Parameters in Component
  CurrParm: IParameter; // An interface handle to a Parameter
  iii: Integer;
  Line: String;
  ComponentVariation: IComponentVariation;

Begin
  FlattenedDoc := GetFlatDoc(0);

  CompCount := FlattenedDoc.DM_ComponentCount;

  // Component.SourceUniqueId, Component.SourceDesignator

  For CompIndex := 0 To CompCount - 1 Do
  Begin
    CurrComponent := FlattenedDoc.DM_Components[CompIndex];
    if CurrComponent.DM_UniqueId = pcbc.SourceUniqueId then
    begin
      Result := CurrComponent;
      Exit;
    end;
  end;
end;

{ ..................................................................................................................... }
{ .                                            Generation Helper Functions                                            . }
{ ..................................................................................................................... }

{
  ComponentIsFittedInCurrentVariant cross-checks the ComponentId and Designator
  against the current project variant (an @ in the ComponentId indicates that
  the component is part of a variant). Only components that are part of the
  current variation (and don't have a DNP directive) are included in the
  output.
}
{
  FindComponentVariation looks the component up in the variant, first by its
  (logical) source designator, then by its physical designator on the PCB.
}
Function FindComponentVariation(_ProjectVariant: IProjectVariant;
  Designator, PhysicalDesignator: TString): IComponentVariation;
begin
  Result := nil;
  if _ProjectVariant = nil then
    Exit;
  Result := _ProjectVariant.DM_FindComponentVariationByDesignator(Designator);
  if (Result = nil) and (PhysicalDesignator <> '') and
    (PhysicalDesignator <> Designator) then
    Result := _ProjectVariant.DM_FindComponentVariationByDesignator
      (PhysicalDesignator);
end;

Function ComponentIsFittedInCurrentVariant(ComponentId, Designator,
  PhysicalDesignator: TString; _ProjectVariant: IProjectVariant): Boolean;
var
  // Designator: IPart;
  ComponentVariation: IComponentVariation;
begin
  // [!!!] UGLY
  // Designator := ComponentId.DM_SubParts[0];
  if _ProjectVariant = nil then
  begin
    if pos('@', ComponentId) <> 0 then
    begin
      // Exclude components that are part of a variant but we're not inside a variant
      Result := False;
    end
    else
    begin
      // Component is not part of a variant, and we're not inside a variant
      Result := True;
    end;
  end;

  if _ProjectVariant <> nil then
  begin
    ComponentVariation := FindComponentVariation(_ProjectVariant, Designator,
      PhysicalDesignator);
    if ComponentVariation <> nil then
    begin
      if ComponentId <> ComponentVariation.DM_UniqueId + '@' + _ProjectVariant.DM_Description
      then
      begin
        // Exclude component that is part of another variant
        Result := False;
      end
      else
      begin
        // Include component that is part of the current variant
        Result := True;
      end;
      // [!!!] Never
      if ComponentVariation.DM_VariationKind = eVariation_NotFitted then
      begin
        // In any case, exclude components that are not fitted
        Result := False;
      end;
    end
    else
    begin
      if pos('@', ComponentId) <> 0 then
      begin
        // Component has a variant-specific ID, but there is no variation defined for it.
        // Possibly belongs to a different variant --> exclude it.
        Result := False;
      end
      else
      begin
        // Component has no variant-specific ID, and no variation is defined --> include it.
        Result := True;
      end;
    end;
  end;
end;

{
  ComponentIsNotFittedInCurrentVariant returns True for components that the
  current project variant marks as "Not Fitted" (DNP). Such components are
  still exported to the HTML/JS output, flagged as DNP, so that they can be
  listed in a separate "not mounted" group of the BOM.
  Components that belong to another variant are never reported here.
}
{
  CollectNotFitted reads every "Not Fitted" variation of the variant. This
  catches parts set to not fitted on a compiled sheet (sheet symbol instance),
  where the variation is stored by unique ID path rather than designator.
}
procedure CollectNotFitted(_ProjectVariant: IProjectVariant);
var
  i: Integer;
  Variation: IComponentVariation;
begin
  NotFittedDes := TStringList.Create;
  NotFittedIds := TStringList.Create;
  NotFittedHit := TStringList.Create;
  NotFittedError := '';
  if _ProjectVariant = nil then
    Exit;
  try
    for i := 0 to _ProjectVariant.DM_VariationCount - 1 do
    begin
      Variation := _ProjectVariant.DM_Variations(i);
      if Variation.DM_VariationKind = eVariation_NotFitted then
      begin
        NotFittedDes.Add(Variation.DM_PhysicalDesignator);
        NotFittedIds.Add(Variation.DM_UniqueId);
        NotFittedHit.Add('0');
      end;
    end;
  except
    NotFittedError := 'Could not read the variant''s variation list';
  end;
end;

function NormalizeUniqueId(Id: String): String;
begin
  Result := Id;
  if pos('@', Result) > 0 then
    Result := Copy(Result, 1, pos('@', Result) - 1);
  Result := UpperCase(Trim(Result));
  if (Result <> '') and (Result[1] <> '\') then
    Result := '\' + Result;
end;

function EndsWithText(Text, Suffix: String): Boolean;
begin
  Result := (Length(Suffix) > 0) and (Length(Text) >= Length(Suffix)) and
    (Copy(Text, Length(Text) - Length(Suffix) + 1, Length(Suffix)) = Suffix);
end;

{
  UniqueIdsMatch compares two unique ID paths, e.g. '\SHEETSYM\COMPID' and
  '\COMPID'. They match when equal, or when one is the tail of the other.
}
function UniqueIdsMatch(A, B: String): Boolean;
begin
  A := NormalizeUniqueId(A);
  B := NormalizeUniqueId(B);
  Result := False;
  if (A = '') or (B = '') then
    Exit;
  Result := (A = B) or EndsWithText(A, B) or EndsWithText(B, A);
end;

function ComponentIsInNotFittedList(ComponentId, PhysicalDesignator: TString;
  _ProjectVariant: IProjectVariant): Boolean;
var
  i: Integer;
begin
  Result := False;
  if (_ProjectVariant = nil) or (NotFittedIds = nil) then
    Exit;

  // Alternate parts of another variant are never ours
  if (pos('@', ComponentId) <> 0) and
    not EndsWithText(ComponentId, '@' + _ProjectVariant.DM_Description) then
    Exit;

  for i := 0 to NotFittedIds.Count - 1 do
  begin
    if UniqueIdsMatch(ComponentId, NotFittedIds[i]) or
      ((PhysicalDesignator <> '') and
      (CompareText(PhysicalDesignator, NotFittedDes[i]) = 0)) then
    begin
      NotFittedHit.Strings[i] := '1';
      Result := True;
    end;
  end;
end;

{
  WriteDebugFile is written when some not fitted variations were not found
  on the PCB, so the cause can be tracked down.
}
procedure WriteDebugFile(Filename: String);
var
  sl: TStringList;
  i: Integer;
begin
  sl := TStringList.Create;
  sl.Add('AltiBOM debug - not fitted parts that were not found on the PCB');
  if ProjectVariant <> nil then
    sl.Add('Variant: ' + ProjectVariant.DM_Description);
  if NotFittedError <> '' then
    sl.Add('Error: ' + NotFittedError);
  sl.Add('');
  sl.Add('Variant entries (Not Fitted): designator | unique id | found');
  for i := 0 to NotFittedIds.Count - 1 do
    sl.Add(NotFittedDes[i] + ' | ' + NotFittedIds[i] + ' | ' + NotFittedHit[i]);
  sl.Add('');
  sl.Add('PCB components: name | source designator | source unique id | dnp');
  for i := 0 to DebugLines.Count - 1 do
    sl.Add(DebugLines[i]);
  sl.SaveToFile(Filename);
  sl.Free;
end;

function UnmatchedNotFittedCount(Dummy: Integer): Integer;
var
  i: Integer;
begin
  Result := 0;
  if NotFittedHit = nil then
    Exit;
  for i := 0 to NotFittedHit.Count - 1 do
    if NotFittedHit[i] <> '1' then
      Inc(Result);
end;

Function ComponentIsNotFittedInCurrentVariant(ComponentId, Designator,
  PhysicalDesignator: TString; _ProjectVariant: IProjectVariant): Boolean;
var
  ComponentVariation: IComponentVariation;
begin
  Result := False;
  if _ProjectVariant = nil then
    Exit;

  ComponentVariation := FindComponentVariation(_ProjectVariant, Designator,
    PhysicalDesignator);
  if ComponentVariation = nil then
    Exit;

  if ComponentVariation.DM_VariationKind <> eVariation_NotFitted then
    Exit;

  // Skip components that are part of another variant
  if (pos('@', ComponentId) <> 0) and
    (ComponentId <> ComponentVariation.DM_UniqueId + '@' +
    _ProjectVariant.DM_Description) then
    Exit;

  Result := True;
end;

function GetComponentParameters(comp: IPCB_Component): TStringList;
var
  stateText: string;
  str1: string;
  paramsComponent: TStringList;
  pcb_primitiveparametersIntf: IPCB_PrimitiveParameters;
  argIndex: Integer;
  parameterByIndex: IPCB_Parameter;
  name, Value: String;
begin
  stateText := comp.GetState_Name().GetState_Text();
  str1 := comp.GetState_SourceCompDesignItemID();
  paramsComponent := TStringList.Create;
  paramsComponent.Add('[DesignItemID]' + '=' + str1);
  paramsComponent.Add('[Footprint]' + '=' + comp.GetState_Pattern());
  paramsComponent.Add('[Comment]' + '=' + comp.GetState_Comment()
    .GetState_ConvertedString());
  paramsComponent.Add('[Description]' + '=' +
    comp.GetState_SourceDescription());

  begin
    pcb_primitiveparametersIntf := comp;
    for argIndex := 0 to pcb_primitiveparametersIntf.Count() - 1 do
    begin
      parameterByIndex := pcb_primitiveparametersIntf.GetParameterByIndex
        (argIndex);
      name := parameterByIndex.GetName();
      Value := parameterByIndex.GetValue();
      paramsComponent.Add(name + '=' + Value);
    end;
  end;
  Result := paramsComponent;
end;

{ ..................................................................................................................... }
{ .                                            Geometry Helper Functions                                              . }
{ ..................................................................................................................... }

function NormalizeAngle(Angle: Single): Single;
begin
  Result := Angle - 360 * Trunc(Angle / 360);
  if Result < 0 then
    Result := Result + 360;
end;

{ ..................................................................................................................... }
{ .                                              Generic JSON Generation                                              . }
{ ..................................................................................................................... }

function ParseArcGeneric(Board: IPCB_Board; Prim: TObject): String;
const
  Epsilon = 0.001;
var
  PnPout: TStringList;
  EdgeWidth, EdgeX1, EdgeY1, EdgeX2, EdgeY2, EdgeRadius: String;
  EdgeType: String;
begin
  PnPout := TStringList.Create;

  if (Abs(NormalizeAngle(-Prim.EndAngle) - NormalizeAngle(-Prim.StartAngle)) <
    Epsilon) then
  begin
    EdgeWidth := JSONFloatToStr(CoordToMMs(Prim.LineWidth));
    EdgeX1 := JSONFloatToStr(CoordToMMs(Prim.XCenter - Board.XOrigin));
    EdgeY1 := JSONFloatToStr(-CoordToMMs(Prim.YCenter - Board.YOrigin));
    EdgeRadius := JSONFloatToStr(CoordToMMs(Prim.Radius));

    EdgeType := 'circle';

    PnPout.Add('{');
    PnPout.Add('"type":' + JSONStrToStr(EdgeType) + ',');
    PnPout.Add('"start":' + '[' + EdgeX1 + ', ' + EdgeY1 + ']' + ',');
    PnPout.Add('"radius":' + EdgeRadius + ',');
    // filled
    PnPout.Add('"width":' + EdgeWidth);
    PnPout.Add('}');
  end
  else
  begin
    EdgeWidth := JSONFloatToStr(CoordToMMs(Prim.LineWidth));
    EdgeX1 := JSONFloatToStr(CoordToMMs(Prim.XCenter - Board.XOrigin));
    EdgeY1 := JSONFloatToStr(-CoordToMMs(Prim.YCenter - Board.YOrigin));
    EdgeX2 := JSONFloatToStr(-Prim.EndAngle);
    EdgeY2 := JSONFloatToStr(-Prim.StartAngle);
    EdgeRadius := JSONFloatToStr(CoordToMMs(Prim.Radius));

    EdgeType := 'arc';

    PnPout.Add('{');
    PnPout.Add('"type":' + JSONStrToStr(EdgeType) + ',');
    PnPout.Add('"width":' + EdgeWidth + ',');
    PnPout.Add('"start":' + '[' + EdgeX1 + ', ' + EdgeY1 + ']' + ',');
    PnPout.Add('"radius":' + EdgeRadius + ',');
    PnPout.Add('"startangle":' + EdgeX2 + ',');
    PnPout.Add('"endangle":' + EdgeY2);
    PnPout.Add('}');
  end;

  Result := PnPout.Text;
  PnPout.Free;
end;

function ParseTrackGeneric(Board: IPCB_Board; Prim: TObject;
  NoType: Boolean): String;
var
  PnPout: TStringList;
  EdgeWidth, EdgeX1, EdgeY1, EdgeX2, EdgeY2, EdgeRadius: String;
  EdgeType: String;
  Net: String;
begin
  PnPout := TStringList.Create;

  EdgeWidth := JSONFloatToStr(CoordToMMs(Prim.Width));
  EdgeX1 := JSONFloatToStr(CoordToMMs(Prim.X1 - Board.XOrigin));
  EdgeY1 := JSONFloatToStr(-CoordToMMs(Prim.Y1 - Board.YOrigin));
  EdgeX2 := JSONFloatToStr(CoordToMMs(Prim.X2 - Board.XOrigin));
  EdgeY2 := JSONFloatToStr(-CoordToMMs(Prim.Y2 - Board.YOrigin));

  Net := 'No Net';
  if Prim.Net <> nil then
    Net := Prim.Net.name;
  Nets.Add(Net);

  EdgeType := 'segment';

  PnPout.Add('{');
  if not NoType then
    PnPout.Add('"type":' + JSONStrToStr(EdgeType) + ',');
  if NoType then
    PnPout.Add('"net":' + JSONStrToStr(Net) + ',');

  PnPout.Add('"start":' + '[' + EdgeX1 + ', ' + EdgeY1 + ']' + ',');
  PnPout.Add('"end":' + '[' + EdgeX2 + ', ' + EdgeY2 + ']' + ',');
  PnPout.Add('"width":' + EdgeWidth);
  PnPout.Add('}');

  Result := PnPout.Text;
  PnPout.Free;
end;

function ParseVIAGeneric(Board: IPCB_Board; Prim: TObject;
  NoType: Boolean): String;
var
  PnPout: TStringList;
  EdgeWidth, EdgeX1, EdgeY1, EdgeX2, EdgeY2, EdgeRadius: String;
  EdgeType: String;
  PadDrillWidth: String;
  Net: String;
begin
  PnPout := TStringList.Create;

  EdgeWidth := JSONFloatToStr(CoordToMMs(Prim.Size));
  EdgeX1 := JSONFloatToStr(CoordToMMs(Prim.x - Board.XOrigin));
  EdgeY1 := JSONFloatToStr(-CoordToMMs(Prim.Y - Board.YOrigin));
  PadDrillWidth := JSONFloatToStr(CoordToMMs(Prim.HoleSize));

  Net := 'No Net';
  if Prim.Net <> nil then
    Net := Prim.Net.name;
  Nets.Add(Net);

  EdgeType := 'segment';

  PnPout.Add('{');
  if not NoType then
    PnPout.Add('"type":' + JSONStrToStr(EdgeType) + ',');
  if NoType then
    PnPout.Add('"net":' + JSONStrToStr(Net) + ',');
  PnPout.Add('"start":' + '[' + EdgeX1 + ', ' + EdgeY1 + ']' + ',');
  PnPout.Add('"end":' + '[' + EdgeX1 + ', ' + EdgeY1 + ']' + ',');
  PnPout.Add('"width":' + EdgeWidth + ',');
  PnPout.Add('"drillsize":' + PadDrillWidth);
  PnPout.Add('}');

  {
    // TODO: Layers
    EdgeWidth := JSONFloatToStr(CoordToMMs(Prim.Size));
    EdgeX1 := JSONFloatToStr(CoordToMMs(Prim.x - Board.XOrigin));
    EdgeY1 := JSONFloatToStr(-CoordToMMs(Prim.Y - Board.YOrigin));
    PadDrillWidth := JSONFloatToStr(CoordToMMs(Prim.HoleSize));

    If (Prim.Layer = eTopOverlay) Then
    Layer := 'TopOverlay'
    Else If (Prim.Layer = eBottomOverlay) Then
    Layer := 'BottomOverlay'
    Else If (Prim.Layer = eTopLayer) Then
    Layer := 'TopLayer'
    Else If (Prim.Layer = eBottomLayer) Then
    Layer := 'BottomLayer'
    Else If (Prim.Layer = eMultiLayer) Then
    Layer := 'MultiLayer';
    Net := 'No Net';
    if Prim.Net <> nil then
    Net := Prim.Net.name;

    PnPout.Add('"Layer":' + JSONStrToStr(Layer) + ',');
    PnPout.Add('"Type":' + JSONStrToStr(EdgeType) + ',');
    PnPout.Add('"Width":' + JSONStrToStr(EdgeWidth) + ',');
    PnPout.Add('"X":' + (EdgeX1) + ',');
    PnPout.Add('"Y":' + (EdgeY1) + ',');
    PnPout.Add('"DrillWidth":' + (PadDrillWidth) + ',');
    PnPout.Add('"Net":' + JSONStrToStr(Net));
  }

  Result := PnPout.Text;
  PnPout.Free;
end;

function ListIndexOf(s: TStringList; s2: String): Integer;
var
  i: Integer;
begin
  Result := -1;
  for i := 0 to s.Count - 1 do
    if s[i] = s2 then
    begin
      Result := i;
      Exit;
    end;
end;

function ParseComponentGeneric(Board: IPCB_Board; Component: TObject;
  SelectedFields, SelectedGroupParameters: TStringList; NoBOM: Boolean;
  DNP: Boolean): String;
var
  PnPout: TStringList;
  Iterator: IPCB_BoardIterator;
  ComponentIterator: IPCB_GroupIterator;

  Pad: IPCB_Pad;

  x, Y, Rotation, Layer, Net: TString;

  Iter, Prim: TObject;
  PadsCount: Integer;
  X1, Y1, X2, Y2, _W, _H: Single;
  Width, Height: String;

  Parameters: TStringList;
  i, j: Integer;
  Key: String;
begin
  PnPout := TStringList.Create;

  If (Component.Layer = eTopLayer) Then
    Layer := 'F'
  Else
    Layer := 'B';
  x := JSONFloatToStr(CoordToMMs(Component.x - Board.XOrigin));
  Y := JSONFloatToStr(-CoordToMMs(Component.Y - Board.YOrigin));
  Rotation := IntToStr(Component.Rotation);

  // TODO: Is it correct? X1,Y1 vs X,Y
  X1 := CoordToMMs(Component.BoundingRectangleNoNameCommentForSignals.Left -
    Board.XOrigin);
  Y1 := CoordToMMs(Component.BoundingRectangleNoNameCommentForSignals.Bottom -
    Board.YOrigin);
  X2 := CoordToMMs(Component.BoundingRectangleNoNameCommentForSignals.Right -
    Board.XOrigin);
  Y2 := CoordToMMs(Component.BoundingRectangleNoNameCommentForSignals.Top -
    Board.YOrigin);

  Width := JSONFloatToStr(X2 - X1);
  Height := JSONFloatToStr(Y2 - Y1);

  x := StringReplace(FloatToStr(X1), ',', '.',
    MkSet(rfReplaceAll, rfIgnoreCase));
  Y := StringReplace(FloatToStr(-Y2), ',', '.',
    MkSet(rfReplaceAll, rfIgnoreCase));

  {
    bbox['pos'] :=[x0.round(), -y1.round()]; //
    bbox['relpos'] :=[0, 0];
    bbox['angle'] :=0;
    bbox['size'] :=[(x1 - x0).round(), (y1 - y0).round()];
    bbox['center'] :=[(x0 + bbox.size[0] / 2).round(), -(y0 + bbox.size[1] / 2).round()];
  }

  Parameters := GetComponentParameters(Component);

  PnPout.Add('{');
  PnPout.Add('"attr":' + JSONStrToStr('') + ',');
  // Only written for DNP components, keeps the generic JSON output unchanged
  if DNP then
    PnPout.Add('"dnp":' + JSONBoolToStr(True) + ',');
  PnPout.Add('"footprint":' + JSONStrToStr(Component.Pattern) + ',');
  PnPout.Add('"layer":' + JSONStrToStr(Layer) + ',');
  PnPout.Add('"ref":' + JSONStrToStr(Component.SourceDesignator) + ',');
  PnPout.Add('"val":' + JSONStrToStr(Parameters.Values
    [ValueParameterName]) + ',');
  PnPout.Add('"extra_fields": {');

  j := 0;
  for i := 0 to SelectedFields.Count - 1 do
  begin
    Key := SelectedFields[i];
    if Key = ValueParameterName then
      continue;
    if Key = '[Footprint]' then
      continue;

    if (j > 0) then
      PnPout.Add(',');
    PnPout.Add('"' + Key + '":' + JSONStrToStr(Parameters.Values[Key]));
    j := j + 1;
  end;

  for i := 0 to SelectedGroupParameters.Count - 1 do
  begin
    Key := SelectedGroupParameters[i];
    if Key = ValueParameterName then
      continue;
    if Key = '[Footprint]' then
      continue;

    if SelectedFields.IndexOf(Key) = -1 then
      continue;

    // TODO: Strange hack
    if ListIndexOf(SelectedFields, Key) = -1 then
      continue;

    if (j > 0) then
      PnPout.Add(',');
    PnPout.Add('"' + Key + '":' + JSONStrToStr(Parameters.Values[Key]));
    j := j + 1;
  end;

  if (j > 0) then
    PnPout.Add(',');
  PnPout.Add('"NoBOM":' + JSONBoolToStr(NoBOM));

  // attr? extra_fields?

  // PnPout.Add('"PartNumber":' + JSONStrToStr
  // (sl.Values[ValueParameterName]) + ',');
  // PnPout.Add('"Value":' + JSONStrToStr(sl.Values[ValueParameterName]) + ',');

  PnPout.Add('}');

  PnPout.Add('}');

  Result := PnPout.Text;
  PnPout.Free;
end;

function ParsePadGeneric(Board: IPCB_Board; Prim, Pad: TObject): String;
var
  PnPout: TStringList;
  // Layer, Net: String;
  // X1, Y1, X2, Y2, _W, _H: Single;
  // EdgeWidth, EdgeX1, EdgeY1, PadDrillWidth: String;
  // EdgeType: String;
  PadsCount: Integer;
  PadLayer, PadType: String;
  PadX, PadY, PadAngle: TString;
  X1, Y1, X2, Y2, _W, _H: Single;
  Width, Height: String;
  PadWidth, PadHeight: String;
  PadRadius: String;
  PadPin1: Boolean;
  PadShape, PadDrillShape: String;
  PadDrillWidth, PadDrillHeight: String;
  Net: String;
begin
  PnPout := TStringList.Create;

  PnPout.Add('{');

  // TODO: Not sure
  PadType := Pad.Layer;
  if (Pad.Layer = eTopLayer) then
  begin
    PadLayer := '["F"]';
    PadType := 'smd';
    PadWidth := FloatToStr(CoordToMMs(Pad.TopXSize));
    PadHeight := FloatToStr(CoordToMMs(Pad.TopYSize));

    PadShape := 'circle';
    case (Pad.TopShape) of
      1:
        begin
          if PadWidth = PadHeight then
            PadShape := 'circle'
          else
            PadShape := 'oval';
          // (res['size'][0] == res['size'][1]) ? 'circle' : 'oval';
        end;
      2:
        PadShape := 'rect';
      // 3:PadShape :='chamfrect';
      9:
        begin
          PadShape := 'roundrect';
          PadRadius := JSONFloatToStr
            (CoordToMMs(Prim.CornerRadius(Prim.Layer)));
        end;
      // default:
      // res['shape'] :='custom';
    end;
  end
  else if (Pad.Layer = eBottomLayer) then
  begin
    PadLayer := '["B"]';
    PadType := 'smd';
    PadWidth := FloatToStr(CoordToMMs(Prim.BotXSize));
    PadHeight := FloatToStr(CoordToMMs(Prim.BotYSize));
    PadShape := 'circle';
    case (Pad.BotShape) of
      1:
        begin
          if PadWidth = PadHeight then
            PadShape := 'circle'
          else
            PadShape := 'oval';
          // (res['size'][0] == res['size'][1]) ? 'circle' : 'oval';
        end;
      2:
        PadShape := 'rect';
      // 3:PadShape :='chamfrect';
      9:
        begin
          PadShape := 'roundrect';
          PadRadius := JSONFloatToStr
            (CoordToMMs(Prim.CornerRadius(Prim.Layer)));
        end;
      // default:
      // res['shape'] :='custom';
    end;
  end
  else
  begin
    PadLayer := '["F", "B"]';
    PadType := 'th';
    PadWidth := FloatToStr(CoordToMMs(Prim.TopXSize));
    PadHeight := FloatToStr(CoordToMMs(Prim.TopYSize));
    // TODO: Is it norm?
    PadShape := 'circle';
    case (Pad.TopShape) of
      1:
        begin
          if PadWidth = PadHeight then
            PadShape := 'circle'
          else
            PadShape := 'oval';
          // (res['size'][0] == res['size'][1]) ? 'circle' : 'oval';
        end;
      // 3:PadShape :='chamfrect';
      9:
        begin
          PadShape := 'roundrect';
          PadRadius := JSONFloatToStr
            (CoordToMMs(Prim.CornerRadius(Prim.Layer)));
        end;
      // default:
      // res['shape'] :='custom';
    end;
    case (Pad.BotShape) of
      1:
        begin
          if PadWidth = PadHeight then
            PadShape := 'circle'
          else
            PadShape := 'oval';
          // (res['size'][0] == res['size'][1]) ? 'circle' : 'oval';
        end;
      2:
        PadShape := 'rect';
      // 3:PadShape :='chamfrect';
      9:
        begin
          PadShape := 'roundrect';
          PadRadius := JSONFloatToStr
            (CoordToMMs(Prim.CornerRadius(Prim.Layer)));
        end;
      // default:
      // res['shape'] :='custom';
    end;

    case (Pad.HoleType) of
      0: // circle
        begin
          // res["drillsize"] = [CoordToMMs(Prim.HoleSize).round(), CoordToMMs(Prim.HoleSize).round()];
          PadDrillShape := 'circle';
          PadDrillWidth := JSONFloatToStr(CoordToMMs(Prim.HoleSize));
          PadDrillHeight := JSONFloatToStr(CoordToMMs(Prim.HoleSize));
        end;
      1: // square, but not supported in kicad, so do as circle
        begin
          // res["drillsize"] = [CoordToMMs(Prim.HoleSize).round(), CoordToMMs(Prim.HoleSize).round()];
          PadDrillShape := 'rect';
          PadDrillWidth := JSONFloatToStr(CoordToMMs(Prim.HoleWidth));
          PadDrillHeight := JSONFloatToStr(CoordToMMs(Prim.HoleSize));
        end;
      2: // slot
        begin
          // res["drillsize"] = [CoordToMMs(Prim.HoleWidth).round(), CoordToMMs(Prim.HoleSize).round()];
          PadDrillWidth := JSONFloatToStr(CoordToMMs(Prim.HoleWidth));
          PadDrillHeight := JSONFloatToStr(CoordToMMs(Prim.HoleSize));
          PadDrillShape := 'oblong';
        end;
      // default:  //
    end;

  end;

  PadPin1 := False;
  if (Pad.name = '1') then
  // if ("A1".indexOf(Pad.Name) != -1) then
  begin
    PadPin1 := True;
  end;

  PadWidth := StringReplace(PadWidth, ',', '.',
    MkSet(rfReplaceAll, rfIgnoreCase));
  PadHeight := StringReplace(PadHeight, ',', '.',
    MkSet(rfReplaceAll, rfIgnoreCase));

  PadX := JSONFloatToStr(CoordToMMs(Pad.x - Board.XOrigin));
  PadY := JSONFloatToStr(-CoordToMMs(Pad.Y - Board.YOrigin));

  PadAngle := JSONFloatToStr(Pad.Rotation);

  Net := 'No Net';
  if Prim.Net <> nil then
    Net := Prim.Net.name;
  Nets.Add(Net);

  PnPout.Add('"layers":' + PadLayer + ',');
  PnPout.Add('"pos":' + '[' + PadX + ', ' + PadY + ']' + ',');
  PnPout.Add('"size":' + '[' + PadWidth + ', ' + PadHeight + ']' + ',');
  PnPout.Add('"angle":' + PadAngle + ',');
  PnPout.Add('"shape":' + JSONStrToStr(PadShape) + ',');
  if PadShape = 'roundrect' then
  begin
    PnPout.Add('"radius":' + PadRadius + ',');
  end;
  // polygons
  // radius
  // chamfpos
  // chamfratio
  // type HERE

  if PadPin1 then
  begin
    PnPout.Add('"pin1":' + '1' + ',');
  end;
  if PadType = 'th' then
  begin
    PnPout.Add('"drillshape":' + JSONStrToStr(PadDrillShape) + ',');
    PnPout.Add('"drillsize":' + '[' + PadDrillWidth + ', ' + PadDrillHeight +
      ']' + ',');
  end;
  // offset
  PnPout.Add('"net":' + JSONStrToStr(Net) + ',');

  // TODO: At the end for ease - it's mandatory
  PnPout.Add('"type":' + JSONStrToStr(PadType));

  PnPout.Add('}');
  Result := PnPout.Text;
  PnPout.Free;
end;

function ParseFootprintGeneric(Board: IPCB_Board; Component: TObject;
  NoBOM: Boolean): String;
var
  PnPout: TStringList;
  Iterator: IPCB_BoardIterator;
  ComponentIterator: IPCB_GroupIterator;

  Pad: IPCB_Pad;

  x, Y, Rotation, Layer, Net: TString;

  Iter, Prim: TObject;
  PadsCount: Integer;
  X1, Y1, X2, Y2, _W, _H: Single;
  Width, Height: String;

  sl: TStringList;
  hhhhi: Integer;
  hhhh: String;
begin
  PnPout := TStringList.Create;

  If (Component.Layer = eTopLayer) Then
    Layer := 'F'
  Else
    Layer := 'B';
  x := JSONFloatToStr(CoordToMMs(Component.x - Board.XOrigin));
  Y := JSONFloatToStr(-CoordToMMs(Component.Y - Board.YOrigin));
  Rotation := IntToStr(Component.Rotation);

  // TODO: Is it correct? X1,Y1 vs X,Y
  X1 := CoordToMMs(Component.BoundingRectangleNoNameCommentForSignals.Left -
    Board.XOrigin);
  Y1 := CoordToMMs(Component.BoundingRectangleNoNameCommentForSignals.Bottom -
    Board.YOrigin);
  X2 := CoordToMMs(Component.BoundingRectangleNoNameCommentForSignals.Right -
    Board.XOrigin);
  Y2 := CoordToMMs(Component.BoundingRectangleNoNameCommentForSignals.Top -
    Board.YOrigin);

  Width := JSONFloatToStr(X2 - X1);
  Height := JSONFloatToStr(Y2 - Y1);

  x := StringReplace(FloatToStr(X1), ',', '.',
    MkSet(rfReplaceAll, rfIgnoreCase));
  Y := StringReplace(FloatToStr(-Y2), ',', '.',
    MkSet(rfReplaceAll, rfIgnoreCase));

  {
    bbox['pos'] :=[x0.round(), -y1.round()]; //
    bbox['relpos'] :=[0, 0];
    bbox['angle'] :=0;
    bbox['size'] :=[(x1 - x0).round(), (y1 - y0).round()];
    bbox['center'] :=[(x0 + bbox.size[0] / 2).round(), -(y0 + bbox.size[1] / 2).round()];
  }

  PnPout.Add('{');

  PnPout.Add('"ref":' + JSONStrToStr(Component.SourceDesignator) + ',');
  PnPout.Add('"center":' + '[0, 0]' + ',');
  PnPout.Add('"bbox": {');
  PnPout.Add('"pos":' + '[' + x + ', ' + Y + ']' + ',');
  PnPout.Add('"relpos":' + '[0, 0]' + ',');
  PnPout.Add('"size":' + '[' + Width + ', ' + Height + ']' + ',');
  PnPout.Add('"angle":' + '0');
  PnPout.Add('},');
  PnPout.Add('"pads": [');

  (*
    PnPout.Add('"Designator":' + JSONStrToStr(Component.SourceDesignator) + ',');
    PnPout.Add('"Layer":' + JSONStrToStr(Layer) + ',');

    sl := GetComponentParameters(Component);

    PnPout.Add('"PartNumber":' + JSONStrToStr
    (sl.Values[ValueParameterName]) + ',');
    PnPout.Add('"Value":' + JSONStrToStr(sl.Values[ValueParameterName]) + ',');

    PnPout.Add('"X":' + (x) + ',');
    PnPout.Add('"Y":' + (Y) + ',');
    PnPout.Add('"Width":' + (Width) + ',');
    PnPout.Add('"Height":' + (Height) + ',');
    PnPout.Add('"NoBOM":' + JSONBoolToStr(NoBOM) + ',');

    PnPout.Add('"Pads":' + '['); *)

  PadsCount := 0;
  Iter := Component.GroupIterator_Create;
  Iter.AddFilter_ObjectSet(MkSet(ePadObject));
  Iter.AddFilter_LayerSet(AllLayers);
  Prim := Iter.FirstPCBObject;
  while (Prim <> nil) do
  begin
    Pad := Prim;
    Inc(PadsCount);
    If (PadsCount > 1) Then
      PnPout.Add(',');

    PnPout.Add(ParsePadGeneric(Board, Prim, Pad));

    // pads :=pads.concat(parsePad(Prim));
    // if (isSMD and (Prim.Layer = eMultiLayer)) then begin
    // isSMD :=false;
    // end;
    Prim := Iter.NextPCBObject;
  end;
  Component.GroupIterator_Destroy(Iter);

  PnPout.Add('],');

  PnPout.Add('"drawings": [],');
  PnPout.Add('"layer":' + JSONStrToStr(Layer));
  PnPout.Add('}');
  Result := PnPout.Text;
  PnPout.Free;
end;

function ParseRegionGeneric(Board: IPCB_Board; Prim: TObject;
  NoType: Boolean): String;
var
  PnPout: TStringList;
  Layer, Net: String;
  // X1, Y1, X2, Y2, _W, _H: Single;
  // EdgeWidth, EdgeX1, EdgeY1, PadDrillWidth: String;
  EdgeX1, EdgeY1: String;
  EdgeType: String;
  k: Integer;
  CI1, CO1: TObject;
  contour: IPCB_Contour;
  kk: Integer;
begin
  PnPout := TStringList.Create;

  If (Prim.Layer = eTopOverlay) Then
    Layer := 'TopOverlay'
  Else If (Prim.Layer = eBottomOverlay) Then
    Layer := 'BottomOverlay'
  Else If (Prim.Layer = eTopLayer) Then
    Layer := 'TopLayer'
  Else If (Prim.Layer = eBottomLayer) Then
    Layer := 'BottomLayer';
  Net := 'No Net';
  if Prim.Net <> nil then
    Net := Prim.Net.name;
  Nets.Add(Net);

  EdgeType := 'polygon';
  PnPout.Add('{');
  if not NoType then
  begin
    PnPout.Add('"type":' + JSONStrToStr(EdgeType) + ',');
    PnPout.Add('"pos":' + '[0,0]' + ',');
    PnPout.Add('"angle":' + '0' + ',');
  end;
  if NoType then
    PnPout.Add('"net":' + JSONStrToStr(Net) + ',');
  // PnPout.Add('"Layer":' + JSONStrToStr(Layer) + ',');
  // PnPout.Add('"Type":' + JSONStrToStr(EdgeType) + ',');
  // PnPout.Add('"Net":' + JSONStrToStr(Net) + ',');
  PnPout.Add('"polygons": [');
  // PnPout.Add('}');

  k := 0;

  // CI1 := Prim.GroupIterator_Create;
  // CI1.AddFilter_ObjectSet(MkSet(ePadObject));
  // CO1 := CI1.FirstPCBObject;
  // While (CO1 <> Nil) Do
  CO1 := Prim;

  // if (CO1<>nil) then
  begin
    if CO1.ObjectId = eRegionObject then
    begin
      Inc(k);
      If (k > 1) Then
        PnPout.Add(',');
      PnPout.Add('[');
      contour := CO1.GetMainContour();
      for kk := 0 to contour.Count do
      begin
        If (kk > 0) Then
          PnPout.Add(',');
        EdgeX1 := JSONFloatToStr
          (CoordToMMs(contour.GetState_PointX(kk mod contour.Count) -
          Board.XOrigin));
        EdgeY1 := JSONFloatToStr
          (-CoordToMMs(contour.GetState_PointY(kk mod contour.Count) -
          Board.YOrigin));
        PnPout.Add('[');
        PnPout.Add(EdgeX1 + ',');
        PnPout.Add(EdgeY1);
        PnPout.Add(']');
      end;
      PnPout.Add(']');
    end;
    // CO1 := CI1.NextPCBObject;
  end;
  // Prim.GroupIterator_Destroy(CI1);

  PnPout.Add(']');

  PnPout.Add('}');

  Result := PnPout.Text;
  PnPout.Free;
end;

function ParsePolyGeneric(Board: IPCB_Board; Prim: TObject;
  NoType: Boolean): String;
var
  PnPout: TStringList;
  Layer, Net: String;
  // X1, Y1, X2, Y2, _W, _H: Single;
  // EdgeWidth, EdgeX1, EdgeY1, PadDrillWidth: String;
  EdgeX1, EdgeY1: String;
  EdgeType: String;
  k: Integer;
  CI1, CO1: TObject;
  contour: IPCB_Contour;
  kk: Integer;
begin
  PnPout := TStringList.Create;

  If (Prim.Layer = eTopOverlay) Then
    Layer := 'TopOverlay'
  Else If (Prim.Layer = eBottomOverlay) Then
    Layer := 'BottomOverlay'
  Else If (Prim.Layer = eTopLayer) Then
    Layer := 'TopLayer'
  Else If (Prim.Layer = eBottomLayer) Then
    Layer := 'BottomLayer';
  Net := 'No Net';
  if Prim.Net <> nil then
    Net := Prim.Net.name;
  Nets.Add(Net);

  EdgeType := 'polygon';
  PnPout.Add('{');
  if not NoType then
  begin
    PnPout.Add('"type":' + JSONStrToStr(EdgeType) + ',');
    PnPout.Add('"pos":' + '[0,0]' + ',');
    PnPout.Add('"angle":' + '0' + ',');
  end;
  if NoType then
    PnPout.Add('"net":' + JSONStrToStr(Net) + ',');
  // PnPout.Add('"Layer":' + JSONStrToStr(Layer) + ',');
  // PnPout.Add('"Type":' + JSONStrToStr(EdgeType) + ',');
  // PnPout.Add('"Net":' + JSONStrToStr(Net) + ',');
  PnPout.Add('"polygons": [');

  k := 0;

  CI1 := Prim.GroupIterator_Create;
  // CI1.AddFilter_ObjectSet(MkSet(ePadObject));
  CO1 := CI1.FirstPCBObject;
  While (CO1 <> Nil) Do
  begin
    if CO1.ObjectId = eRegionObject then
    begin
      Inc(k);
      If (k > 1) Then
        PnPout.Add(',');
      PnPout.Add('[');
      contour := CO1.GetMainContour();
      for kk := 0 to contour.Count do
      begin
        If (kk > 0) Then
          PnPout.Add(',');
        EdgeX1 := JSONFloatToStr
          (CoordToMMs(contour.GetState_PointX(kk mod contour.Count) -
          Board.XOrigin));
        EdgeY1 := JSONFloatToStr
          (-CoordToMMs(contour.GetState_PointY(kk mod contour.Count) -
          Board.YOrigin));
        PnPout.Add('[');
        PnPout.Add(EdgeX1 + ',');
        PnPout.Add(EdgeY1);
        PnPout.Add(']');
      end;
      PnPout.Add(']');
    end;
    CO1 := CI1.NextPCBObject;
  end;
  Prim.GroupIterator_Destroy(CI1);

  PnPout.Add(']');

  PnPout.Add('}');

  Result := PnPout.Text;
  PnPout.Free;
end;

function ParseTextGeneric(Board: IPCB_Board; Prim: TObject): String;
var
  PnPout: TStringList;
  Layer: String;
  X1, Y1, X2, Y2, _W, _H: Single;
  EdgeWidth, EdgeX1, EdgeY1, EdgeX2, EdgeHeight: String;
  EdgeType: String;
begin
  PnPout := TStringList.Create;

  If (Prim.Layer = eTopOverlay) Then
    Layer := 'TopOverlay'
  Else If (Prim.Layer = eBottomOverlay) Then
    Layer := 'BottomOverlay'
  Else If (Prim.Layer = eTopLayer) Then
    Layer := 'TopLayer'
  Else If (Prim.Layer = eBottomLayer) Then
    Layer := 'BottomLayer';

  // X1 :=CoordToMMs(Prim.BoundingRectangleNoNameCommentForSignals.Left- Board.XOrigin);
  // Y1 :=CoordToMMs(Prim.BoundingRectangleNoNameCommentForSignals.Bottom- Board.YOrigin);
  // X2 :=CoordToMMs(Prim.BoundingRectangleNoNameCommentForSignals.Right- Board.XOrigin);
  // Y2 :=CoordToMMs(Component.BoundingRectangleNoNameCommentForSignals.Top- Board.YOrigin);

  // var x0, y0, x1, y1;
  X1 := CoordToMMs(Prim.BoundingRectangleForSelection.Left - Board.XOrigin);
  Y1 := CoordToMMs(Prim.BoundingRectangleForSelection.Bottom - Board.YOrigin);
  X2 := CoordToMMs(Prim.BoundingRectangleForSelection.Right - Board.XOrigin);
  Y2 := CoordToMMs(Prim.BoundingRectangleForSelection.Top - Board.YOrigin);

  _W := X2 - X1;
  _H := Y2 - Y1;

  EdgeX1 := JSONFloatToStr(X1 + _W / 2);
  EdgeY1 := JSONFloatToStr(-(Y1 + _H / 2));

  // bbox["size"] = [(x1 - x0).round(), (y1 - y0).round()];

  // bbox["center"] = [(x0 + bbox.size[0] / 2).round(), -(y0 + bbox.size[1] / 2).round()];

  EdgeX2 := JSONFloatToStr(Prim.Rotation);

  if (Prim.TextKind = 0) then
  begin
    // res["thickness"] = CoordToMMs(Prim.Width).round();
    EdgeHeight := JSONFloatToStr(CoordToMMs(Prim.Size));
    EdgeWidth := EdgeHeight; // single char's width in kicad
  end
  else if (Prim.TextKind = 1) then
  begin
    EdgeHeight := JSONFloatToStr(CoordToMMs(Prim.TTFTextHeight * 0.6));
    if Length(Prim.Text) > 0 then
      EdgeWidth := JSONFloatToStr
        (CoordToMMs(Prim.TTFTextWidth * 0.9 / Length(Prim.Text)))
    else
      EdgeWidth := JSONFloatToStr(0);
    // res["thickness"] = CoordToMMs(res["height"] * 0.1);
  end;
  // OPS TODO
  {
    else
    begin
    //OPS TODO
    EdgeHeight := JSONFloatToStr(0);
    EdgeWidth := JSONFloatToStr(0);
    end;
  }

  EdgeType := 'text';
  PnPout.Add('{');
  PnPout.Add('"pos":' + '[' + EdgeX1 + ',' + EdgeY1 + ']' + ',');
  PnPout.Add('"text":' + JSONStrToStr(_String_(Prim.Text)) + ',');
  // svgpath
  // polygons
  PnPout.Add('"height":' + EdgeHeight + ',');
  PnPout.Add('"width":' + EdgeWidth + ',');
  PnPout.Add('"justify":' + '[0, 0]' + ',');
  PnPout.Add('"thickness":' + JSONFloatToStr(0.15) + ',');
  if Prim.MirrorFlag then
    PnPout.Add('"attr":' + '["mirrored"]' + ',')
  else
    PnPout.Add('"attr":' + '[]' + ',');
  if Prim.IsDesignator then
    PnPout.Add('"ref":' + '1' + ',');
  if Prim.IsComment then
    PnPout.Add('"val":' + '1' + ',');
  PnPout.Add('"angle":' + EdgeX2);

  // PnPout.Add('"Layer":' + JSONStrToStr(Layer) + ',');
  // PnPout.Add('"Type":' + JSONStrToStr(EdgeType) + ',');

  // PnPout.Add('"Mirrored":' + JSONBoolToStr(Prim.MirrorFlag) + ',');
  PnPout.Add('}');

  (*
    "pos": [x, y],
    "text": text,
    // SVG path of the text given as 'd' attribute of svg spec.
    // If this parameter is specified then height, width, angle,
    // text attributes and justification is ignored. Rendering engine
    // will not attempt to read character data from newstroke font and
    // will draw the path as is. "thickness" will be used as stroke width.
    "svgpath": svgpath,
    // If polygons are specified then remaining attributes are ignored
    "polygons": [
    // Polygons are described as set of outlines.
    [
    [point1x, point1y], [point2x, point2y], ...
    ],
    ...
    ],
    "height": height,
    "width": width,
    // -1: justify left/top
    // 0: justify center
    // 1: justify right/bot
    "justify": [horizontal, vertical],
    "thickness": thickness,
    "attr": [
    // may include none, one or both
    "italic", "mirrored"
    ],
    "angle": angle,
    // Present only if text is reference designator
    "ref": 1,
    // Present only if text is component value
    "val": 1,
  *)
  Result := PnPout.Text;
  PnPout.Free;
end;

function ParseFontData(Dummy: Integer): String;
var
  sl: TStringList;
  Filename: string;
begin
  Filename := GetWDFileName('altium-fontdata.js');
  if FileExists(Filename) then
  begin
    sl := TStringList.Create;
    sl.LoadFromFile(Filename);
    Result := sl.Text;
    sl.Free;
  end
  else
  begin
    // NOTE: Split cause of long lines limitation
    Result := '';
    Result := Result +
      '{"0":{"l":[[[0.428571,-1.047619],[0.52381,-1.047619],[0.619048,-1],[0.666667,-0.952381],[0.714286,-0.857143],[0.761905,-0.666667],[0.761905,-0.428571],[0.714286,-0.238095],[0.666667,-0.142857],[0.619048,-0.095238],[0.52381,-0.047619],[0.428571,-0.047619],[0.333333,-0.095238],[0.285714,-0.142857],[0.238095,-0.238095],[0.190476,-0.428571],[0.190476,-0.666667],[0.238095,-0.857143],[0.285714,-0.952381],[0.333333,-1],[0.428571,-1.047619]]],"w":0.952381},"1":{"l":[[[0.761905,-0.047619],[0.190476,-0.047619]],[[0.47619,-0.047619],[0.47619,-1.047619],[0.380952,-0.904762],[0.285714,-0.809524],[0.190476,-0.761905]]],"w":0.952381},"2":{"l":[[[0.190476,-0.952381],[0.238095,-1],[0.333333,-1.047619],[0.571429,-1.047619],[0.666667,-1],[0.714286,-0.952381],[0.761905,-0.857143],[0.761905,-0.761905],[0.714286,-0.619048],[0.142857,-0.047619],[0.761905,-0.047619]]],"w":0.952381},"3":{"l":[[[0.142857,-1.047619],[0.761905,-1.047619],[0.428571,-0.666667],[0.571429,-0.666667],[0.666667,-0.619048],[0.714286,-0.571429],[0.761905,-0.47619],[0.761905,-0.238095],[0.714286,-0.142857],[0.666667,-0.095238],[0.571429,-0.047619],[0.285714,-0.047619],[0.190476,-0.095238],[0.142857,-0.142857]]],"w":0.952381},"4":{"l":[[[0.666667,-0.714286],[0.666667,-0.047619]],[[0.428571,-1.095238],[0.190476,-0.380952],[0.809524,-0.380952]]],"w":0.952381},"5":{"l":[[[0.714286,-1.047619],[0.238095,-1.047619],[0.190476,-0.571429],[0.238095,-0.619048],[0.333333,-0.666667],[0.571429,-0.666667],[0.666667,-0.619048],[0.714286,-0.571429],[0.761905,-0.47619],[0.761905,-0.238095],[0.714286,-0.142857],[0.666667,-0.095238],[0.571429,-0.047619],[0.333333,-0.047619],[0.238095,-0.095238],[0.190476,-0.142857]]],"w":0.952381},"6":{"l":[[[0.666667,-1.047619],[0.47619,-1.047619],[0.380952,-1],[0.333333,-0.952381],[0.238095,-0.809524],[0.190476,-0.619048],[0.190476,-0.238095],[0.238095,-0.142857],[0.285714,-0.095238],[0.380952,-0.047619],[0.571429,-0.047619],[0.666667,-0.095238],[0.714286,-0.142857],[0.761905,-0.238095],[0.761905,-0.476';
    Result := Result +
      '19],[0.714286,-0.571429],[0.666667,-0.619048],[0.571429,-0.666667],[0.380952,-0.666667],[0.285714,-0.619048],[0.238095,-0.571429],[0.190476,-0.47619]]],"w":0.952381},"7":{"l":[[[0.142857,-1.047619],[0.809524,-1.047619],[0.380952,-0.047619]]],"w":0.952381},"8":{"l":[[[0.380952,-0.619048],[0.285714,-0.666667],[0.238095,-0.714286],[0.190476,-0.809524],[0.190476,-0.857143],[0.238095,-0.952381],[0.285714,-1],[0.380952,-1.047619],[0.571429,-1.047619],[0.666667,-1],[0.714286,-0.952381],[0.761905,-0.857143],[0.761905,-0.809524],[0.714286,-0.714286],[0.666667,-0.666667],[0.571429,-0.619048],[0.380952,-0.619048],[0.285714,-0.571429],[0.238095,-0.52381],[0.190476,-0.428571],[0.190476,-0.238095],[0.238095,-0.142857],[0.285714,-0.095238],[0.380952,-0.047619],[0.571429,-0.047619],[0.666667,-0.095238],[0.714286,-0.142857],[0.761905,-0.238095],[0.761905,-0.428571],[0.714286,-0.52381],[0.666667,-0.571429],[0.571429,-0.619048]]],"w":0.952381},"9":{"l":[[[0.285714,-0.047619],[0.47619,-0.047619],[0.571429,-0.095238],[0.619048,-0.142857],[0.714286,-0.285714],[0.761905,-0.47619],[0.761905,-0.857143],[0.714286,-0.952381],[0.666667,-1],[0.571429,-1.047619],[0.380952,-1.047619],[0.285714,-1],[0.238095,-0.952381],[0.190476,-0.857143],[0.190476,-0.619048],[0.238095,-0.52381],[0.285714,-0.47619],[0.380952,-0.428571],[0.571429,-0.428571],[0.666667,-0.47619],[0.714286,-0.52381],[0.761905,-0.619048]]],"w":0.952381},"V":{"l":[[[0.095238,-1.047619],[0.428571,-0.047619],[0.761905,-1.047619]]],"w":0.857143},"-":{"l":[[[0.238095,-0.428571],[1,-0.428571]]],"w":1.238095},",":{"l":[[[0.285714,-0.095238],[0.285714,-0.047619],[0.238095,0.047619],[0.190476,0.095238]]],"w":0.47619},"/":{"l":[[[0.952381,-1.095238],[0.095238,0.190476]]],"w":1.047619},".":{"l":[[[0.238095,-0.142857],[0.285714,-0.095238],[0.238095,-0.047619],[0.190476,-0.095238],[0.238095,-0.142857],[0.238095,-0.047619]]],"w":0.47619},"µ":{"l":[[[0.238095,-0.714286],[0.238095,0.285714]],[[0.714286,-0.190476],[0.761905,-0.095238],[0.857143,-0.';
    Result := Result +
      '047619]],[[0.238095,-0.190476],[0.285714,-0.095238],[0.380952,-0.047619],[0.571429,-0.047619],[0.666667,-0.095238],[0.714286,-0.190476],[0.714286,-0.714286]]],"w":1.047619},"A":{"l":[[[0.190476,-0.333333],[0.666667,-0.333333]],[[0.095238,-0.047619],[0.428571,-1.047619],[0.761905,-0.047619]]],"w":0.857143},"C":{"l":[[[0.809524,-0.142857],[0.761905,-0.095238],[0.619048,-0.047619],[0.52381,-0.047619],[0.380952,-0.095238],[0.285714,-0.190476],[0.238095,-0.285714],[0.190476,-0.47619],[0.190476,-0.619048],[0.238095,-0.809524],[0.285714,-0.904762],[0.380952,-1],[0.52381,-1.047619],[0.619048,-1.047619],[0.761905,-1],[0.809524,-0.952381]]],"w":1},"B":{"l":[[[0.571429,-0.571429],[0.714286,-0.52381],[0.761905,-0.47619],[0.809524,-0.380952],[0.809524,-0.238095],[0.761905,-0.142857],[0.714286,-0.095238],[0.619048,-0.047619],[0.238095,-0.047619],[0.238095,-1.047619],[0.571429,-1.047619],[0.666667,-1],[0.714286,-0.952381],[0.761905,-0.857143],[0.761905,-0.761905],[0.714286,-0.666667],[0.666667,-0.619048],[0.571429,-0.571429],[0.238095,-0.571429]]],"w":1},"E":{"l":[[[0.238095,-0.571429],[0.571429,-0.571429]],[[0.714286,-0.047619],[0.238095,-0.047619],[0.238095,-1.047619],[0.714286,-1.047619]]],"w":0.904762},"D":{"l":[[[0.238095,-0.047619],[0.238095,-1.047619],[0.47619,-1.047619],[0.619048,-1],[0.714286,-0.904762],[0.761905,-0.809524],[0.809524,-0.619048],[0.809524,-0.47619],[0.761905,-0.285714],[0.714286,-0.190476],[0.619048,-0.095238],[0.47619,-0.047619],[0.238095,-0.047619]]],"w":1},"G":{"l":[[[0.761905,-1],[0.666667,-1.047619],[0.52381,-1.047619],[0.380952,-1],[0.285714,-0.904762],[0.238095,-0.809524],[0.190476,-0.619048],[0.190476,-0.47619],[0.238095,-0.285714],[0.285714,-0.190476],[0.380952,-0.095238],[0.52381,-0.047619],[0.619048,-0.047619],[0.761905,-0.095238],[0.809524,-0.142857],[0.809524,-0.47619],[0.619048,-0.47619]]],"w":1},"F":{"l":[[[0.571429,-0.571429],[0.238095,-0.571429]],[[0.238095,-0.047619],[0.238095,-1.047619],[0.714286,-1.047619]]],"w":0.857143},"I":{"l":[[[0.';
    Result := Result +
      '238095,-0.047619],[0.238095,-1.047619]]],"w":0.47619},"H":{"l":[[[0.238095,-0.047619],[0.238095,-1.047619]],[[0.238095,-0.571429],[0.809524,-0.571429]],[[0.809524,-0.047619],[0.809524,-1.047619]]],"w":1.047619},"K":{"l":[[[0.238095,-0.047619],[0.238095,-1.047619]],[[0.809524,-0.047619],[0.380952,-0.619048]],[[0.809524,-1.047619],[0.238095,-0.47619]]],"w":1},"J":{"l":[[[0.52381,-1.047619],[0.52381,-0.333333],[0.47619,-0.190476],[0.380952,-0.095238],[0.238095,-0.047619],[0.142857,-0.047619]]],"w":0.761905},"M":{"l":[[[0.238095,-0.047619],[0.238095,-1.047619],[0.571429,-0.333333],[0.904762,-1.047619],[0.904762,-0.047619]]],"w":1.142857},"L":{"l":[[[0.714286,-0.047619],[0.238095,-0.047619],[0.238095,-1.047619]]],"w":0.809524},"O":{"l":[[[0.428571,-1.047619],[0.619048,-1.047619],[0.714286,-1],[0.809524,-0.904762],[0.857143,-0.714286],[0.857143,-0.380952],[0.809524,-0.190476],[0.714286,-0.095238],[0.619048,-0.047619],[0.428571,-0.047619],[0.333333,-0.095238],[0.238095,-0.190476],[0.190476,-0.380952],[0.190476,-0.714286],[0.238095,-0.904762],[0.333333,-1],[0.428571,-1.047619]]],"w":1.047619},"N":{"l":[[[0.238095,-0.047619],[0.238095,-1.047619],[0.809524,-0.047619],[0.809524,-1.047619]]],"w":1.047619},"Q":{"l":[[[0.904762,0.047619],[0.809524,0],[0.714286,-0.095238],[0.571429,-0.238095],[0.47619,-0.285714],[0.380952,-0.285714]],[[0.428571,-0.047619],[0.333333,-0.095238],[0.238095,-0.190476],[0.190476,-0.380952],[0.190476,-0.714286],[0.238095,-0.904762],[0.333333,-1],[0.428571,-1.047619],[0.619048,-1.047619],[0.714286,-1],[0.809524,-0.904762],[0.857143,-0.714286],[0.857143,-0.380952],[0.809524,-0.190476],[0.714286,-0.095238],[0.619048,-0.047619],[0.428571,-0.047619]]],"w":1.047619},"P":{"l":[[[0.238095,-0.047619],[0.238095,-1.047619],[0.619048,-1.047619],[0.714286,-1],[0.761905,-0.952381],[0.809524,-0.857143],[0.809524,-0.714286],[0.761905,-0.619048],[0.714286,-0.571429],[0.619048,-0.52381],[0.238095,-0.52381]]],"w":1},"S":{"l":[[[0.190476,-0.095238],[0.333333,-0.047619],[0.5';
    Result := Result +
      '71429,-0.047619],[0.666667,-0.095238],[0.714286,-0.142857],[0.761905,-0.238095],[0.761905,-0.333333],[0.714286,-0.428571],[0.666667,-0.47619],[0.571429,-0.52381],[0.380952,-0.571429],[0.285714,-0.619048],[0.238095,-0.666667],[0.190476,-0.761905],[0.190476,-0.857143],[0.238095,-0.952381],[0.285714,-1],[0.380952,-1.047619],[0.619048,-1.047619],[0.761905,-1]]],"w":0.952381},"R":{"l":[[[0.809524,-0.047619],[0.47619,-0.52381]],[[0.238095,-0.047619],[0.238095,-1.047619],[0.619048,-1.047619],[0.714286,-1],[0.761905,-0.952381],[0.809524,-0.857143],[0.809524,-0.714286],[0.761905,-0.619048],[0.714286,-0.571429],[0.619048,-0.52381],[0.238095,-0.52381]]],"w":1},"U":{"l":[[[0.238095,-1.047619],[0.238095,-0.238095],[0.285714,-0.142857],[0.333333,-0.095238],[0.428571,-0.047619],[0.619048,-0.047619],[0.714286,-0.095238],[0.761905,-0.142857],[0.809524,-0.238095],[0.809524,-1.047619]]],"w":1.047619},"T":{"l":[[[0.095238,-1.047619],[0.666667,-1.047619]],[[0.380952,-0.047619],[0.380952,-1.047619]]],"w":0.761905},"W":{"l":[[[0.142857,-1.047619],[0.380952,-0.047619],[0.571429,-0.761905],[0.761905,-0.047619],[1,-1.047619]]],"w":1.142857},"Y":{"l":[[[0.428571,-0.52381],[0.428571,-0.047619]],[[0.095238,-1.047619],[0.428571,-0.52381],[0.761905,-1.047619]]],"w":0.857143},"_":{"l":[[[0,0.047619],[0.761905,0.047619]]],"w":0.761905},"n":{"l":[[[0.238095,-0.714286],[0.238095,-0.047619]],[[0.238095,-0.619048],[0.285714,-0.666667],[0.380952,-0.714286],[0.52381,-0.714286],[0.619048,-0.666667],[0.666667,-0.571429],[0.666667,-0.047619]]],"w":0.904762},"u":{"l":[[[0.666667,-0.714286],[0.666667,-0.047619]],[[0.238095,-0.714286],[0.238095,-0.190476],[0.285714,-0.095238],[0.380952,-0.047619],[0.52381,-0.047619],[0.619048,-0.095238],[0.666667,-0.142857]]],"w":0.904762},"x":{"l":[[[0.142857,-0.047619],[0.666667,-0.714286]],[[0.142857,-0.714286],[0.666667,-0.047619]]],"w":0.809524}}';
  end;
end;

{
  IncludeDNP: when True, components that are "Not Fitted" in the current
  variant are exported too (flagged with "dnp": true). Used for the HTML and
  JS outputs; the generic JSON output keeps leaving them out.
}
{ ..................................................................................................................... }
{ .                                          Board Outline and Cutouts                                                . }
{ ..................................................................................................................... }

procedure AddOutlinePoint(Board: IPCB_Board; X, Y: Double);
begin
  if OutlinePoints <> '' then
    OutlinePoints := OutlinePoints + ',';
  OutlinePoints := OutlinePoints + '[' +
    JSONFloatToStr(CoordToMMs(X - Board.XOrigin)) + ',' +
    JSONFloatToStr(-CoordToMMs(Y - Board.YOrigin)) + ']';
end;

procedure AddOutlineEdge(Edge: String);
begin
  if OutlineEdgeCount > 0 then
    OutlineEdges := OutlineEdges + ', ';
  OutlineEdges := OutlineEdges + Edge;
  Inc(OutlineEdgeCount);
end;

{
  AddContourSegment adds one segment of a board outline or cutout contour:
  an edge for the drawing and the points for the filled board shape.
  NextX/NextY is the start of the next segment (the end of this one).
}
procedure AddContourSegment(Board: IPCB_Board; Seg: TPolySegment;
  NextX, NextY: Double);
var
  A1, A2, A, Step, D1, D2: Double;
  N, k: Integer;
  Reverse: Boolean;
begin
  AddOutlinePoint(Board, Seg.vx, Seg.vy);

  if Seg.Kind = ePolySegmentArc then
  begin
    AddOutlineEdge('{"type":"arc","width":0.2,' +
      '"start":[' + JSONFloatToStr(CoordToMMs(Seg.cx - Board.XOrigin)) + ',' +
      JSONFloatToStr(-CoordToMMs(Seg.cy - Board.YOrigin)) + '],' +
      '"radius":' + JSONFloatToStr(CoordToMMs(Seg.Radius)) + ',' +
      '"startangle":' + JSONFloatToStr(-Seg.Angle2) + ',' +
      '"endangle":' + JSONFloatToStr(-Seg.Angle1) + '}');

    // Points along the arc, in the direction the contour is walked
    A1 := Seg.Angle1;
    A2 := Seg.Angle2;
    if A2 <= A1 then
      A2 := A2 + 360;
    N := Round((A2 - A1) / 10);
    if N < 4 then
      N := 4;
    Step := (A2 - A1) / N;
    D1 := Sqr(Seg.cx + Seg.Radius * Cos(A1 * DegToRadFactor) - Seg.vx) +
      Sqr(Seg.cy + Seg.Radius * Sin(A1 * DegToRadFactor) - Seg.vy);
    D2 := Sqr(Seg.cx + Seg.Radius * Cos(A2 * DegToRadFactor) - Seg.vx) +
      Sqr(Seg.cy + Seg.Radius * Sin(A2 * DegToRadFactor) - Seg.vy);
    Reverse := D2 < D1;
    for k := 0 to N do
    begin
      if Reverse then
        A := A2 - k * Step
      else
        A := A1 + k * Step;
      AddOutlinePoint(Board, Seg.cx + Seg.Radius * Cos(A * DegToRadFactor),
        Seg.cy + Seg.Radius * Sin(A * DegToRadFactor));
    end;
  end
  else
  begin
    AddOutlineEdge('{"type":"segment","width":0.2,' +
      '"start":[' + JSONFloatToStr(CoordToMMs(Seg.vx - Board.XOrigin)) + ',' +
      JSONFloatToStr(-CoordToMMs(Seg.vy - Board.YOrigin)) + '],' +
      '"end":[' + JSONFloatToStr(CoordToMMs(NextX - Board.XOrigin)) + ',' +
      JSONFloatToStr(-CoordToMMs(NextY - Board.YOrigin)) + ']}');
  end;
end;

{
  ParseBoardShape fills OutlineEdges with the board outline and all board
  cutouts, and returns the board shape (outline and cutout point lists) as
  JSON for the filled board drawing.
}
function ParseBoardShape(Board: IPCB_Board): String;
var
  Outline: IPCB_BoardOutline;
  Iter: IPCB_BoardIterator;
  Region: IPCB_Region;
  i, j, Count: Integer;
  OutlineJSON, CutoutsJSON: String;
begin
  OutlineEdges := '';
  OutlineEdgeCount := 0;
  OutlineJSON := '';
  CutoutsJSON := '';

  // Board outline
  try
    Outline := Board.BoardOutline;
    Outline.Invalidate;
    Outline.Rebuild;
    Outline.Validate;
    Count := Outline.PointCount;
    OutlinePoints := '';
    for i := 0 to Count - 1 do
    begin
      j := (i + 1) mod Count;
      AddContourSegment(Board, Outline.Segments[i], Outline.Segments[j].vx,
        Outline.Segments[j].vy);
    end;
    OutlineJSON := OutlinePoints;
  except
    OutlineJSON := '';
  end;

  // Board cutouts (regions of kind "Board Cutout")
  try
    Iter := Board.BoardIterator_Create;
    Iter.AddFilter_ObjectSet(MkSet(eRegionObject));
    Iter.AddFilter_IPCB_LayerSet(LayerSet.AllLayers);
    Iter.AddFilter_Method(eProcessAll);
    Region := Iter.FirstPCBObject;
    while Region <> nil do
    begin
      if Region.Kind = eRegionKind_BoardCutout then
      begin
        Count := Region.ShapeSegmentCount;
        OutlinePoints := '';
        for i := 0 to Count - 1 do
        begin
          j := (i + 1) mod Count;
          AddContourSegment(Board, Region.ShapeSegments[i],
            Region.ShapeSegments[j].vx, Region.ShapeSegments[j].vy);
        end;
        if OutlinePoints <> '' then
        begin
          if CutoutsJSON <> '' then
            CutoutsJSON := CutoutsJSON + ',';
          CutoutsJSON := CutoutsJSON + '[' + OutlinePoints + ']';
        end;
      end;
      Region := Iter.NextPCBObject;
    end;
    Board.BoardIterator_Destroy(Iter);
  except
    CutoutsJSON := '';
  end;

  Result := '{"outline":[' + OutlineJSON + '],"cutouts":[' + CutoutsJSON + ']}';
end;

function PickAndPlaceOutputGeneric(IncludeDNP: Boolean): String;
var
  Board: IPCB_Board; // document board object
  Component: IPCB_Component; // component object
  Iterator: IPCB_BoardIterator;
  FlattenedDocument: IDocument;
  SMDcomponent: Boolean;
  BoardUnits: String;
  // Current unit string mm/mils
  PnPout: TStringList;
  Count: Integer;
  Filename: TString;
  Document: IServerDocument;
  pcbDocPath: TString;
  flagRequirePcbDocFile: Boolean;
  Separator: TString;
  Iter, Prim: TObject;
  PadsCount: Integer;
  X1, Y1, X2, Y2, _W, _H: Single;
  Width, Height: String;
  CurrParm: IParameter;
  NoBOM: Boolean;
  IsDNP: Boolean;
  BoardShape: String;
  ccc: IComponent;
  Edges: String;

  EdgeWidth, EdgeX1, EdgeY1, EdgeX2, EdgeY2, EdgeRadius: String;

  _Document: IServerDocument;
  // sl: TStringList;
  tmpx, tmpy: String;
  SelectedFields: TStringList;
  SelectedGroupParameters: TStringList;
  hhhhi: Integer;
  hhhh: String;
  StartTime, StopTime: TDateTime;
  Elapsed: Integer;
  Metadata: String;
  EdgesBBox: String;
  Components: String;
  TracksF: String;
  TracksB: String;
  ZonesF: String;
  ZonesB: String;
  Footprints: String;
  SilkscreenF: String;
  SilkscreenB: String;
  FontData: String;
  i: Integer;
Begin
  // Make sure the current Workspace opens or else quit this script
  CurrWorkSpace := GetWorkSpace;
  If (CurrWorkSpace = Nil) Then
    Exit;

  // Make sure the currently focussed Project in this Workspace opens or else
  // quit this script
  CurrProject := CurrWorkSpace.DM_FocusedProject;
  If CurrProject = Nil Then
    Exit;

  flagRequirePcbDocFile := True;

  FindProjectPcbDocFile(CurrProject, flagRequirePcbDocFile,
    { var } pcbDocPath);

  // TODO: Close
  _Document := Client.OpenDocument('pcb', pcbDocPath);
  Board := PCBServer.GetPCBBoardByPath(pcbDocPath);

  If Not Assigned(Board) Then // check of active document
  Begin
    ShowMessage('The Current Document is not a PCB Document.');
    Exit;
  end;

  StartTime := Now();
  DNPCount := 0;
  CollectNotFitted(ProjectVariant);
  DebugLines := TStringList.Create;

  PopulateDynamicFields(Board);

  Nets := TStringList.Create;
  Nets.Sorted := True;
  Nets.Duplicates := dupIgnore;

  Nets.Add('No Net');

  SelectedFields := GetSelectedFields(0);
  SelectedGroupParameters := GetSelectedGroupParameters(0);

  Iterator := Board.BoardIterator_Create;
  Iterator.AddFilter_ObjectSet(MkSet(eComponentObject));
  Iterator.AddFilter_IPCB_LayerSet(LayerSet.AllLayers);
  Iterator.AddFilter_Method(eProcessAll);

  Separator := GetSeparator(0);
  Count := 0;
  PnPout := TStringList.Create;
  Component := Iterator.FirstPCBObject;
  SetStatus('Working, please wait... reading components');

  FlattenedDocument := GetFlatDoc(0);

  While (Component <> Nil) Do
  Begin
    NoBOM := False;

    // TODO: False if no project or schematic is loaded, or if compilation failed. Consider asking the user whether to continue
    if (FlattenedDocument <> nil) and (FlattenedDocument.DM_ComponentCount > 0)
    then
    begin
      // TODO: ccc = nil is possible?
      ccc := GetCompFromCompEx(Component);

      // TODO: HOW?
      CurrParm := ccc.DM_GetParameterByName('Component Kind');
      // (CurrParm <> nil) and
      if (CurrParm.DM_Value = 'Standard (No BOM)') then
      begin
        NoBOM := True;
      end;
    end;

    // Components that are not fitted in the current variant (DNP)
    IsDNP := False;
    if IncludeDNP then
    begin
      IsDNP := ComponentIsNotFittedInCurrentVariant(Component.SourceUniqueId,
        Component.SourceDesignator, Component.Name.Text, ProjectVariant);
      // Also check the full list (catches parts set on a compiled sheet)
      if ComponentIsInNotFittedList(Component.SourceUniqueId,
        Component.Name.Text, ProjectVariant) then
        IsDNP := True;
    end;
    DebugLines.Add(Component.Name.Text + ' | ' + Component.SourceDesignator +
      ' | ' + Component.SourceUniqueId + ' | ' + BoolToStr(IsDNP, True));

    // Print Pick&Place data of SMD components to file
    if IsDNP or ComponentIsFittedInCurrentVariant(Component.SourceUniqueId,
      Component.SourceDesignator, Component.Name.Text, ProjectVariant) then
      if (LayerFilterIndex = 0) or
        ((LayerFilterCb = 1) and (Component.Layer = eTopLayer)) or
        ((LayerFilterCb = 2) and (Component.Layer = eBottomLayer)) then
      Begin
        Inc(Count);
        if IsDNP then
          Inc(DNPCount);
        If (Count > 1) Then
        begin
          Components := Components + ','; // PnPout.Add(',');
          Footprints := Footprints + ','; // PnPout.Add(',');
        end;

        Components := Components + ParseComponentGeneric(Board, Component,
          SelectedFields, SelectedGroupParameters, NoBOM, IsDNP);
        Footprints := Footprints + ParseFootprintGeneric(Board,
          Component, NoBOM);

        // PnPout.Add(ParseComponent(Board, Component, SelectedFields, SelectedGroupParameters, NoBOM));
      end;
    Component := Iterator.NextPCBObject;
    if (Count mod 25) = 0 then
      SetStatus('Working, please wait... reading components (' +
        IntToStr(Count) + ')');
  end;
  Board.BoardIterator_Destroy(Iterator);

  // PnPout.Add('],');
  // PnPout.Add('"Board":[');

  Edges := '';

  // Board outline and board cutouts
  SetStatus('Working, please wait... reading board outline');
  BoardShape := ParseBoardShape(Board);
  Edges := OutlineEdges;

  Count := 0;
  if OutlineEdgeCount > 0 then
    Count := -1; // Outline found, skip the keep-out fallback below

  Iter := Board.BoardIterator_Create;
  Iter.AddFilter_LayerSet(MkSet(eKeepOutLayer));
  Iter.AddFilter_ObjectSet(MkSet(eArcObject, eTrackObject));
  Iter.AddFilter_Method(eProcessAll);
  Prim := Iter.FirstPCBObject;
  if Count < 0 then
    Prim := nil;
  while (Prim <> nil) do
  begin
    Inc(Count);
    If (Count > 1) Then
      Edges := Edges + ', ';

    case (Prim.ObjectId) of
      eArcObject:
        begin
          Edges := Edges + ParseArcGeneric(Board, Prim);
        end;
      eTrackObject:
        begin
          Edges := Edges + ParseTrackGeneric(Board, Prim, False);
        end;
    end;

    Prim := Iter.NextPCBObject;
  end;
  Board.BoardIterator_Destroy(Iter);
  (*
    PnPout.Add('],');
    PnPout.Add('"BB":{');

    // var bbox = {};
    // bbox["minx"] = CoordToMMs(Board.BoardOutline.BoundingRectangle.Left).round();
    // bbox["miny"] = -CoordToMMs(pcb.board.BoardOutline.BoundingRectangle.Top).round();
    // bbox["maxx"] = CoordToMMs(pcb.board.BoardOutline.BoundingRectangle.Right).round();
    // bbox["maxy"] = -CoordToMMs(pcb.board.BoardOutline.BoundingRectangle.Bottom).round();
  *)

  EdgeX1 := JSONFloatToStr(CoordToMMs(Board.BoardOutline.BoundingRectangle.Left
    - Board.XOrigin));
  EdgeY1 := JSONFloatToStr(-CoordToMMs(Board.BoardOutline.BoundingRectangle.Top
    - Board.YOrigin));
  EdgeX2 := JSONFloatToStr(CoordToMMs(Board.BoardOutline.BoundingRectangle.Right
    - Board.XOrigin));
  EdgeY2 := JSONFloatToStr
    (-CoordToMMs(Board.BoardOutline.BoundingRectangle.Bottom - Board.YOrigin));
  {
    EdgeX1 := JSONFloatToStr(CoordToMMs(Board.BoardOutline.BoundingRectangle.Left
    - 0));
    EdgeY1 := JSONFloatToStr(-CoordToMMs(Board.BoardOutline.BoundingRectangle.Top
    - 0));
    EdgeX2 := JSONFloatToStr(CoordToMMs(Board.BoardOutline.BoundingRectangle.Right
    - 0));
    EdgeY2 := JSONFloatToStr
    (-CoordToMMs(Board.BoardOutline.BoundingRectangle.Bottom - 0));
  }
  EdgesBBox := '';

  EdgesBBox := EdgesBBox + '"minx":' + (EdgeX1) + ',';
  EdgesBBox := EdgesBBox + '"miny":' + (EdgeY1) + ',';
  EdgesBBox := EdgesBBox + '"maxx":' + (EdgeX2) + ',';
  EdgesBBox := EdgesBBox + '"maxy":' + (EdgeY2);


  // PnPout.Add('},');
  // PnPout.Add('"Extra":[');

  Count := 0;

  SetStatus('Working, please wait... reading tracks and silkscreen');
  TracksF := '';
  TracksB := '';
  SilkscreenF := '';
  SilkscreenB := '';
  ZonesF := '';
  ZonesB := '';

  Iter := Board.BoardIterator_Create;
  Iter.AddFilter_LayerSet(MkSet(eTopOverlay, eBottomOverlay, eTopLayer,
    eBottomLayer, eMultiLayer));
  Iter.AddFilter_ObjectSet(MkSet(eArcObject, eTrackObject, eTextObject,
    ePolyObject, eRegionObject, eViaObject));
  Iter.AddFilter_Method(eProcessAll);
  Prim := Iter.FirstPCBObject;
  while (Prim <> nil) do
  begin
    // TODO: UGLY
    if (Prim.ObjectId = eTextObject) and (Prim.IsHidden) then
    begin
      Prim := Iter.NextPCBObject;
      continue;
    end;
    if ((Prim.Layer = eTopLayer) or (Prim.Layer = eBottomLayer)) and
      (Prim.ObjectId <> eTrackObject) and (Prim.ObjectId <> eViaObject) and
      (Prim.ObjectId <> ePolyObject) and (Prim.ObjectId <> eFillObject) and
      (Prim.ObjectId <> eRegionObject) then
    begin
      Prim := Iter.NextPCBObject;
      continue;
    end;
    if (Prim.ObjectId = eRegionObject) and
      ((Prim.Kind() <> eRegionKind_Copper) or Prim.InPolygon()) then
    begin
      Prim := Iter.NextPCBObject;
      continue;
    end;
    if ((Prim.ObjectId = ePolyObject)) and
      ((Prim.Layer <> eTopLayer) and (Prim.Layer <> eBottomLayer)) then
    begin
      Prim := Iter.NextPCBObject;
      continue;
    end;

    // Inc(Count);
    // If (Count > 1) Then
    // PnPout.Add(',');

    case (Prim.ObjectId) of
      eTextObject:
        begin
          If (Prim.Layer = eTopOverlay) Then
          begin
            if Length(SilkscreenF) > 0 then
              SilkscreenF := SilkscreenF + ', ';
            SilkscreenF := SilkscreenF + ParseTextGeneric(Board, Prim);
          end;
          If (Prim.Layer = eBottomOverlay) Then
          begin
            if Length(SilkscreenB) > 0 then
              SilkscreenB := SilkscreenB + ', ';
            SilkscreenB := SilkscreenB + ParseTextGeneric(Board, Prim);
          end;
        end;
      eArcObject:
        begin
          If (Prim.Layer = eTopOverlay) Then
          begin
            if Length(SilkscreenF) > 0 then
              SilkscreenF := SilkscreenF + ', ';
            SilkscreenF := SilkscreenF + ParseArcGeneric(Board, Prim);
          end;
          If (Prim.Layer = eBottomOverlay) Then
          begin
            if Length(SilkscreenB) > 0 then
              SilkscreenB := SilkscreenB + ', ';
            SilkscreenB := SilkscreenB + ParseArcGeneric(Board, Prim);
          end;
        end;
      eTrackObject:
        begin
          If (Prim.Layer = eTopOverlay) Then
          begin
            if Length(SilkscreenF) > 0 then
              SilkscreenF := SilkscreenF + ', ';
            SilkscreenF := SilkscreenF + ParseTrackGeneric(Board, Prim, False);
          end;
          If (Prim.Layer = eBottomOverlay) Then
          begin
            if Length(SilkscreenB) > 0 then
              SilkscreenB := SilkscreenB + ', ';
            SilkscreenB := SilkscreenB + ParseTrackGeneric(Board, Prim, False);
          end;
          If (Prim.Layer = eTopLayer) Then
          begin
            if Length(TracksF) > 0 then
              TracksF := TracksF + ', ';
            TracksF := TracksF + ParseTrackGeneric(Board, Prim, True);
          end;
          If (Prim.Layer = eBottomLayer) Then
          begin
            if Length(TracksB) > 0 then
              TracksB := TracksB + ', ';
            TracksB := TracksB + ParseTrackGeneric(Board, Prim, True);
          end;
        end;
      eViaObject:
        begin

          // If (Prim.Layer = eTopLayer) Then
          begin
            if Length(TracksF) > 0 then
              TracksF := TracksF + ', ';
            TracksF := TracksF + ParseVIAGeneric(Board, Prim, True);
          end;

          // If (Prim.Layer = eBottomLayer) Then
          begin
            if Length(TracksB) > 0 then
              TracksB := TracksB + ', ';
            TracksB := TracksB + ParseVIAGeneric(Board, Prim, True);
          end;
        end;
      eRegionObject:
        begin
          If (Prim.Layer = eTopOverlay) Then
          begin
            if Length(SilkscreenF) > 0 then
              SilkscreenF := SilkscreenF + ', ';
            SilkscreenF := SilkscreenF + ParseRegionGeneric(Board, Prim, False);
          end;
          If (Prim.Layer = eBottomOverlay) Then
          begin
            if Length(SilkscreenB) > 0 then
              SilkscreenB := SilkscreenB + ', ';
            SilkscreenB := SilkscreenB + ParseRegionGeneric(Board, Prim, False);
          end;
          If (Prim.Layer = eTopLayer) Then
          begin
            if Length(ZonesF) > 0 then
              ZonesF := ZonesF + ', ';
            ZonesF := ZonesF + ParseRegionGeneric(Board, Prim, True);
          end;
          If (Prim.Layer = eBottomLayer) Then
          begin
            if Length(ZonesB) > 0 then
              ZonesB := ZonesB + ', ';
            ZonesB := ZonesB + ParseRegionGeneric(Board, Prim, True);
          end;
        end;
      ePolyObject:
        begin
          If (Prim.Layer = eTopOverlay) Then
          begin
            if Length(SilkscreenF) > 0 then
              SilkscreenF := SilkscreenF + ', ';
            SilkscreenF := SilkscreenF + ParsePolyGeneric(Board, Prim, False);
          end;
          If (Prim.Layer = eBottomOverlay) Then
          begin
            if Length(SilkscreenB) > 0 then
              SilkscreenB := SilkscreenB + ', ';
            SilkscreenB := SilkscreenB + ParsePolyGeneric(Board, Prim, False);
          end;
          If (Prim.Layer = eTopLayer) Then
          begin
            if Length(ZonesF) > 0 then
              ZonesF := ZonesF + ', ';
            ZonesF := ZonesF + ParsePolyGeneric(Board, Prim, True);
          end;
          If (Prim.Layer = eBottomLayer) Then
          begin
            if Length(ZonesB) > 0 then
              ZonesB := ZonesB + ', ';
            ZonesB := ZonesB + ParsePolyGeneric(Board, Prim, True);
          end;
        end;
    end;

    Prim := Iter.NextPCBObject;
  end;
  Board.BoardIterator_Destroy(Iter);

  FontData := ParseFontData(0);

  Metadata := '';

  Metadata := Metadata + '"title":' + JSONStrToStr(Title) + ',';
  Metadata := Metadata + '"revision":' + JSONStrToStr(Revision) + ',';
  Metadata := Metadata + '"company":' + JSONStrToStr(Company) + ',';
  Metadata := Metadata + '"date":' + JSONStrToStr('todo');

  (* PnPout.Add('},');
    PnPout.Add('"Settings":{');
    PnPout.Add('"AddNets":' + JSONBoolToStr(AddNets) + ',');
    PnPout.Add('"AddTracks":' + JSONBoolToStr(AddTracks) + ',');

  *)

  PnPout := TStringList.Create;
  PnPout.Add('{');
  PnPout.Add('"spec_version": 1,');
  PnPout.Add('"pcbdata": {');
  PnPout.Add('"edges_bbox": {' + EdgesBBox + '},');
  PnPout.Add('"edges": [' + Edges + '],');
  // Filled board shape, only used by the HTML page
  if IncludeDNP then
    PnPout.Add('"board_shape": ' + BoardShape + ',');

  PnPout.Add('"drawings": {');

  PnPout.Add('"silkscreen": {');
  PnPout.Add('"F": [' + SilkscreenF + '],');
  PnPout.Add('"B": [' + SilkscreenB + ']');
  PnPout.Add('},');

  PnPout.Add('"fabrication": {');
  PnPout.Add('"F": [' + '' + '],');
  PnPout.Add('"B": [' + '' + ']');
  PnPout.Add('}');

  PnPout.Add('},');

  PnPout.Add('"footprints": [' + Footprints + '],');
  PnPout.Add('"metadata": {' + Metadata + '},');

  PnPout.Add('"tracks": {');
  PnPout.Add('"F": [' + TracksF + '],');
  PnPout.Add('"B": [' + TracksB + ']');
  PnPout.Add('},');

  PnPout.Add('"zones": {');
  PnPout.Add('"F": [' + ZonesF + '],');
  PnPout.Add('"B": [' + ZonesB + ']');
  PnPout.Add('},');

  PnPout.Add('"nets": [');
  for i := 0 to Nets.Count - 1 do
  begin
    if i > 0 then
      PnPout.Add(',');
    PnPout.Add(JSONStrToStr(Nets[i]));
  end;
  PnPout.Add('],');
  PnPout.Add('"font_data": ' + FontData + '');
  PnPout.Add('},');
  PnPout.Add('"components": [' + Components + ']');
  PnPout.Add('}');

  Result := PnPout.Text;

  PnPout.Free;

  Nets.Free;

  {
    Document  := Client.OpenDocument('Text', FileName);
    If Document <> Nil Then
    Client.ShowDocument(Document);

    ShowMessage(IntToStr(Count) + ' were exported to Pick and Place file:' + #13 + Board.FileName + '.pic');
  }
  StopTime := Now();
  Elapsed := Trunc((StopTime - StartTime) * 86400 * 1000);
  // ShowMessage('Script execution complete in ' + IntToStr(Elapsed) + 'ms');
end;

{ ..................................................................................................................... }
{ .                                              Generic JSON Generation                                              . }
{ ..................................................................................................................... }

function StringLoadFromFile(Filename: String): String;
var
  s: TStringList;
begin
  s := TStringList.Create;
  s.LoadFromFile(Filename);
  Result := s.Text;
  s.Free;
end;

function ReplaceEx(a, c, Filename: String): String;
var
  s: TStringList;
  e: String;
  i: Integer;
begin
  s := TStringList.Create;
  s.LoadFromFile(Filename);
  e := s.Text;
  s.Free;

  Result := StringReplace(a, '///' + c + '///', e,
    MkSet(rfReplaceAll, rfIgnoreCase));
  // Result := StringReplace(a, '///'+'SPLITJS', e, MkSet(rfReplaceAll,rfIgnoreCase));
end;

function ReplaceEx2(a, c, e: String): String;
begin

  Result := StringReplace(a, '///' + c + '///', e,
    MkSet(rfReplaceAll, rfIgnoreCase));
  // Result := StringReplace(a, '///'+'SPLITJS', e, MkSet(rfReplaceAll,rfIgnoreCase));
end;

{ ..................................................................................................................... }
{ .                                               Output File Generation                                              . }
{ ..................................................................................................................... }

procedure GenerateHTML(pcbdata: String);
var
  s: TStringList;
  Data: String;
  AltiumPCBData, AltiumFontData: String;
  Config, AltiumConfig: String;
  OutputDir: String;
begin
  Config := GenerateNativeConfig(0);
  AltiumConfig := GenerateAltiumConfig(0);

  Data := StringLoadFromFile(GetWDFileName('web\ibom.html'));

  AltiumFontData := ParseFontData(0);

  AltiumPCBData := StringLoadFromFile(GetWDFileName('altium-pcbdata.js'));
  AltiumPCBData := ReplaceEx2(AltiumPCBData, 'FONTDATA', AltiumFontData);

  Data := ReplaceEx(Data, 'CSS', GetWDFileName('web\ibom.css'));
  Data := ReplaceEx(Data, 'USERCSS',
    GetWDFileName('web\user-file-examples\user.css'));
  Data := ReplaceEx(Data, 'SPLITJS', GetWDFileName('web\split.js'));
  Data := ReplaceEx(Data, 'LZ-STRING', GetWDFileName('web\lz-string.js'));
  Data := ReplaceEx(Data, 'POINTER_EVENTS_POLYFILL',
    GetWDFileName('web\pep.js'));
  Data := ReplaceEx2(Data, 'CONFIG', Config + #13#10 + AltiumConfig);
  Data := ReplaceEx2(Data, 'PCBDATA', pcbdata + #13#10 + AltiumPCBData);

  Data := ReplaceEx(Data, 'UTILJS', GetWDFileName('web\util.js'));
  Data := ReplaceEx(Data, 'RENDERJS', GetWDFileName('web\render.js'));
  Data := ReplaceEx(Data, 'TABLEUTILJS', GetWDFileName('web\table-util.js'));
  Data := ReplaceEx(Data, 'IBOMJS', GetWDFileName('web\ibom.js'));
  Data := ReplaceEx2(Data, 'USERJS',
    StringLoadFromFile(GetWDFileName('web\user-file-examples\user.js')) + #13#10
    + StringLoadFromFile(GetWDFileName('altium-user.js')));
  Data := ReplaceEx(Data, 'USERHEADER',
    GetWDFileName('web\user-file-examples\userheader.html'));
  Data := ReplaceEx(Data, 'USERFOOTER',
    GetWDFileName('web\user-file-examples\userfooter.html'));

  OutputDir := ExtractFileDir
    (ExpandFileName(GetOutputFileNameWithExtension('.html')));
  if not DirectoryExists(OutputDir) and not ForceDirectories(OutputDir) then
  begin
    ShowMessage(Format(SCannotCreateDir, [OutputDir]));
    Exit;
  end;

  // Save the manipulated HTML to the output file
  s := TStringList.Create;
  s.Text := Data;
  s.SaveToFile(GetOutputFileNameWithExtension('.html'));
  s.Free;
  ReportOutputFile(GetOutputFileNameWithExtension('.html'));
end;

function GenerateNativeConfig(Dummy: Integer): String;
var
  PnPout: TStringList;
  SelectedFields: TStringList;
  i, Count: Integer;
  Value: string;
Begin
  PnPout := TStringList.Create;

  PnPout.Add('var config = {');
  PnPout.Add('"show_fabrication":' + JSONBoolToStr(FabLayer) + ',');
  PnPout.Add('"redraw_on_drag":' + JSONBoolToStr(True) + ',');
  PnPout.Add('"highlight_pin1":' + JSONBoolToStr(Highlighting1Pin) + ',');
  PnPout.Add('"offset_back_rotation":' + JSONBoolToStr(False) + ',');
  PnPout.Add('"kicad_text_formatting":' + JSONBoolToStr(True) + ',');
  PnPout.Add('"dark_mode":' + JSONBoolToStr(DarkMode) + ',');
  PnPout.Add('"bom_view":' + JSONStrToStr('left-right') + ',');
  PnPout.Add('"board_rotation":' + JSONStrToStr('0.0') + ',');
  PnPout.Add('"checkboxes":' + JSONStrToStr('Sourced,Placed') + ',');
  PnPout.Add('"show_silkscreen":' + JSONBoolToStr(True) + ',');
  PnPout.Add('"fields":' + '[');

  Count := 0;
  SelectedFields := GetSelectedFields(0);
  for i := 0 to SelectedFields.Count - 1 do
  begin
    if Count > 0 then
      PnPout.Add(',');

    // NOTE: Rename component build-in fields (Value, Footprint...)
    // TODO: Reference, Attribute, Layer
    Value := SelectedFields[i];
    if SelectedFields[i] = ValueParameterName then
      Value := 'Value';
    if SelectedFields[i] = '[Footprint]' then
      Value := 'Footprint';

    PnPout.Add(JSONStrToStr(Value));

    Count := Count + 1;
  end;

  PnPout.Add(']' + ',');
  PnPout.Add('"show_pads":' + JSONBoolToStr(True) + ',');
  PnPout.Add('"layer_view":' + JSONStrToStr('FB') + ',');
  PnPout.Add('};');

  Result := PnPout.Text;

  PnPout.Free;
end;

function GenerateAltiumConfig(Dummy: Integer): String;
var
  PnPout: TStringList;
  SelectedGroupParameters: TStringList;
  i, Count: Integer;
  Value: string;
Begin
  PnPout := TStringList.Create;

  PnPout.Add('var altiumconfig = {');
  PnPout.Add('"group_fields":' + '[');

  Count := 0;
  SelectedGroupParameters := GetSelectedGroupParameters(0);
  for i := 0 to SelectedGroupParameters.Count - 1 do
  begin
    if Count > 0 then
      PnPout.Add(',');

    // NOTE: Rename component build-in fields (Value, Footprint...)
    // TODO: Reference, Attribute, Layer
    Value := SelectedGroupParameters[i];
    if SelectedGroupParameters[i] = ValueParameterName then
      Value := 'Value';
    if SelectedGroupParameters[i] = '[Footprint]' then
      Value := 'Footprint';

    PnPout.Add(JSONStrToStr(Value));

    Count := Count + 1;
  end;

  PnPout.Add(']');
  PnPout.Add('};');

  Result := PnPout.Text;

  PnPout.Free;
end;

procedure DumpAsJS(pcbdata: String);
var
  s: TStringList;
  Data: String;
  OutputDir: String;
begin
  OutputDir := ExtractFileDir
    (ExpandFileName(GetOutputFileNameWithExtension('.js')));
  if not DirectoryExists(OutputDir) and not ForceDirectories(OutputDir) then
  begin
    ShowMessage(Format(SCannotCreateDir, [OutputDir]));
    Exit;
  end;

  s := TStringList.Create;
  s.Text := pcbdata;
  s.SaveToFile(GetOutputFileNameWithExtension('.js'));
  s.Free;
  ReportOutputFile(GetOutputFileNameWithExtension('.js'));
end;

procedure DumpAsJSON(pcbdata: String);
var
  s: TStringList;
  Data: String;
  OutputDir: String;
begin
  OutputDir := ExtractFileDir
    (ExpandFileName(GetOutputFileNameWithExtension('.json')));
  if not DirectoryExists(OutputDir) and not ForceDirectories(OutputDir) then
  begin
    ShowMessage(Format(SCannotCreateDir, [OutputDir]));
    Exit;
  end;

  s := TStringList.Create;
  s.Text := pcbdata;
  s.SaveToFile(GetOutputFileNameWithExtension('.json'));
  s.Free;
  ReportOutputFile(GetOutputFileNameWithExtension('.json'));
end;

// ==============================================================================

var
  ErrorCode: Integer;

function ProjectGetDocumentByFileName(Project: IProject; Filename: string)
  : IDocument;
var
  i: Integer;
  Document: IDocument;
begin
  Result := nil;
  for i := 0 to Project.DM_LogicalDocumentCount - 1 do
  begin
    Document := Project.DM_LogicalDocuments(i);
    if Document.DM_FileName <> Filename then
      continue;

    Result := Document;
    break;
  end;
end;

// TODO: Rename
// TODO: Refactor
function FindOriginalProjectDocument(Dummy: Integer): IDocument;
var
  WS: IWorkSpace;
  Project: IProject;
  ProjName: String;
  OrigPath: String;
  i: Integer;
  NeedDoc, OtherDoc: IDocument;
begin
  WS := GetWorkSpace;
  Project := WS.DM_FocusedProject;

  Result := nil;

  if Project = nil then
  begin
    Exit;
  end;

  NeedDoc := ProjectGetDocumentByFileName(Project,
    'AltiBOM.pas');

  ProjName := ExtractFileName(Project.DM_ProjectFullPath);

  if (NeedDoc <> nil) and
    (pos('AppData\Local\Temp', Project.DM_ProjectFullPath) = 0) then
  begin
    Result := NeedDoc;
    Exit;
  end;

  for i := 0 to WS.DM_ProjectCount - 1 do
  begin
    if (NeedDoc <> nil) then
    begin
      if CompareText(ExtractFileName(WS.DM_Projects(i).DM_ProjectFullPath),
        ProjName) <> 0 then
        continue;

      if pos('AppData\Local\Temp', WS.DM_Projects(i).DM_ProjectFullPath) > 0
      then
        continue;

      OtherDoc := ProjectGetDocumentByFileName(WS.DM_Projects(i),
        'AltiBOM.pas');
      if OtherDoc <> nil then
        Result := OtherDoc;
      break;
    end
    else
    begin
      if CompareText(ExtractFileName(WS.DM_Projects(i).DM_ProjectFullPath),
        'AltiBOM.PrjScr') <> 0 then
        continue;

      if pos('AppData\Local\Temp', WS.DM_Projects(i).DM_ProjectFullPath) > 0
      then
        continue;

      OtherDoc := ProjectGetDocumentByFileName(WS.DM_Projects(i),
        'AltiBOM.pas');
      if OtherDoc <> nil then
        Result := OtherDoc;
      break;
    end;
  end;
end;

// TODO: Rename
function GetScriptDir(Dummy: Integer): string;
var
  Document: IDocument;
begin
  Result := '';

  Document := FindOriginalProjectDocument(0);
  if Document <> nil then
    Result := ExtractFileDir(Document.DM_FullPath());
end;

// TODO: Rename
// TODO: Refactor
function UglyDoIt(dir: string): string;
var
  ScriptDir: String;
  CurrentDir: String;
begin
  if (Length(dir) > 0) and (dir[Length(dir)] = '\') then
  begin
    Result := '';
    ErrorCode := -1;
    Exit;
  end;

  if not IsRelativePath(dir) then
  begin
    Result := dir;
    ErrorCode := 0;
    Exit;
  end;

  ScriptDir := GetScriptDir(0);
  if ScriptDir = '' then
  begin
    Result := '';
    ErrorCode := -2;
    Exit;
  end;

  Result := ScriptDir + '\' + dir;
  ErrorCode := 0;
end;

// TODO: Rename
// TODO: Refactor
procedure UglyValidateHome(Text: string);
var
  ResultPath: String;
  Files: TStringList;
  Error, Filename: String;
  i: Integer;
begin
  Error := '';
  BaseFullDir := UglyDoIt(Text);
  if ErrorCode = -1 then
    Error := 'Please enter path without trailing slash';
  if ErrorCode = -2 then
    Error := 'Cant find AltiBOM.pas in project please add it or use absolute path';

  if Error = '' then
  begin
    if not DirectoryExists(BaseFullDir) then
      Error := 'Path "' + BaseFullDir +
        '" not found. Please use absolute path or check your path for correction';
  end;

  if Error = '' then
  begin
    Files := TStringList.Create;
    // Files.Add('altium-fontdata.js');
    Files.Add('web\ibom.html');
    // Files.Add('altium-fontdata.js');
    Files.Add('altium-pcbdata.js');
    Files.Add('web\ibom.css');
    Files.Add('web\user-file-examples\user.css');
    Files.Add('web\split.js');
    Files.Add('web\lz-string.js');
    Files.Add('web\pep.js');
    Files.Add('web\util.js');
    Files.Add('web\render.js');
    Files.Add('web\table-util.js');
    Files.Add('web\ibom.js');
    Files.Add('web\user-file-examples\user.js');
    Files.Add('altium-user.js');
    Files.Add('web\user-file-examples\userheader.html');
    Files.Add('web\user-file-examples\userfooter.html');

    for i := 0 to Files.Count - 1 do
    begin
      Filename := BaseFullDir + '\' + Files[i];
      if not FileExists(Filename) then
        Error := 'File "' + Files[i] +
          '" not found. Please use absolute path or check your path for correction';
    end;
    Files.Free;
  end;

  if Error <> '' then
    ShowMessage(Error);
end;

// ==============================================================================

procedure GenerateIBOM(Dummy: Integer);
var
  tmp: String;
begin
  // TODO: hmm...
  GetState_FromParameters(0);

  UglyValidateHome('');
  if BaseFullDir = '' then
    Exit;

  if FormatIndex = 0 then
  begin
    // Generate HTML file
    tmp := 'var altiumbom = ' + PickAndPlaceOutputGeneric
      (FormatIndex < 2) + ';';
    SetStatus('Working, please wait... writing HTML');
    GenerateHTML(tmp);
  end
  else if FormatIndex = 1 then
  begin
    // Generate JSON in JavaScript file
    tmp := 'var altiumbom = ' + PickAndPlaceOutputGeneric
      (FormatIndex < 2) + ';';
    DumpAsJS(tmp);
  end
  else
  begin
    // Generate generic JSON file, according to
    // https://github.com/openscopeproject/InteractiveHtmlBom/blob/master/InteractiveHtmlBom/ecad/schema/genericjsonpcbdata_v1.schema
    tmp := PickAndPlaceOutputGeneric(FormatIndex < 2);
    DumpAsJSON(tmp);
  end;
  // TODO: else assert
end;

{ ..................................................................................................................... }
{ .                                                   State Handling                                                  . }
{ ..................................................................................................................... }

procedure Initialize(Dummy: Integer);
begin
  // Open Workspace, Project, Get Variants, etc.
  InitializeProject(0);

  // Add Parameters to Parameters ComboBox
  // LoadParameterNames(0);

  // Based on current settings on the form, re-write the description of what
  // action will be done when the OK button is pressed
  // ReWriteActionLabel( 0 );
end;

Procedure InitializeProject(Dummy: Integer);
Var
  ProjVarIndex: Integer; // Index for iterating through variants
Begin
  // Make sure the current Workspace opens or else quit this script
  CurrWorkSpace := GetWorkSpace;
  If (CurrWorkSpace = Nil) Then
    Exit;

  // Make sure the currently focussed Project in this Workspace opens or else
  // quit this script
  CurrProject := CurrWorkSpace.DM_FocusedProject;
  If CurrProject = Nil Then
    Exit;

  // [!!!]
  SetupProjectVariant(0);
  {
    // Determine how many Assembly Variants are defined within this focussed Project
    ProjectVariantCount := CurrProject.DM_ProjectVariantCount;

    // Process each Project Assembly Variant sequentially
    For ProjVarIndex := 0 To ProjectVariantCount - 1 Do
    Begin
    // Fetch the currently indexed project Assembly Variant
    ProjectVariant := CurrProject.DM_ProjectVariants[ ProjVarIndex ];
    VariantsComboBox.Items.Add( ProjectVariant.DM_Description );
    End;

    // Choose first variant to start with
    VariantsComboBox.ItemIndex := 0;
    ProjectVariant := CurrProject.DM_ProjectVariants[ 0 ];

    // Based on current settings on the form, re-write the description of what
    // action will be done when the OK button is pressed
    ReWriteActionLabel( 0 ); }
end;

procedure SetupProjectVariant(Dummy: Integer);
Var
  ProjVarIndex: Integer; // Index for iterating through variants
  TempVariant: IProjectVariant; // A temporary Handle for a ProjectVariant
Begin
  ProjectVariant := CurrProject.DM_CurrentProjectVariant;
  {
    // Determine how many ProjectVariants are defined within this focussed Project
    ProjectVariantCount := CurrProject.DM_ProjectVariantCount;
    ProjectVariant := Nil;

    // Find the Project Variant matching the Variants Combo-Box
    For ProjVarIndex := 0 To ProjectVariantCount - 1 Do
    Begin
    // Fetch the currently indexed project Assembly Variant
    TempVariant := CurrProject.DM_ProjectVariants[ ProjVarIndex ];

    // See if the Description matches that in the Variants Combo-Box
    If (VariantName = TempVariant.DM_Description)
    Then ProjectVariant := CurrProject.DM_ProjectVariants[ ProjVarIndex ];
    End;
  }
end;

{
  Transfers the global state variables into the Form object values
}
procedure SetState_Controls(Dummy: Integer);
var
  i: Integer;
  tmpn: String;
  ii: Integer;
Begin
  LayerFilterCb.ItemIndex := LayerFilterIndex;
  FormatCb.ItemIndex := FormatIndex;
  // FieldSeparatorCb.ItemIndex := FieldSeparatorIndex;
  DarkModeChk.Checked := DarkMode;
  OpenOutputChk.Checked := OpenOutput;
  AddNetsChk.Checked := AddNets;
  AddTracksChk.Checked := AddTracks;
  Highlighting1PinChk.Checked := Highlighting1Pin;
  FabLayerChk.Checked := FabLayer;
  TitleEdt.Text := Title;
  CompanyEdt.Text := Company;
  RevisionEdt.Text := Revision;
  ValueParameterCb.ItemIndex := ValueParameterCb.Items.IndexOf
    (ValueParameterName);
  for i := 0 to ColumnsParametersNames.Count - 1 do
  begin
    if ColumnsParametersClb.Items.IndexOf(ColumnsParametersNames[i]) <> -1 then
    begin
      ColumnsParametersClb.Checked
        [ColumnsParametersClb.Items.IndexOf(ColumnsParametersNames[i])] := True;
    end;
  end;
  for i := 0 to GroupParametersNames.Count - 1 do
  begin
    if GroupParametersClb.Items.IndexOf(GroupParametersNames[i]) <> -1 then
    begin
      GroupParametersClb.Checked
        [GroupParametersClb.Items.IndexOf(GroupParametersNames[i])] := True;
    end;
  end;
  /// //////////////////////////////////////////////////////////
  {
    ParametersComboBox          .ItemIndex := ParametersComboBox.Items.IndexOf(ParameterName);
    VariantsComboBox            .ItemIndex := VariantsComboBox  .Items.IndexOf(VariantName);
  }
end;

{
  "State" is the values in the global variables, defined at the top.
  At the very first call to Configure, `Paramters` is empty, thus the defaults
  defined here come into effect. Otherwise, we overwrite each default value
  with what we find in the Paramters list.
}
Procedure SetState_FromParameters(AParametersList: String);
Var
  s: String;
Begin
  // Defaults definition
  {
    UseParameters        := False;
    UseVariants          := False;
    OpenOutputs          := True;
    AddToProject         := True; }
  TargetFolder := '';
  TargetFileName := '';
  TargetPrefix := '';
  LayerFilterIndex := 0;
  FormatIndex := 0;
  FieldSeparatorIndex := 0;
  DarkMode := False;
  OpenOutput := False;
  AddNets := False;
  AddTracks := False;
  Highlighting1Pin := False;
  FabLayer := False;
  Title := 'Title';
  Company := 'Company';
  Revision := 'Revision: 1';
  ValueParameterName := 'Value';
  ColumnsParametersNames := TStringList.Create;
  ColumnsParametersNames.Delimiter := ',';
  ColumnsParametersNames.StrictDelimiter := True;
  ColumnsParametersNames.Add('Value');
  ColumnsParametersNames.Add('[Footprint]');

  GroupParametersNames := TStringList.Create;
  GroupParametersNames.Delimiter := ',';
  GroupParametersNames.StrictDelimiter := True;
  GroupParametersNames.Add('Value');
  GroupParametersNames.Add('[Footprint]');

  // Overwrite defaults (if values are provided in Parameter list)
  {
    If GetState_Parameter(AParametersList, 'ParameterName'       , S) Then ParameterName        := S;
    If GetState_Parameter(AParametersList, 'VariantName'         , S) Then VariantName          := S;
  }
  If GetState_Parameter(AParametersList, 'TargetFileName', s) Then
    TargetFileName := s + '.PrjPcb';
  If GetState_Parameter(AParametersList, 'TargetFolder', s) Then
    TargetFolder := s;
  If GetState_Parameter(AParametersList, 'TargetPrefix', s) Then
    TargetPrefix := s;
  If GetState_Parameter(AParametersList, 'LayerFilterIndex', s) Then
    LayerFilterIndex := StrToInt(s);
  If GetState_Parameter(AParametersList, 'FormatIndex', s) Then
    FormatIndex := StrToInt(s);
  If GetState_Parameter(AParametersList, 'FieldSeparatorIndex', s) Then
    FieldSeparatorIndex := StrToInt(s);
  If GetState_Parameter(AParametersList, 'DarkMode', s) Then
    DarkMode := StringsEqual(s, 'True');
  If GetState_Parameter(AParametersList, 'OpenOutput', s) Then
    OpenOutput := StringsEqual(s, 'True');
  If GetState_Parameter(AParametersList, 'AddNets', s) Then
    AddNets := StringsEqual(s, 'True');
  If GetState_Parameter(AParametersList, 'AddTracks', s) Then
    AddTracks := StringsEqual(s, 'True');
  If GetState_Parameter(AParametersList, 'Highlighting1Pin', s) Then
    Highlighting1Pin := StringsEqual(s, 'True');
  If GetState_Parameter(AParametersList, 'FabLayer', s) Then
    FabLayer := StringsEqual(s, 'True');
  If GetState_Parameter(AParametersList, 'Title', s) Then
    Title := s;
  If GetState_Parameter(AParametersList, 'Company', s) Then
    Company := s;
  If GetState_Parameter(AParametersList, 'Revision', s) Then
    Revision := s;
  If GetState_Parameter(AParametersList, 'ValueParameterName', s) Then
    ValueParameterName := s;
  If GetState_Parameter(AParametersList, 'ColumnsParametersNames', s) Then
    ColumnsParametersNames.DelimitedText := s;
  If GetState_Parameter(AParametersList, 'GroupParametersNames', s) Then
    GroupParametersNames.DelimitedText := s;
end;

{
  Transfers the Form object values into the global state variables
}
procedure GetState_Controls(Dummy: Integer);
var
  i: Integer;
Begin
  {
    ParameterName         := ParametersComboBox.Items[ ParametersComboBox.ItemIndex ];
    VariantName           := VariantsComboBox  .Items[VariantsComboBox.ItemIndex];
  }
  LayerFilterIndex := LayerFilterCb.ItemIndex;
  FormatIndex := FormatCb.ItemIndex;
  // FieldSeparatorIndex := FieldSeparatorCb.ItemIndex;
  DarkMode := DarkModeChk.Checked;
  OpenOutput := OpenOutputChk.Checked;
  AddNets := AddNetsChk.Checked;
  AddTracks := AddTracksChk.Checked;
  Highlighting1Pin := Highlighting1PinChk.Checked;
  FabLayer := FabLayerChk.Checked;
  Title := TitleEdt.Text;
  Company := CompanyEdt.Text;
  Revision := RevisionEdt.Text;
  ValueParameterName := ValueParameterCb.Items[ValueParameterCb.ItemIndex];
  ColumnsParametersNames.Clear;
  for i := 0 to ColumnsParametersClb.Count - 1 do
  begin
    if ColumnsParametersClb.Checked[i] then
      ColumnsParametersNames.Add(ColumnsParametersClb.Items[i]);
  end;
  GroupParametersNames.Clear;
  for i := 0 to GroupParametersClb.Count - 1 do
  begin
    if GroupParametersClb.Checked[i] then
      GroupParametersNames.Add(GroupParametersClb.Items[i]);
  end;
  /// ////////////////////////////////////////////
end;

Function GetState_FromParameters(Dummy: Integer): String;
Begin
  GetState_Controls(0);

  Result := '';
  { Result := Result +       'ParameterName='        + ParameterName;
    Result := Result + '|' + 'VariantName='          + VariantName;
  }
  Result := Result + '|' + 'LayerFilterIndex=' + IntToStr(LayerFilterIndex);
  Result := Result + '|' + 'FormatIndex=' + IntToStr(FormatIndex);
  Result := Result + '|' + 'FieldSeparatorIndex=' +
    IntToStr(FieldSeparatorIndex);
  Result := Result + '|' + 'DarkMode=' + BoolToStr(DarkMode, True);
  Result := Result + '|' + 'OpenOutput=' + BoolToStr(OpenOutput, True);
  Result := Result + '|' + 'AddNets=' + BoolToStr(AddNets, True);
  Result := Result + '|' + 'AddTracks=' + BoolToStr(AddTracks, True);
  Result := Result + '|' + 'Highlighting1Pin=' +
    BoolToStr(Highlighting1Pin, True);
  Result := Result + '|' + 'FabLayer=' + BoolToStr(FabLayer, True);
  Result := Result + '|' + 'Title=' + Title;
  Result := Result + '|' + 'Company=' + Company;
  Result := Result + '|' + 'Revision=' + Revision;
  Result := Result + '|' + 'ValueParameterName=' + ValueParameterName;
  Result := Result + '|' + 'ColumnsParametersNames=' +
    ColumnsParametersNames.DelimitedText;
  Result := Result + '|' + 'GroupParametersNames=' +
    GroupParametersNames.DelimitedText;
end;

procedure OnFormCreated(AEntryPoint, Parameters: String);
begin
  EntryPoint := AEntryPoint;

  Initialize(0);
  PopulateChoiceFields(0);
  SetState_FromParameters(Parameters);
  SetState_Controls(0);
end;

{ ..................................................................................................................... }
{ .                                                OutputJob Interface                                                . }
{ ..................................................................................................................... }

{
  PredictOutputFileNames should return the full path names of all files that
  will be generated by the Generate procedure, without actually generating
  them. The file names should be returned via the Result string, separated by
  '|' characters.
}
Function PredictOutputFileNames(Parameters: String): String;
Var
  OutputFileNames: TStringList;
Begin
  OnFormCreated(epPredictOutputFileNames, Parameters);

  OutputFileNames := TStringList.Create;
  OutputFileNames.Delimiter := '|';
  OutputFileNames.StrictDelimiter := True;

  If FormatIndex = 0 Then
  Begin
    OutputFileNames.Add(GetOutputFileNameWithExtension('.html'));
  end
  Else If FormatIndex = 1 Then
  Begin
    OutputFileNames.Add(GetOutputFileNameWithExtension('.js'));
  end
  Else
  Begin
    OutputFileNames.Add(GetOutputFileNameWithExtension('.json'));
  end;
  // TODO: else assert

  Result := OutputFileNames.DelimitedText;
  OutputFileNames.Free;
end;

{
  Configure is the entry point for the right-click Configure command in an
  OutJob document. It shows the form with the supplied settings (encoded as a
  parameter string), and, if the user clicks OK, it returns the new settings.
  These new settings will be saved by OutJob, and applied in subsequent
  invocations of the Generate procedure.
}
Function Configure(Parameters: String): String;
Begin
  OnFormCreated(epConfigure, Parameters);

  Result := '';
  If MainFrm.ShowModal = mrOK Then
  Begin
    Result := GetState_FromParameters(0);
  end;
end;

{
  Generate is the entry point when running a Script Output from an OutJob document.
  It generates an output file(s) without showing the form. The settings to use are
  supplied from OutJob as a parameter string (whose format we can define).
}
procedure Generate(Parameters: String);
begin
  OnFormCreated(epGenerate, Parameters);

  GenerateIBOM(0);
end;

procedure RunGUI;
begin
  OnFormCreated(epRunGUI, '');

  MainFrm.ShowModal;
end;

{ ..................................................................................................................... }
{ .                                                     Form Events                                                   . }
{ ..................................................................................................................... }

{
  OnFormShow is called when the form is shown, regardless if the form is shown
  by the OutJob via the Configure procedure, or directly opened by the Altium
  script engine.
}
procedure TMainFrm.OnFormShow(Sender: TObject);
begin
  if EntryPoint = epRunGUI then
  begin
    // This is our entry point if the form is opened directly.
    OKBtn.Caption := 'Generate';
  end;
end;

procedure TMainFrm.OKBtnClick(Sender: TObject);
Begin
  if EntryPoint = epRunGUI then
  begin
    // Show that the script is busy: wait cursor, disabled buttons, status
    OKBtn.Enabled := False;
    CancelBtn.Enabled := False;
    SetBusyCursor(True);
    SetStatus('Working, please wait...');
    try
      GenerateIBOM(0);
    finally
      SetBusyCursor(False);
    end;
  end;
  ModalResult := mrOK;
end;

procedure TMainFrm.CancelBtnClick(Sender: TObject);
begin
  ModalResult := mrCancel;
end;

{ ..................................................................................................................... }
{ .                                                  Form Interaction                                                 . }
{ ..................................................................................................................... }

procedure PopulateChoiceFields(Dummy: Integer);
Var
  Board: IPCB_Board; // document board object
begin
  PopulateStaticFields(0);

  Board := GetBoard(0);
  PopulateDynamicFields(Board);
end;

procedure PopulateDynamicFields(Board: IPCB_Board);
var
  stringList: TStringList;
  argIterator: IPCB_BoardIterator;
  pcbPrimitive: IPCB_Primitive;
  pcb_primitiveparametersIntf: IPCB_PrimitiveParameters;
  argIndex: Integer;
  name: String;
begin
  stringList := TStringList.Create;
  stringList.Sorted := True;
  stringList.Duplicates := dupIgnore;
  stringList.Add('[DesignItemID]');
  stringList.Add('[Description]');
  stringList.Add('[Comment]');
  stringList.Add('[Footprint]');
  argIterator := Board.BoardIterator_Create();
  argIterator.AddFilter_ObjectSet(MkSet(eComponentObject));

  argIterator.AddFilter_IPCB_LayerSet(LayerSet.AllLayers);
  argIterator.AddFilter_Method(eProcessAll);
  pcbPrimitive := argIterator.FirstPCBObject();
  while (pcbPrimitive <> nil) do
  begin
    pcb_primitiveparametersIntf := pcbPrimitive;
    for argIndex := 0 to pcb_primitiveparametersIntf.Count() - 1 do
    begin
      name := pcb_primitiveparametersIntf.GetParameterByIndex(argIndex)
        .GetName();

      begin
        stringList.Add(name);
      end;
    end;
    pcbPrimitive := argIterator.NextPCBObject();
  end;
  Board.BoardIterator_Destroy(argIterator);

  ValueParameterCb.Items.AddStrings(stringList);
  ColumnsParametersClb.Items.AddStrings(stringList);
  GroupParametersClb.Items.AddStrings(stringList);
end;

procedure PopulateStaticFields(Dummy: Integer);
Begin
  LayerFilterCb.Items.Add('Both');
  LayerFilterCb.Items.Add('Top');
  LayerFilterCb.Items.Add('Bottom');

  FormatCb.Items.Add('HTML');
  FormatCb.Items.Add('JS');
  FormatCb.Items.Add('JSON Generic');
end;

function GetSelectedFields(Dummy: Integer): TStringList;
var
  s: TStringList;
  i: Integer;
begin
  s := TStringList.Create;

  for i := 0 to ColumnsParametersNames.Count - 1 do
  begin
    s.Add(ColumnsParametersNames[i]);
  end;
  Result := s;
end;

function GetSelectedGroupParameters(Dummy: Integer): TStringList;
var
  s: TStringList;
  i: Integer;
begin
  s := TStringList.Create;

  for i := 0 to GroupParametersNames.Count - 1 do
  begin
    s.Add(GroupParametersNames[i]);
  end;
  Result := s;
end;
