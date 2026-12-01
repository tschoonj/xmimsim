;Copyright (C) 2010-2020 Tom Schoonjans and Laszlo Vincze

;This program is free software: you can redistribute it and/or modify
;it under the terms of the GNU General Public License as published by
;the Free Software Foundation, either version 3 of the License, or
;(at your option) any later version.

;This program is distributed in the hope that it will be useful,
;but WITHOUT ANY WARRANTY; without even the implied warranty of
;MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;GNU General Public License for more details.

;You should have received a copy of the GNU General Public License
;along with this program.  If not, see <http://www.gnu.org/licenses/>.

; Inno Setup script for the self-contained Windows installer of XMI-MSIM.
;
; It packs the tree prepared by windows/make-bundle.sh:
;
;   iscc /DMyAppVersion=<version> /DBundleDir=<bundle> /DSrcDir=<source> /DOutputDir=<dir> windows\xmimsim.iss
;
; The Software\XMI-MSIM registry keys tell XMI-MSIM where its data file, XML
; files and plug-ins are (see src/xmi_registry_win.c).

#define MyAppId "XMI-MSIM"
#define MyAppName "XMI-MSIM 64-bit"
#define MyAppPublisher "Tom Schoonjans"
#define MyAppURL "https://github.com/tschoonj/xmimsim"

#ifndef MyAppVersion
  #error Pass the version: /DMyAppVersion=...
#endif
#ifndef BundleDir
  #error Pass the bundle directory: /DBundleDir=...
#endif
#ifndef SrcDir
  #define SrcDir ".."
#endif
#ifndef OutputDir
  #define OutputDir "."
#endif

[Setup]
AppName={#MyAppName}
AppId={#MyAppId}
AppVersion={#MyAppVersion}
AppPublisher={#MyAppPublisher}
AppPublisherURL={#MyAppURL}
AppSupportURL={#MyAppURL}
AppUpdatesURL={#MyAppURL}
DefaultDirName={commonpf}\{#MyAppName}
DefaultGroupName={#MyAppName}
DisableProgramGroupPage=yes
LicenseFile={#SrcDir}\License.rtf
OutputDir={#OutputDir}
OutputBaseFilename={#MyAppId}-{#MyAppVersion}-win64
ArchitecturesInstallIn64BitMode=x64compatible
ArchitecturesAllowed=x64compatible
Compression=lzma2/max
SolidCompression=yes
SetupLogging=yes
ChangesAssociations=yes
SetupIconFile={#SrcDir}\icons\Logo_xmi_msim_Win7.ico
UninstallDisplayIcon={app}\bin\xmimsim-gui.exe
MinVersion=10.0
VersionInfoVersion={#MyAppVersion}
DisableWelcomePage=no
WizardStyle=modern

[Languages]
Name: "english"; MessagesFile: "compiler:Default.isl"

[Types]
Name: "minimal" ; Description: "Minimal installation"
Name: "full" ; Description: "Full installation"
Name: "custom" ; Description: "Custom installation" ; Flags: iscustom

[Components]
Name: "core" ; Description: "Core components" ; Flags: fixed ; Types: full minimal custom
Name: "sdk" ; Description: "SDK: development headers, modules and libraries" ; Types: full
Name: "examples" ; Description: "Examples" ; Types: full

[Files]
; everything but the development files and the examples
Source: "{#BundleDir}\*" ; DestDir: "{app}" ; Excludes: "\include\*,\lib\pkgconfig\*,*.dll.a,\share\xmimsim\examples\*" ; Flags: recursesubdirs createallsubdirs ignoreversion ; Components: core
Source: "{#BundleDir}\include\*" ; DestDir: "{app}\include" ; Flags: recursesubdirs createallsubdirs ignoreversion ; Components: sdk
Source: "{#BundleDir}\lib\*.dll.a" ; DestDir: "{app}\lib" ; Flags: ignoreversion ; Components: sdk
Source: "{#BundleDir}\lib\pkgconfig\*" ; DestDir: "{app}\lib\pkgconfig" ; Flags: ignoreversion ; Components: sdk
Source: "{#BundleDir}\share\xmimsim\examples\*" ; DestDir: "{app}\Examples" ; Flags: ignoreversion ; Components: examples

[Icons]
Name: "{group}\{cm:LaunchProgram,{#MyAppName}}"; Filename: "{app}\bin\xmimsim-gui.exe"
Name: "{autodesktop}\{#MyAppName}"; Filename: "{app}\bin\xmimsim-gui.exe"; Components: core; Tasks: desktopicon
Name: "{group}\{cm:UninstallProgram,{#MyAppName}}"; Filename: "{uninstallexe}"
Name: "{group}\{cm:LaunchProgram,{#MyAppName} Prompt}"; Filename: "{cmd}" ; Parameters: "/k ""{app}\bin\set_xmi_msim_path.bat"""

[Tasks]
Name: desktopicon; Description: "Create a desktop icon"; GroupDescription: "Additional icons:"; Components: core

[Run]
Filename: "{app}\bin\xmimsim-gui.exe"; Description: "Launch XMI-MSIM"; Flags: postinstall nowait skipifsilent

[UninstallDelete]
Type: files ; Name: "{app}\bin\set_xmi_msim_path.bat"
Type: dirifempty ; Name: "{app}"

[Registry]
Root: HKLM; Subkey: "Software\XMI-MSIM" ; ValueType: string ; ValueName: "" ; ValueData: "{app}" ; Flags: uninsdeletekey
Root: HKLM; Subkey: "Software\XMI-MSIM" ; ValueType: string ; ValueName: "InstallationDirectory" ; ValueData: "{app}"
Root: HKLM; Subkey: "Software\XMI-MSIM" ; ValueType: string ; ValueName: "Vendor" ; ValueData: "{#MyAppPublisher}"
Root: HKLM; Subkey: "Software\XMI-MSIM\data" ; ValueType: string ; ValueName: "" ; ValueData: "{app}\share\xmimsim\xmimsimdata.h5"
Root: HKLM; Subkey: "Software\XMI-MSIM\share" ; ValueType: string ; ValueName: "" ; ValueData: "{app}\share\xmimsim\"
Root: HKLM; Subkey: "Software\XMI-MSIM\opencllib" ; ValueType: string ; ValueName: "" ; ValueData: "{app}\lib\xmimsim"
Root: HKLM; Subkey: "Software\XMI-MSIM\sources" ; ValueType: string ; ValueName: "" ; ValueData: "{app}\lib\xmimsim-gui\sources"

Root: HKLM; Subkey: "Software\Microsoft\Windows\CurrentVersion\App Paths\xmimsim-gui.exe" ; ValueType: string ; ValueName: "" ; ValueData: "{app}\bin\xmimsim-gui.exe" ; Flags: uninsdeletekey
Root: HKLM; Subkey: "Software\Microsoft\Windows\CurrentVersion\App Paths\xmimsim-gui.exe" ; ValueType: string ; ValueName: "Path" ; ValueData: "{app}\bin"

Root: HKCR; Subkey: ".xmsi" ; ValueType: string ; ValueName: "" ; ValueData: "{#MyAppName} input-file" ; Flags: uninsdeletekey 
Root: HKCR; Subkey: "{#MyAppName} input-file" ; ValueType: string ; ValueName: "" ; ValueData: "{#MyAppName} input-file" ; Flags: uninsdeletekey 
Root: HKCR; Subkey: "{#MyAppName} input-file\shell" ; ValueType: string ; ValueName: "" ; ValueData: "open"
Root: HKCR; Subkey: "{#MyAppName} input-file\DefaultIcon" ; ValueType: string ; ValueName: "" ; ValueData: "{app}\bin\xmimsim-gui.exe,1"
Root: HKCR; Subkey: "{#MyAppName} input-file\shell\open\command" ; ValueType: string ; ValueName: "" ; ValueData: """{app}\bin\xmimsim-gui.exe"" ""%1"""
Root: HKCR; Subkey: "{#MyAppName} input-file\shell\edit" ; ValueType: string ; ValueName: "" ; ValueData: "Edit {#MyAppName} input-file"
Root: HKCR; Subkey: "{#MyAppName} input-file\shell\edit\command" ; ValueType: string ; ValueName: "" ; ValueData: """{app}\bin\xmimsim-gui.exe"" ""%1"""
Root: HKCR; Subkey: ".xmso" ; ValueType: string ; ValueName: "" ; ValueData: "{#MyAppName} output-file" ; Flags: uninsdeletekey 
Root: HKCR; Subkey: "{#MyAppName} output-file" ; ValueType: string ; ValueName: "" ; ValueData: "{#MyAppName} output-file" ; Flags: uninsdeletekey 
Root: HKCR; Subkey: "{#MyAppName} output-file\shell" ; ValueType: string ; ValueName: "" ; ValueData: "open"
Root: HKCR; Subkey: "{#MyAppName} output-file\DefaultIcon" ; ValueType: string ; ValueName: "" ; ValueData: "{app}\bin\xmimsim-gui.exe,2"
Root: HKCR; Subkey: "{#MyAppName} output-file\shell\open\command" ; ValueType: string ; ValueName: "" ; ValueData: """{app}\bin\xmimsim-gui.exe"" ""%1"""
Root: HKCR; Subkey: "{#MyAppName} output-file\shell\edit" ; ValueType: string ; ValueName: "" ; ValueData: "Edit {#MyAppName} output-file"
Root: HKCR; Subkey: "{#MyAppName} output-file\shell\edit\command" ; ValueType: string ; ValueName: "" ; ValueData: """{app}\bin\xmimsim-gui.exe"" ""%1"""
Root: HKCR; Subkey: ".xmsa" ; ValueType: string ; ValueName: "" ; ValueData: "{#MyAppName} archive" ; Flags: uninsdeletekey 
Root: HKCR; Subkey: "{#MyAppName} archive" ; ValueType: string ; ValueName: "" ; ValueData: "{#MyAppName} archive" ; Flags: uninsdeletekey 
Root: HKCR; Subkey: "{#MyAppName} archive\shell" ; ValueType: string ; ValueName: "" ; ValueData: "open"
Root: HKCR; Subkey: "{#MyAppName} archive\DefaultIcon" ; ValueType: string ; ValueName: "" ; ValueData: "{app}\bin\xmimsim-gui.exe,3"
Root: HKCR; Subkey: "{#MyAppName} archive\shell\open\command" ; ValueType: string ; ValueName: "" ; ValueData: """{app}\bin\xmimsim-gui.exe"" ""%1"""
Root: HKCR; Subkey: "{#MyAppName} archive\shell\edit" ; ValueType: string ; ValueName: "" ; ValueData: "Edit {#MyAppName} archive"
Root: HKCR; Subkey: "{#MyAppName} archive\shell\edit\command" ; ValueType: string ; ValueName: "" ; ValueData: """{app}\bin\xmimsim-gui.exe"" ""%1"""

[Code]

function GetUninstallString(const RootKey: Integer): String;
var
  sUnInstPath: String;
  sUnInstallString: String;
begin
  sUnInstallString := '';
  sUnInstPath := ExpandConstant('Software\Microsoft\Windows\CurrentVersion\Uninstall\XMI-MSIM_is1');
  if not RegQueryStringValue(RootKey, sUnInstPath, 'UninstallString', sUnInstallString) then
    begin
    sUnInstPath := ExpandConstant('Software\Microsoft\Windows\CurrentVersion\Uninstall\XMI-MSIM');
    RegQueryStringValue(RootKey, sUnInstPath, 'QuietUninstallString', sUnInstallString);
  end
  else
  begin
	//innosetups QuietUninstallString is not as silent as I would like...
	sUnInstallString := sUnInstallString + ' /VERYSILENT /SUPPRESSMSGBOXES';
  end;
  Log('QuietUninstallString: '+ sUnInstallString);
  Result := sUnInstallString;
end;


/////////////////////////////////////////////////////////////////////
function IsUpgrade(): Boolean;
begin
  Result := (GetUninstallString(HKLM) <> '');
end;


/////////////////////////////////////////////////////////////////////
function UnInstallOldVersion(const RootKey: Integer): Integer;
var
  sUnInstallString: String;
  iResultCode: Integer;
begin
// Return Values:
// 1 - uninstall string is empty
// 2 - error executing the UnInstallString
// 3 - successfully executed the UnInstallString

  // default return value
  Result := 0;

  // get the uninstall string of the old app
  sUnInstallString := GetUninstallString(RootKey);
  if sUnInstallString <> '' then begin
    //sUnInstallString := RemoveQuotes(sUnInstallString);
    if Exec('>',sUnInstallString,'', SW_HIDE, ewWaitUntilTerminated, iResultCode) then
      Result := 3
    else
      Result := 2;
  end else
    Result := 1;
end;

function InitializeSetup(): Boolean;

begin
  Result := True;

  //check if the 32-bit version is installed
      if (GetUninstallString(HKLM32) <> '') then
      begin
      if (WizardSilent()) then
      begin
        UnInstallOldVersion(HKLM32);
      end
      else
      begin
	//display msgbox
	if (MsgBox('A previously installed 32-bit version of XMI-MSIM was found on the system. It has to be uninstalled before the installation can proceed.', mbConfirmation, MB_OKCANCEL)) = IDOK then
	begin
        	UnInstallOldVersion(HKLM32);
	end
	else
	begin
  		Result := False;
		Exit;
	end;
      end;
      end;

  if (IsUpgrade()) then
  begin
    //launch dialog when not operating in silent mode
      if (WizardSilent()) then
      begin
        UnInstallOldVersion(HKLM);
      end
      else
      begin
	//display msgbox
	if (MsgBox('A previously installed version of XMI-MSIM was found on the system. It has to be uninstalled before the installation can proceed.', mbConfirmation, MB_OKCANCEL)) = IDOK then
	begin
        	UnInstallOldVersion(HKLM);
	end
	else
	begin
  		Result := False;
	end;
      end;
  end;
end;

procedure CurStepChanged(CurStep: TSetupStep);
var
  Bat: String;
begin
  if CurStep = ssPostInstall then
  begin
    Bat := ExpandConstant('{app}\bin\set_xmi_msim_path.bat');
    SaveStringToFile(Bat, ExpandConstant('@set PATH={app}\bin;%PATH%') + #13#10, False);
    SaveStringToFile(Bat, '@echo.' + #13#10, True);
    SaveStringToFile(Bat, '@echo   Welcome to the XMI-MSIM shell!' + #13#10, True);
    SaveStringToFile(Bat, '@echo.' + #13#10, True);
    SaveStringToFile(Bat, '@cd %HOMEDRIVE%%HOMEPATH%' + #13#10, True);
  end;
end;
