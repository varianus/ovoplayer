#ifndef Arch
  #define Arch "win32"
#endif

#define SourceDir ".."
#define MyAppName "OvoPlayer"

#define FileHandle
#define FileLine
#define MyAppVer "unknown"
#if FileHandle = FileOpen(SourceDir + "\src\version.inc")
  #expr FileLine = FileRead(FileHandle)
  #define MyAppVer Copy(FileLine, 2, Len(FileLine) - 2)
  #pragma message "Detected Version: " + MyAppVer
  #expr FileClose(FileHandle)
#endif

[Files]
Source: "{#SourceDir}\bin\{#Arch}\ovoplayer.exe"; DestDir: "{app}"; Flags: ignoreversion overwritereadonly
Source: "{#SourceDir}\packages\binary\{#Arch}\sqlite3.dll"; DestDir: "{app}"; Flags: ignoreversion
Source: "{#SourceDir}\language\ovoplayer.po"; DestDir: "{app}\locale"
Source: "{#SourceDir}\language\ovoplayer.it.po"; DestDir: "{app}\locale"
Source: "{#SourceDir}\images\logo.png"; DestDir: "{app}\Resources"
Source: "{#SourceDir}\images\nocover.png"; DestDir: "{app}\Resources"
Source: "{#SourceDir}\LICENSE.txt"; DestDir: "{app}"
Source: "{#SourceDir}\bin\{#Arch}\ovoplayerctrl.exe"; DestDir: "{app}"; Flags: ignoreversion overwritereadonly

[Dirs]
Name: "{app}\Resources"
Name: "{app}\locale"

[Icons]
Name: "{group}\OvoPlayer"; Filename: "{app}\ovoplayer.exe"; WorkingDir: "{app}"; IconFilename: "{app}\ovoplayer.exe"; Comment: "OvoPlayer"

[Setup]
SetupIconFile={#SourceDir}\images\ovoplayer.ico
AppCopyright=Copyright 2012 Marco Caselli
AppName={#MyAppName}
AppVerName={#MyAppName} {#MyAppVer}
DefaultDirName={autopf}\{#MyAppName}
OutputDir={#SourceDir}\packages
AppID={{1166B883-FEDE-422B-927C-411EEECB57FF}
Compression=lzma/Ultra
InternalCompressLevel=Ultra
DefaultGroupName={#MyAppName}
AlwaysShowDirOnReadyPage=true
AlwaysShowGroupOnReadyPage=true
LicenseFile={#SourceDir}\LICENSE.txt
OutputBaseFilename={#MyAppName}-{#MyAppVer}-{#Arch}
#if Arch == "win64"
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
#endif
