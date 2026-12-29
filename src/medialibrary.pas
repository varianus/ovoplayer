{
This file is part of OvoPlayer
Copyright (C) 2011 Marco Caselli

OvoPlayer is free software; you can redistribute it and/or
modify it under the terms of the GNU General Public License
as published by the Free Software Foundation; either version 2
of the License, or (at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program; if not, write to the Free Software
Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301, USA.

}
{$I codegen.inc}
{$I ovoplayer.inc}
unit MediaLibrary;

interface

uses
  Classes, SysUtils, DB, sqlite3dyn, sqlite3conn, sqldb, LazLoggerBase, basetag,
  Customsong, extendedinfo, FilesSupport, Generics.Collections;

type

  { TMediaLibrary }
  TMediaLibrary = class;

  { TDirectoryScanner }

  TDirectoryScanner = class(TThread)
  private
    tags: TCommonTags;
    FileList: TStringList;
    Medialibrary: TMediaLibrary;
    CurrentPaths: TStringList;
    CurrSong: string;
    CurrInfo: TFileInfoObject;
    procedure CallBack; register;

  protected
    procedure Execute; override;
  public
    constructor CreateScanner(Paths: TStrings; Owner: TmediaLibrary);
    destructor Destroy; override;
  end;

  RFilterInfo = record
    Count: integer;
    TotalSize: int64;
    TotalTime: int64;
  end;

  TScannedStatus = (ssAdded, ssUpdated, ssRemoved, ssFailed, ssUnModified);

  RScannedItem = record
    Status: TScannedStatus;
    FileName: TFileName;
  end;

  TScanResult = specialize TList<RScannedItem>;

  TScanComplete = procedure(Sender: TObject; Added, Updated, Removed, Failed: integer) of object;

  TMediaLibrary = class
  private
    fDB: TSQLite3Connection;
    FOnScanComplete: TScanComplete;
    FOnScanStart: TNotifyEvent;
    fTR: TSQLTransaction;
    fSong: TSQLQuery;
    fInsertSong: TSQLQuery;
    fUpdateSong: TSQLQuery;
    fUpdateFlag: TSQLQuery;
    fLoadTable: TSQLQuery;
    fWorkQuery: TSQLQuery;
    fScanning: boolean;
    fFullScan: boolean;
    procedure AfterScan;
    procedure BeforeScan;
    procedure EndScan(AObject: TObject);
    function GetDbVersion: integer;
    procedure Insert(Tags: TCommonTags; FileInfo: TFileInfo);
    procedure SetOnScanComplete(const AValue: TScanComplete);
    procedure SetOnScanStart(const AValue: TNotifyEvent);
    procedure SetupDBConnection;
    procedure CheckDBStructure;
    function TagsFromTable(Table: TSQLQuery): TCommonTags;
    procedure UpgradeDBStructure(LoadedDBVersion: integer);
  public
    fAdded, fUpdated, fRemoved, fFailed: integer;
    ScanResult: TScanResult;

    constructor Create;
    destructor Destroy; override;
    procedure Add(Tags: TCommonTags; FileInfo: TFileInfo);
    procedure Scan(paths: TStrings; FullScan: boolean = True);
    procedure RemoveMissing;

    procedure ReadBegin(Filter: string; Order: string);
    function IsEmpty: boolean;
    function ReadItem: TCommonTags;
    function NextItem: boolean;
    function ReadComplete: boolean;
    function FilterInfo(Filter: string): RFilterInfo;
    procedure ReadEnd;
    function FullNameFromID(ID: integer): string;
    function IDFromFullName(FileName: TFileName): integer;
    function FileInfoFromFullName(FileName: TFileName): TFileInfo;
    function FileInfoFromID(ID: integer): TFileInfo;
    function SetSongPlayed(ID: integer): string;
    procedure SetRating(ID: integer; Rating: integer);
    function TagsFromID(ID: integer): TCommonTags;
    function InfoFromID(ID: integer): TExtendedInfo;
    procedure SetFileInfo(ID: integer; Info: TFileInfo);
    procedure AddInfoToSong(ID: integer; ASong: TCustomSong);
    procedure Update(ID: integer; Tags: TCommonTags; FileInfo: TFileInfo);

    property OnScanComplete: TScanComplete read FOnScanComplete write SetOnScanComplete;
    property OnScanStart: TNotifyEvent read FOnScanStart write SetOnScanStart;
  end;


implementation

uses AppConsts, AudioTag, lazfileutils, dateutils;

const
  CURRENTDBVERSION = 5;

  CREATESONGTABLE = 'CREATE TABLE songs ('
    + ' "ID" INTEGER primary key,'
    + ' "Filename" VARCHAR COLLATE NOCASE,'
    + ' "TrackString" VARCHAR COLLATE NOCASE,'
    + ' "Track" INTEGER COLLATE NOCASE,'
    + ' "Title" VARCHAR COLLATE NOCASE,'
    + ' "Album" VARCHAR COLLATE NOCASE,'
    + ' "Artist" VARCHAR COLLATE NOCASE,'
    + ' "AlbumArtist" VARCHAR COLLATE NOCASE,'
    + ' "Genre" VARCHAR COLLATE NOCASE,'
    + ' "year" VARCHAR COLLATE NOCASE,'
    + ' "Duration" INTEGER default 0,'
    + ' "Comment" VARCHAR COLLATE NOCASE,'
    + ' "Playcount" INTEGER,'
    + ' "Rating" INTEGER ,'
    + ' "LastPlay" DATETIME,'
    + ' "Added" DATETIME,'
    + ' "FileSize" INTEGER,'
    + ' "FileDate" DATETIME,'
    + ' "HasImage" BOOLEAN,'
    + ' "elabflag" CHAR(1) COLLATE NOCASE);';

  CREATESONGINDEX1 = 'CREATE INDEX "idx_artist" on songs (Artist ASC);';
  CREATESONGINDEX2 = 'CREATE UNIQUE INDEX "idx_filename" on songs (Filename ASC);';

  CREATESTATUSTABLE1 = 'CREATE TABLE status ('
    + '"Version" INTEGER COLLATE NOCASE'
    + ');';
  CREATESTATUSTABLE2 = ' INSERT INTO status (Version) VALUES(1);';

  UPDATESTATUS = 'UPDATE status SET Version = %d;';

  PRAGMAS_COUNT = 4;
  PRAGMAS: array [1..PRAGMAS_COUNT] of string =
    (
    //            'PRAGMA locking_mode = EXCLUSIVE;',
    'PRAGMA journal_mode = WAL;',
    'PRAGMA synchronous  = NORMAL;',
    'PRAGMA temp_store = MEMORY;',
    'PRAGMA encoding = "UTF-8";'
    );

  FIELDS = ' Filename, TrackString, Track, Title, Album, Artist,'
    + ' AlbumArtist, Genre, year,  Duration,'
    + ' Playcount, Rating, LastPlay, Added, '
    + ' FileSize, FileDate, Comment, HasImage, elabflag';

  INSERTINTOSONG = 'INSERT INTO songs ('
    + FIELDS
    + ' )'
    + ' VALUES ('
    + ' :Filename, :TrackString, :Track, :Title, :Album, :Artist,'
    + ' :AlbumArtist, :Genre, :year, :Duration,'
    + ' :Playcount, :Rating, :LastPlay, :added, '
    + ' :FileSize, :FileDate, :Comment, :HasImage, :elabflag'
    + ' )';

  UPDATESONG = 'update songs'
    + ' set Filename = :Filename'
    + ' ,Track = :Track'
    + ' ,TrackString = :TrackString'
    + ' ,Title = :Title'
    + ' ,Album = :Album'
    + ' ,Artist = :Artist'
    + ' ,AlbumArtist = :AlbumArtist'
    + ' ,Genre = :Genre'
    + ' ,year  = :year'
    + ' ,Duration = :Duration'
    + ' ,FileSize = :FileSize'
    + ' ,FileDate = :FileDate'
    + ' ,Comment = :Comment'
    + ' ,HasImage = :HasImage'
    + ' ,elabflag = :elabflag'
    + ' where ID = :ID';

  UPDATEFILEINFO = 'update songs'
    + ' set '
    + ' FileSize = :FileSize'
    + ' ,FileDate = :FileDate'
    + ' where ID = :ID';

  UPDATEFLAG = 'update songs'
    + ' set elabflag = :elabflag'
    + ' where ID = :ID';


  { TDirectoryScanner }


procedure ExecSQL3(Conn: TSQLite3Connection; const aSQL: string);
var
  SL3Handle: Pointer;
  err_msg: PChar;
  msg: string;
begin
  SL3Handle := Conn.Handle;
  if sqlite3_exec(SL3Handle, @aSQL[1], nil, nil, @err_msg) <> SQLITE_OK then
  begin
    if err_msg <> nil then
    begin
      msg := err_msg;
      sqlite3_free(err_msg);
    end;
    raise Exception.Create('Query failed: ' + msg);
  end;
end;

function MakeScanResult(const AStatus: TScannedStatus; const AFileName: string): RScannedItem; inline;
begin
  Result.Status   := AStatus;
  Result.FileName := AFileName;
end;

constructor TDirectoryScanner.CreateScanner(Paths: TStrings; Owner: TmediaLibrary);
begin
  inherited Create(True);
  Priority     := tpIdle;
  Medialibrary := Owner;
  CurrentPaths := TStringList.Create;
  CurrentPaths.Assign(Paths);
  FreeOnTerminate := True;

end;

destructor TDirectoryScanner.Destroy;
begin

  CurrentPaths.Free;
  inherited Destroy;
end;

procedure TDirectoryScanner.CallBack;
var
  Info: TFileInfo;
begin
  Info := Medialibrary.FileInfoFromFullName(CurrSong);
  CurrInfo.Info.ID := Info.ID;
  CurrInfo.ID := Info.ID;

  if not MediaLibrary.fFullScan and
    (info = CurrInfo.info) then
  begin
    Medialibrary.fDB.ExecuteDirect('update songs set elabflag = null where FileName = ' + QuotedStr(CurrSong));
    exit;
  end;
  try
    tags := AudioTag.ExtractTags(CurrSong);
    if trim(tags.Title) = '' then
      tags.Title := ChangeFileExt(ExtractFileName(CurrSong), '');

    Medialibrary.Add(Tags, CurrInfo.info);
  except
    Medialibrary.ScanResult.Add(MakeScanResult(ssFailed, CurrSong));
  end;
end;

procedure TDirectoryScanner.Execute;
var
  i: integer;
begin
  FileList := TStringList.Create;
  FileList.OwnsObjects := True;

  for i := 0 to CurrentPaths.Count - 1 do
    BuildFileList(IncludeTrailingPathDelimiter(CurrentPaths[i]) + AudioTag.SupportedExtension,
      faAnyFile, FileList, True);

  for I := 0 to FileList.Count - 1 do
  try
    CurrSong := FileList[i];
    CurrInfo := TFileInfoObject(FileList.Objects[i]);
    Synchronize(@Callback);
  except
    DebugLn('Error reading ', FileList[i]);
  end;
  FileList.Free;
end;

{ TMediaLibrary }
procedure TMediaLibrary.SetupDBConnection;
var
  i: integer;
begin
  fDB := TSQLite3Connection.Create(nil);
  fDB.DatabaseName := GetConfigDir + MediaLibraryName;
  fdb.Connected := True;
  for i := 1 to PRAGMAS_COUNT do
    ExecSQL3(fDb, PRAGMAS[i]);

  ftr := TSQLTransaction.Create(nil);
  fTR.DataBase := fDB;

  fTR.Active := True;

end;

function TMediaLibrary.GetDbVersion: integer;
var
  TableList: TStringList;
  tmpQuery: TSQLQuery;
begin
  TableList := TStringList.Create;
  try
    fDB.GetTableNames(TableList, False);
    if TableList.IndexOf('status') < 0 then
    begin
      Result := 1;
      fDB.ExecuteDirect(CREATESTATUSTABLE1);
      fDB.ExecuteDirect(CREATESTATUSTABLE2);
      ftr.CommitRetaining;
    end
    else
    begin
      tmpQuery := TSQLQuery.Create(fDB);
      tmpQuery.DataBase := fDB;
      tmpQuery.Transaction := fTR;
      tmpQuery.SQL.Text := 'SELECT Version FROM status';
      tmpQuery.Open;
      Result := tmpQuery.Fields[0].AsInteger;
      tmpQuery.Free;
    end;
  finally
    TableList.Free;
  end;

end;

procedure TMediaLibrary.CheckDBStructure;
var
  TableList: TStringList;
  LoadedDBVersion: integer;
begin
  TableList := TStringList.Create;
  try
    fDB.GetTableNames(TableList, False);
    if TableList.IndexOf('songs') < 0 then
    begin
      fDB.ExecuteDirect(CREATESONGTABLE);
      fDB.ExecuteDirect(CREATESONGINDEX1);
      fDB.ExecuteDirect(CREATESONGINDEX2);
      fDB.ExecuteDirect(CREATESTATUSTABLE1);
      fDB.ExecuteDirect(CREATESTATUSTABLE2);
      fDB.ExecuteDirect(format(UPDATESTATUS, [CURRENTDBVERSION]));
      ftr.CommitRetaining;
    end;

  finally
    TableList.Free;
  end;

  LoadedDBVersion := GetDbVersion;
  if LoadedDBVersion < CURRENTDBVERSION then
    UpgradeDBStructure(LoadedDBVersion);

end;

procedure TMediaLibrary.UpgradeDBStructure(LoadedDBVersion: integer);
var
  MustUpdate: boolean;
  OffSet: integer;
  tmp: string;
const
  // Carefully test every upgrade statement!!!
  // Exception in this function can give unpredictable results in DB !!!

  ToV2_1 = 'ALTER TABLE songs ADD COLUMN FileSize INTEGER;';
  ToV2_2 = 'ALTER TABLE songs ADD COLUMN FileDate DATETIME;';
  ToV3_1 = 'update songs set added = Julianday(added) + (%0:s) ;';
  ToV3_2 = 'update songs set LastPlay = julianday(LastPlay) + (%0:s) where lastplay is not null;';
  ToV4_1 = 'ALTER TABLE songs ADD COLUMN Comment VARCHAR COLLATE NOCASE;';
  ToV5_1 = 'ALTER TABLE songs ADD COLUMN HasImage BOOLEAN;';

  FORCE_FULL_SCAN = 'update songs set filesize = 0;';
begin

  MustUpdate := False;
  try
    if LoadedDBVersion < 2 then
    begin
      Fdb.ExecuteDirect(Tov2_1);
      Fdb.ExecuteDirect(Tov2_2);
      MustUpdate := True;
    end;

    if LoadedDBVersion < 3 then
    begin
      OffSet := GetLocalTimeOffset;
      if OffSet <> 0 then
      begin
        tmp := Format(ToV3_1, [FloatToStr(-OffSet / (60 * 24) + JulianEpoch, DefaultSQLFormatSettings)]);
        DebugLn(tmp);
        Fdb.ExecuteDirect(tmp);
        tmp := Format(ToV3_2, [FloatToStr(-OffSet / (60 * 24) + JulianEpoch, DefaultSQLFormatSettings)]);
        DebugLn(tmp);
        Fdb.ExecuteDirect(tmp);

      end;
      MustUpdate := True;
    end;


    if LoadedDBVersion < 4 then
    begin
      Fdb.ExecuteDirect(Tov4_1);
      Fdb.ExecuteDirect(FORCE_FULL_SCAN); // next update will need a full scan
      MustUpdate := True;
    end;

    if LoadedDBVersion < 5 then
    begin
      Fdb.ExecuteDirect(Tov5_1);
      Fdb.ExecuteDirect(FORCE_FULL_SCAN); // next update will need a full scan
      MustUpdate := True;
    end;


    if MustUpdate then
      fDB.ExecuteDirect(format(UPDATESTATUS, [CURRENTDBVERSION]));

  except
    on e: Exception do
      DebugLn(e.Message);
  end;

end;

constructor TMediaLibrary.Create;
begin
  fScanning := True;
  SetupDBConnection;
  CheckDBStructure;

  fSong := TSQLQuery.Create(fDB);
  fInsertSong := TSQLQuery.Create(fDB);
  fUpdateSong := TSQLQuery.Create(fDB);
  fUpdateFlag := TSQLQuery.Create(fDB);

  fSong.DataBase    := fDB;
  fSong.Transaction := fTR;

  fInsertSong.DataBase    := fDB;
  fInsertSong.Transaction := fTR;

  fUpdateSong.DataBase    := fDB;
  fUpdateSong.Transaction := fTR;

  fUpdateFlag.DataBase    := fDB;
  fUpdateFlag.Transaction := fTR;

  fSong.SQL.Text := 'Select ID, ' + FIELDS + ' from songs';

  fInsertSong.ParseSQL := False;
  fInsertSong.SQL.Text := INSERTINTOSONG;
  fInsertSong.Prepare;

  fUpdateSong.ParseSQL := False;
  fUpdateSong.SQL.Text := UPDATESONG;
  fUpdateSong.Prepare;

  fUpdateFlag.ParseSQL := False;
  fUpdateFlag.SQL.Text := UPDATEFLAG;
  fUpdateFlag.Prepare;
  fSong.Open;

  fSong.FieldByName('ID').ProviderFlags := fSong.FieldByName('ID').ProviderFlags + [pfInKey];
  fSong.FieldByName('Filename').ProviderFlags := fSong.FieldByName('Filename').ProviderFlags + [pfInKey];
  fSong.UpdateMode := upWhereKeyOnly;

  fWorkQuery := TSQLQuery.Create(fDB);
  fWorkQuery.DataBase := fDB;
  fWorkQuery.Transaction := fTR;

  fLoadTable := nil;

  fScanning  := False;
  ScanResult := nil;

end;

destructor TMediaLibrary.Destroy;
begin
  FreeAndNil(ScanResult);
  FreeAndNil(fSong);
  FreeAndNil(fInsertSong);
  FreeAndNil(fUpdateSong);
  FreeAndNil(fLoadTable);
  FreeAndNil(fWorkQuery);
  ftr.Commit;
  fDB.Transaction := nil;
  fDB.Connected   := False;
  fTR.Free;
  fDB.Free;
  inherited Destroy;
end;

procedure TMediaLibrary.Update(ID: integer; Tags: TCommonTags; FileInfo: TFileInfo);
begin

  fUpdateSong.Params.ParamByName('ID').AsInteger      := ID;
  fUpdateSong.Params.ParamByName('Filename').AsString := (Tags.FileName);
  fUpdateSong.Params.ParamByName('TrackString').AsString := Tags.TrackString;
  fUpdateSong.Params.ParamByName('Track').AsInteger   := Tags.Track;
  fUpdateSong.Params.ParamByName('Title').AsString    := (Tags.Title);
  fUpdateSong.Params.ParamByName('Album').AsString    := (Tags.Album);
  fUpdateSong.Params.ParamByName('Artist').AsString   := (Tags.Artist);
  fUpdateSong.Params.ParamByName('AlbumArtist').AsString := (Tags.AlbumArtist);
  fUpdateSong.Params.ParamByName('Genre').AsString    := Tags.Genre;
  fUpdateSong.Params.ParamByName('year').AsString     := Tags.Year;
  fUpdateSong.Params.ParamByName('Duration').AsInteger := Tags.Duration;
  fUpdateSong.Params.ParamByName('FileDate').AsFloat  := FileInfo.ModifyDate;
  fUpdateSong.Params.ParamByName('FileSize').AsLargeint := FileInfo.Size;
  fUpdateSong.Params.ParamByName('Comment').AsString  := Tags.Comment;
  fUpdateSong.Params.ParamByName('HasImage').AsBoolean := Tags.HasImage;

  fUpdateSong.Params.ParamByName('elabflag').Clear;
  fUpdateSong.ExecSQL;
  fTR.CommitRetaining;
end;

procedure TMediaLibrary.Insert(Tags: TCommonTags; FileInfo: TFileInfo);
begin

  fInsertSong.Params.ParamByName('Filename').AsString  := (Tags.FileName);
  fInsertSong.Params.ParamByName('TrackString').AsString := (Tags.TrackString);
  fInsertSong.Params.ParamByName('Track').AsInteger    := Tags.Track;
  fInsertSong.Params.ParamByName('Title').AsString     := (Tags.Title);
  FinsertSong.Params.ParamByName('Album').AsString     := (Tags.Album);
  FinsertSong.Params.ParamByName('Artist').AsString    := (Tags.Artist);
  FinsertSong.Params.ParamByName('AlbumArtist').AsString := (Tags.AlbumArtist);
  FinsertSong.Params.ParamByName('Genre').AsString     := (Tags.Genre);
  FinsertSong.Params.ParamByName('year').AsString      := (Tags.Year);
  FinsertSong.Params.ParamByName('Duration').AsInteger := Tags.Duration;
  FinsertSong.Params.ParamByName('FileDate').AsFloat   := FileInfo.ModifyDate;
  FinsertSong.Params.ParamByName('FileSize').AsLargeint := FileInfo.Size;
  FinsertSong.Params.ParamByName('Comment').AsString   := Tags.Comment;
  FinsertSong.Params.ParamByName('HasImage').AsBoolean := Tags.HasImage;
  FinsertSong.Params.ParamByName('elabflag').Clear;
  FinsertSong.Params.ParamByName('PlayCount').AsInteger := 0;
  FinsertSong.Params.ParamByName('added').AsFloat := Now;
  FinsertSong.ExecSQL;
  fTR.CommitRetaining;
end;


procedure TMediaLibrary.Add(Tags: TCommonTags; FileInfo: TFileInfo);
var
  wrkSong: TSQLQuery;
  tmpTags: TCommonTags;
begin
  if FileInfo.ID <> -1 then
  begin
    tmpTags := TagsFromID(FileInfo.ID);
    Tags.ID := FileInfo.ID;
    if Tags = tmpTags then
    begin
      SetFileInfo(FileInfo.Id, FileInfo);
      fUpdateFlag.Params.ParamByName('elabflag').Clear;
      fUpdateFlag.Params.ParamByName('ID').AsInteger := FileInfo.ID;
      fUpdateFlag.ExecSQL;
      exit;
    end;

    Update(FileInfo.ID, Tags, FileInfo);
    ScanResult.Add(MakeScanResult(ssUpdated, Tags.FileName));
    Inc(fUpdated);
    exit;
  end
  else
  begin
    Insert(Tags, FileInfo);
    ScanResult.Add(MakeScanResult(ssAdded, Tags.FileName));
    Inc(fAdded);
  end;

end;

procedure TMediaLibrary.EndScan(AObject: TObject);
begin

  AfterScan;

  if Assigned(FOnScanComplete) then
    FOnScanComplete(Self, fAdded, fUpdated, fRemoved, fFailed);

  fScanning := False;
end;

procedure TMediaLibrary.SetOnScanComplete(const AValue: TScanComplete);
begin
  if FOnScanComplete = AValue then
    exit;
  FOnScanComplete := AValue;
end;

procedure TMediaLibrary.SetOnScanStart(const AValue: TNotifyEvent);
begin
  if FOnScanStart = AValue then
    exit;
  FOnScanStart := AValue;
end;

procedure TMediaLibrary.BeforeScan;
begin
  fDB.ExecuteDirect('update songs set elabflag = ''S''');
  if not Assigned(ScanResult) then
    ScanResult := TScanResult.Create;
  ScanResult.Clear;
end;

procedure TMediaLibrary.AfterScan;
var
  qtmp: TSQLQuery;
begin
  fRemoved := 0;
  qtmp     := TSQLQuery.Create(fDB);
  try
    qtmp.DataBase := fDB;
    qtmp.SQL.Text := 'SELECT FILENAME from songs where elabflag = ''S''';
    qtmp.Open;
    while not qtmp.EOF do
    begin
      ScanResult.Add(MakeScanResult(ssRemoved, qtmp.Fields[0].AsString));
      qtmp.Next;
    end;

    qtmp.Close;
    qtmp.SQL.Text := 'DELETE from songs where elabflag = ''S''';
    qtmp.ExecSQL;

    fRemoved := qtmp.RowsAffected;
  finally
    qtmp.Free;
    fTR.CommitRetaining;
  end;

end;

procedure TMediaLibrary.Scan(paths: TStrings; FullScan: boolean = True);
var
  Scanner: TDirectoryScanner;
begin
  if fScanning then
    exit;

  fScanning := True;
  fFullScan := FullScan;

  fAdded   := 0;
  fFailed  := 0;
  fUpdated := 0;
  if Assigned(FOnScanStart) then
    FOnScanStart(self);
  BeforeScan;
  Scanner := TDirectoryScanner.CreateScanner(Paths, self);
  Scanner.OnTerminate := @EndScan;
  Scanner.Start;
end;

procedure TMediaLibrary.RemoveMissing;
var
  qtmp: TSQLQuery;
  Tags: TcommonTags;
begin
  fAdded   := 0;
  fFailed  := 0;
  fUpdated := 0;

  qtmp := TSQLQuery.Create(fDB);
  try
    if Assigned(FOnScanStart) then
      FOnScanStart(self);

    ReadBegin('', '');

    qtmp.DataBase := fDB;
    qtmp.SQL.Add('update songs set elabflag = ''S'' where id = :id');

    while not ReadComplete do
    begin
      Tags := ReadItem;
      if not FileExistsUTF8(Tags.Filename) then
      begin
        qtmp.Params.Items[0].AsInteger := Tags.ID;
        qtmp.ExecSQL;
      end;
      NextItem;
    end;
    ReadEnd;
    AfterScan;

  finally
    qtmp.Free;
  end;
  fTR.CommitRetaining;
  if Assigned(FOnScanComplete) then
    FOnScanComplete(Self, 0, 0, fRemoved, 0);

end;

procedure TMediaLibrary.ReadBegin(Filter: string; Order: string);
begin
  if not Assigned(fLoadTable) then
    fLoadTable := TSQLQuery.Create(fDB)
  else
    fLoadTable.Close;

  fLoadTable.DataBase    := fDB;
  fLoadTable.Transaction := fTR;
  fLoadTable.SQL.Text    := 'Select * from songs';
  if filter <> '' then
    fLoadTable.SQL.Add('where ' + filter);

  if order <> '' then
    fLoadTable.SQL.Add('order by ' + Order);

  fLoadTable.Open;
  fLoadTable.First;

end;

function TMediaLibrary.IsEmpty: boolean;
begin
  fWorkQuery.Close;
  fWorkQuery.SQL.Text := 'SELECT 1 FROM songs limit 1';
  fWorkQuery.Open;
  Result := fWorkQuery.EOF;
  fWorkQuery.Close;

end;

function TMediaLibrary.ReadItem: TCommonTags;
begin
  Result := TagsFromTable(fLoadTable);
end;

function TMediaLibrary.TagsFromTable(Table: TSQLQuery): TCommonTags;
begin
  Result.ID      := Table.FieldByName('ID').AsInteger;
  Result.FileName := (Table.FieldByName('Filename').AsString);
  Result.Track   := Table.FieldByName('Track').AsInteger;
  Result.TrackString := (Table.FieldByName('TrackString').AsString);
  Result.Title   := (Table.FieldByName('Title').AsString);
  Result.Album   := (Table.FieldByName('Album').AsString);
  Result.AlbumArtist := (Table.FieldByName('AlbumArtist').AsString);
  Result.Artist  := (Table.FieldByName('Artist').AsString);
  Result.Genre   := (Table.FieldByName('Genre').AsString);
  Result.Year    := (Table.FieldByName('year').AsString);
  Result.Duration := Table.FieldByName('Duration').AsInteger;
  Result.Comment := (Table.FieldByName('Comment').AsString);
  Result.HasImage := (Table.FieldByName('HasImage').AsBoolean);

end;

function TMediaLibrary.NextItem: boolean;
begin
  Result := False;
  if fLoadTable.EOF then
    exit;
  fLoadTable.Next;
  Result := fLoadTable.EOF;
end;

function TMediaLibrary.ReadComplete: boolean;
begin
  Result := fLoadTable.EOF;
end;

function TMediaLibrary.FilterInfo(Filter: string): RFilterInfo;
begin

  fWorkQuery.Close;
  fWorkQuery.SQL.Text := 'SELECT count(*), Sum(FileSize), Sum(Duration) FROM songs';
  if Filter <> EmptyStr then
    fWorkQuery.SQL.Add(' where ' + Filter);
  fWorkQuery.Open;
  Result.Count := (fWorkQuery.Fields[0].AsInteger);
  if Result.Count > 0 then
  begin
    Result.TotalSize := (fWorkQuery.Fields[1].AsLargeInt);
    Result.TotalTime := (fWorkQuery.Fields[2].AsLargeInt);
  end
  else
  begin
    Result.TotalSize := 0;
    Result.TotalTime := 0;
  end;

  fWorkQuery.Close;

end;

procedure TMediaLibrary.ReadEnd;
begin
  fLoadTable.Close;
end;

function TMediaLibrary.FullNameFromID(ID: integer): string;
begin
  fWorkQuery.Close;
  fWorkQuery.SQL.Text := 'select filename from songs where id =' + IntToStr(ID);
  fWorkQuery.Open;
  if fWorkQuery.EOF then
    Result := ''
  else
    Result := (fWorkQuery.Fields[0].AsString);
  fWorkQuery.Close;
end;

function TMediaLibrary.IDFromFullName(FileName: TFileName): integer;
begin
  fWorkQuery.Close;
  fWorkQuery.SQL.Text := 'select ID from songs where filename =' + quotedstr((FileName));
  fWorkQuery.Open;
  if not fWorkQuery.EOF then
    Result := fWorkQuery.Fields[0].AsInteger
  else
    Result := -1;
  fWorkQuery.Close;

end;

function TMediaLibrary.FileInfoFromFullName(FileName: TFileName): TFileInfo;
begin
  fWorkQuery.Close;
  fWorkQuery.SQL.Text := 'select ID, FileSize, FileDate  from songs where filename =' + quotedstr((FileName));
  fWorkQuery.Open;
  if not fWorkQuery.EOF then
  begin
    Result.ID   := fWorkQuery.Fields[0].AsInteger;
    Result.Size := fWorkQuery.Fields[1].AsLargeInt;
    Result.ModifyDate := fWorkQuery.Fields[2].AsFloat;
  end
  else
    begin
      Result.ID := -1;
      Result.Size := -1;

    end;
  fWorkQuery.Close;

end;

function TMediaLibrary.FileInfoFromID(ID: integer): TFileInfo;
begin
  fWorkQuery.Close;
  fWorkQuery.SQL.Text := 'select FileSize, FileDate  from songs where id =' + IntToStr(id);
  fWorkQuery.Open;
  if not fWorkQuery.EOF then
  begin
    Result.Size := fWorkQuery.Fields[0].AsLargeInt;
    Result.ModifyDate := fWorkQuery.Fields[1].AsFloat;
    Result.Id   := ID;
  end
  else
    Result.Size := -1;
  fWorkQuery.Close;

end;

function TMediaLibrary.SetSongPlayed(ID: integer): string;
begin
  fWorkQuery.Close;

  fWorkQuery.SQL.Text := 'update songs set '
    + '  Playcount = Playcount + 1'
    + ' ,lastplay = ' + FloatToStr(now, DefaultSQLFormatSettings)
    + ' where id =' + IntToStr(ID);
  fWorkQuery.ExecSQL;
  Result := '';
  fWorkQuery.Close;
  fTR.CommitRetaining;
end;

procedure TMediaLibrary.SetRating(ID: integer; Rating: integer);
begin
  if id = -1 then
    exit;
  fWorkQuery.Close;

  fWorkQuery.SQL.Text := 'update songs set '
    + ' Rating = ' + IntToStr(rating)
    + ' where id =' + IntToStr(ID);
  fWorkQuery.ExecSQL;
  fWorkQuery.Close;
  fTR.CommitRetaining;

end;

function TMediaLibrary.TagsFromID(ID: integer): TCommonTags;
begin
  fWorkQuery.Close;
  fWorkQuery.SQL.Text := 'select * from songs where id =' + IntToStr(ID);
  fWorkQuery.Open;
  if fWorkQuery.EOF then
    Result.ID := -1
  else
    Result    := TagsFromTable(fWorkQuery);

  fWorkQuery.Close;
end;

function TMediaLibrary.InfoFromID(ID: integer): TExtendedInfo;
begin
  fWorkQuery.Close;
  fWorkQuery.SQL.Text := 'select PlayCount, Added, LastPlay, Rating' +
    ' from songs where id =' + IntToStr(ID);
  fWorkQuery.Open;

  Result := TExtendedInfo.Create;

  if fWorkQuery.EOF then
  begin
    Result.Id := -1;
    Result.PlayCount := -1;
  end
  else
  begin
    Result.Id     := ID;
    Result.PlayCount := fWorkQuery.Fields[0].AsInteger;
    Result.Added  := fWorkQuery.Fields[1].AsFloat;
    Result.LastPlay := fWorkQuery.Fields[2].AsFloat;
    Result.Rating := fWorkQuery.Fields[3].AsInteger;
  end;

  fWorkQuery.Close;

end;

procedure TMediaLibrary.SetFileInfo(ID: integer; Info: TFileInfo);
begin

  fWorkQuery.Close;
  fWorkQuery.SQL.Text := UPDATEFILEINFO;
  fWorkQuery.Params.ParamByName('ID').AsInteger := ID;
  fWorkQuery.Params.ParamByName('FileDate').AsFloat := Info.ModifyDate;
  fWorkQuery.Params.ParamByName('FileSize').AsLargeint := Info.Size;
  fWorkQuery.ExecSQL;

end;

procedure TMediaLibrary.AddInfoToSong(ID: integer; ASong: TCustomSong);
var
  extendedinfo: TExtendedInfo;
begin
  extendedinfo := InfoFromID(Id);
  try
    ASong.Id     := ExtendedInfo.Id;
    ASong.Added  := ExtendedInfo.Added;
    ASong.LastPlay := ExtendedInfo.LastPlay;
    ASong.Rating := ExtendedInfo.Rating;
  finally
    ExtendedInfo.Free;
  end;
end;

initialization
  {$IFDEF LINUX}
  sqlite3dyn.SQLiteDefaultLibrary := 'libsqlite3.so.0';
  {$ENDIF}
end.
