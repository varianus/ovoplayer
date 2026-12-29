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

{ This unit is mostly a pascal port of mpris-interface.c
  from gnome-player project, updated to use a dedicated
  DBus worker thread instead of dbus-glib so it works with
  GTK2, GTK3, Qt5 and Qt6 on both X11 and native Wayland.
}

{$I codegen.inc}
{$I ovoplayer.inc}
unit mpris2;

interface

uses
  Classes, SysUtils, BaseUnix,
  DBUS, ctypes, BaseTypes, coreinterfaces, netsupport;

type
  TMpris2 = class;

  { TMprisThread }

  TMprisThread = class(TThread)
  private
    FOwner: TMpris2;
    FConnection: PDBusConnection;
    procedure DrainOutgoing;
  protected
    procedure Execute; override;
  public
    constructor Create(AOwner: TMpris2; AConnection: PDBusConnection);
  end;

  { TMpris2 }

  TMpris2 = class(TInterfacedObject, IObserver)
  private
    mpris_connection: PDBusConnection;
    fBackEnd: IBackEnd;
    FThread: TMprisThread;
    FLock: TRTLCriticalSection;
    FPendingMessages: TFPList;
    FOutgoingMessages: TFPList;
    FWakePipe: TFilDes;
    FActive: Boolean;
    function OpenWakePipe: Boolean;
    procedure CloseWakePipe;
    procedure WakeThread;
    procedure DrainWakePipe;
    procedure QueueOutgoing(AMessage: PDBusMessage);
    procedure EnqueueMessage(AMessage: PDBusMessage);
    procedure DrainQueue;
    procedure HandleMessage(AMessage: PDBusMessage);
    procedure HandleGetAll(AMessage: PDBusMessage);
    procedure HandleGet(AMessage: PDBusMessage);
    procedure HandleSet(AMessage: PDBusMessage);
    procedure AppendRootProperties(DictIter: PDBusMessageIter);
    procedure AppendPlayerProperties(DictIter: PDBusMessageIter);
    procedure SendEmptyReply(AMessage: PDBusMessage);
    procedure SendErrorReply(AMessage: PDBusMessage; AErrorName, AErrorText: PChar);
    procedure mpris_send_signal_Seeked;
    procedure mpris_send_signal_Updated_Metadata;
    procedure mpris_send_signal_VolumeChanged;
  public
    function Activate(BackEnd: IBackEnd): Boolean;
    procedure DeActivate;
    procedure UpdateProperty(Kind: TChangedProperty);

    constructor Create;
    destructor Destroy; override;
  end;

implementation

uses
  LazLoggerBase, AppConsts, BaseTag, uMain, URIParser, netprotocol;

const
  MyTrue: dword = 1;
  MyFalse: dword = 0;

  MPRIS_PATH = '/org/mpris/MediaPlayer2';
  BUS_NAME = 'org.mpris.MediaPlayer2.ovoplayer';

  MATCH_MPRIS_ROOT = 'type=''signal'',interface=''org.mpris.MediaPlayer2''';
  MATCH_MPRIS_PLAYER = 'type=''signal'',interface=''org.mpris.MediaPlayer2.Player''';

  DBUS_ERR_INVALID_ARGS = 'org.freedesktop.DBus.Error.InvalidArgs';

  //jcf:format=off
  Introspect_xml = '<!DOCTYPE node PUBLIC "-//freedesktop//DTD D-BUS Object Introspection 1.0//EN" "http://www.freedesktop.org/standards/dbus/1.0/introspect.dtd">'
           +#10+'<node>'
           +#10+'	<interface name="org.freedesktop.DBus.Introspectable">'
           +#10+'		<method name="Introspect">'
           +#10+'			<arg name="data" direction="out" type="s"/>'
           +#10+'		</method>'
           +#10+'	</interface>'
           +#10+'	<interface name="org.freedesktop.DBus.Properties">'
           +#10+'		<method name="Get">'
           +#10+'			<arg name="interface" direction="in" type="s"/>'
           +#10+'			<arg name="property" direction="in" type="s"/>'
           +#10+'			<arg name="value" direction="out" type="v"/>'
           +#10+'		</method>'
           +#10+'		<method name="GetAll">'
           +#10+'			<arg name="interface" direction="in" type="s"/>'
           +#10+'			<arg name="properties" direction="out" type="a{sv}"/>'
           +#10+'		</method>'
           +#10+'		<method name="Set">'
           +#10+'			<arg name="interface" direction="in" type="s"/>'
           +#10+'			<arg name="property" direction="in" type="s"/>'
           +#10+'			<arg name="value" direction="in" type="v"/>'
           +#10+'		</method>'
           +#10+'		<signal name="PropertiesChanged">'
           +#10+'			<arg name="interface_name" type="s"/>'
           +#10+'			<arg name="changed_properties" type="a{sv}"/>'
           +#10+'			<arg name="invalidated_properties" type="as"/>'
           +#10+'		</signal>'
           +#10+'	</interface>'
           +#10+'	<interface name="org.mpris.MediaPlayer2">'
           +#10+'		<method name="Raise"/>'
           +#10+'		<method name="Quit"/>'
           +#10+'		<property name="CanQuit" type="b" access="read"/>'
           +#10+'		<property name="CanSetFullscreen" type="b" access="read"/>'
           +#10+'		<property name="Fullscreen" type="b" access="read"/>'
           +#10+'		<property name="CanRaise" type="b" access="read"/>'
           +#10+'		<property name="HasTrackList" type="b" access="read"/>'
           +#10+'		<property name="Identity" type="s" access="read"/>'
           +#10+'		<property name="DesktopEntry" type="s" access="read"/>'
           +#10+'		<property name="SupportedUriSchemes" type="as" access="read"/>'
           +#10+'		<property name="SupportedMimeTypes" type="as" access="read"/>'
           +#10+'	</interface>'
           +#10+'	<interface name="org.mpris.MediaPlayer2.Player">'
           +#10+'		<method name="Next"/>'
           +#10+'		<method name="Previous"/>'
           +#10+'		<method name="Pause"/>'
           +#10+'		<method name="PlayPause"/>'
           +#10+'		<method name="Stop"/>'
           +#10+'		<method name="Play"/>'
           +#10+'		<method name="Seek">'
           +#10+'			<arg direction="in" name="Offset" type="x"/>'
           +#10+'		</method>'
           +#10+'		<method name="SetPosition">'
           +#10+'			<arg direction="in" name="TrackId" type="o"/>'
           +#10+'			<arg direction="in" name="Position" type="x"/>'
           +#10+'		</method>'
           +#10+'		<method name="OpenUri">'
           +#10+'			<arg direction="in" name="Uri" type="s"/>'
           +#10+'		</method>'
           +#10+'		<signal name="Seeked">'
           +#10+'			<arg name="Position" type="x"/>'
           +#10+'		</signal>'
           +#10+'		<property name="PlaybackStatus" type="s" access="read"/>'
           +#10+'		<property name="Rate" type="d" access="read"/>'
           +#10+'		<property name="Metadata" type="a{sv}" access="read"/>'
           +#10+'		<property name="Volume" type="d" access="readwrite"/>'
           +#10+'		<property name="Position" type="x" access="read"/>'
           +#10+'		<property name="MinimumRate" type="d" access="read"/>'
           +#10+'		<property name="MaximumRate" type="d" access="read"/>'
           +#10+'		<property name="CanGoNext" type="b" access="read"/>'
           +#10+'		<property name="CanGoPrevious" type="b" access="read"/>'
           +#10+'		<property name="CanPlay" type="b" access="read"/>'
           +#10+'		<property name="CanPause" type="b" access="read"/>'
           +#10+'		<property name="CanSeek" type="b" access="read"/>'
           +#10+'		<property name="CanControl" type="b" access="read"/>'
           +#10+'	</interface>'
           +#10+'</node>';
  //jcf:format=on

function PlaybackStatusStr(AStatus: TEngineState): string;
begin
  case AStatus of
    engine_play: Result := 'Playing';
    engine_pause: Result := 'Paused';
  else
    Result := 'Stopped';
  end;
end;

procedure AppendVariantBool(ParentIter: PDBusMessageIter; AValue: Boolean);
var
  SubIter: DBusMessageIter;
  BVal: dword;
begin
  if AValue then
    BVal := MyTrue
  else
    BVal := MyFalse;
  dbus_message_iter_open_container(ParentIter, DBUS_TYPE_VARIANT, 'b', @SubIter);
  dbus_message_iter_append_basic(@SubIter, DBUS_TYPE_BOOLEAN, @BVal);
  dbus_message_iter_close_container(ParentIter, @SubIter);
end;

procedure AppendVariantString(ParentIter: PDBusMessageIter; const AValue: string);
var
  SubIter: DBusMessageIter;
  SVal: PChar;
begin
  SVal := PChar(AValue);
  dbus_message_iter_open_container(ParentIter, DBUS_TYPE_VARIANT, 's', @SubIter);
  dbus_message_iter_append_basic(@SubIter, DBUS_TYPE_STRING, @SVal);
  dbus_message_iter_close_container(ParentIter, @SubIter);
end;

procedure AppendVariantObjectPath(ParentIter: PDBusMessageIter; const AValue: string);
var
  SubIter: DBusMessageIter;
  SVal: PChar;
begin
  SVal := PChar(AValue);
  dbus_message_iter_open_container(ParentIter, DBUS_TYPE_VARIANT, 'o', @SubIter);
  dbus_message_iter_append_basic(@SubIter, DBUS_TYPE_OBJECT_PATH, @SVal);
  dbus_message_iter_close_container(ParentIter, @SubIter);
end;

procedure AppendVariantInt32(ParentIter: PDBusMessageIter; AValue: cint32);
var
  SubIter: DBusMessageIter;
begin
  dbus_message_iter_open_container(ParentIter, DBUS_TYPE_VARIANT, 'i', @SubIter);
  dbus_message_iter_append_basic(@SubIter, DBUS_TYPE_INT32, @AValue);
  dbus_message_iter_close_container(ParentIter, @SubIter);
end;

procedure AppendVariantInt64(ParentIter: PDBusMessageIter; AValue: Int64);
var
  SubIter: DBusMessageIter;
begin
  dbus_message_iter_open_container(ParentIter, DBUS_TYPE_VARIANT, 'x', @SubIter);
  dbus_message_iter_append_basic(@SubIter, DBUS_TYPE_INT64, @AValue);
  dbus_message_iter_close_container(ParentIter, @SubIter);
end;

procedure AppendVariantDouble(ParentIter: PDBusMessageIter; AValue: Double);
var
  SubIter: DBusMessageIter;
begin
  dbus_message_iter_open_container(ParentIter, DBUS_TYPE_VARIANT, 'd', @SubIter);
  dbus_message_iter_append_basic(@SubIter, DBUS_TYPE_DOUBLE, @AValue);
  dbus_message_iter_close_container(ParentIter, @SubIter);
end;

procedure AppendVariantSingleStringArray(ParentIter: PDBusMessageIter; const AValue: string);
var
  VarIter, ArrIter: DBusMessageIter;
  SVal: PChar;
begin
  SVal := PChar(AValue);
  dbus_message_iter_open_container(ParentIter, DBUS_TYPE_VARIANT, 'as', @VarIter);
  dbus_message_iter_open_container(@VarIter, DBUS_TYPE_ARRAY, 's', @ArrIter);
  dbus_message_iter_append_basic(@ArrIter, DBUS_TYPE_STRING, @SVal);
  dbus_message_iter_close_container(@VarIter, @ArrIter);
  dbus_message_iter_close_container(ParentIter, @VarIter);
end;

procedure AppendVariantSupportedUriSchemes(ParentIter: PDBusMessageIter);
const
  Schemes: array[0..2] of PChar = ('file', 'http', 'https');
var
  VarIter, ArrIter: DBusMessageIter;
  I: Integer;
  SVal: PChar;
begin
  dbus_message_iter_open_container(ParentIter, DBUS_TYPE_VARIANT, 'as', @VarIter);
  dbus_message_iter_open_container(@VarIter, DBUS_TYPE_ARRAY, 's', @ArrIter);
  for I := Low(Schemes) to High(Schemes) do
  begin
    SVal := Schemes[I];
    dbus_message_iter_append_basic(@ArrIter, DBUS_TYPE_STRING, @SVal);
  end;
  dbus_message_iter_close_container(@VarIter, @ArrIter);
  dbus_message_iter_close_container(ParentIter, @VarIter);
end;

procedure AppendVariantSupportedMimeTypes(ParentIter: PDBusMessageIter);
var
  VarIter, ArrIter: DBusMessageIter;
  I: Integer;
  Tmp: string;
  SVal: PChar;
begin
  dbus_message_iter_open_container(ParentIter, DBUS_TYPE_VARIANT, 'as', @VarIter);
  dbus_message_iter_open_container(@VarIter, DBUS_TYPE_ARRAY, 's', @ArrIter);
  for I := 0 to MAX_MIMETYPE - 1 do
  begin
    Tmp := mimetypes[I];
    SVal := PChar(Tmp);
    dbus_message_iter_append_basic(@ArrIter, DBUS_TYPE_STRING, @SVal);
  end;
  dbus_message_iter_close_container(@VarIter, @ArrIter);
  dbus_message_iter_close_container(ParentIter, @VarIter);
end;

procedure AppendDictBool(DictIter: PDBusMessageIter; AKey: PChar; AValue: Boolean);
var
  EntryIter: DBusMessageIter;
begin
  dbus_message_iter_open_container(DictIter, DBUS_TYPE_DICT_ENTRY, nil, @EntryIter);
  dbus_message_iter_append_basic(@EntryIter, DBUS_TYPE_STRING, @AKey);
  AppendVariantBool(@EntryIter, AValue);
  dbus_message_iter_close_container(DictIter, @EntryIter);
end;

procedure AppendDictString(DictIter: PDBusMessageIter; AKey: PChar; const AValue: string);
var
  EntryIter: DBusMessageIter;
begin
  dbus_message_iter_open_container(DictIter, DBUS_TYPE_DICT_ENTRY, nil, @EntryIter);
  dbus_message_iter_append_basic(@EntryIter, DBUS_TYPE_STRING, @AKey);
  AppendVariantString(@EntryIter, AValue);
  dbus_message_iter_close_container(DictIter, @EntryIter);
end;

procedure AppendDictObjectPath(DictIter: PDBusMessageIter; AKey: PChar; const AValue: string);
var
  EntryIter: DBusMessageIter;
begin
  dbus_message_iter_open_container(DictIter, DBUS_TYPE_DICT_ENTRY, nil, @EntryIter);
  dbus_message_iter_append_basic(@EntryIter, DBUS_TYPE_STRING, @AKey);
  AppendVariantObjectPath(@EntryIter, AValue);
  dbus_message_iter_close_container(DictIter, @EntryIter);
end;

procedure AppendDictInt32(DictIter: PDBusMessageIter; AKey: PChar; AValue: cint32);
var
  EntryIter: DBusMessageIter;
begin
  dbus_message_iter_open_container(DictIter, DBUS_TYPE_DICT_ENTRY, nil, @EntryIter);
  dbus_message_iter_append_basic(@EntryIter, DBUS_TYPE_STRING, @AKey);
  AppendVariantInt32(@EntryIter, AValue);
  dbus_message_iter_close_container(DictIter, @EntryIter);
end;

procedure AppendDictInt64(DictIter: PDBusMessageIter; AKey: PChar; AValue: Int64);
var
  EntryIter: DBusMessageIter;
begin
  dbus_message_iter_open_container(DictIter, DBUS_TYPE_DICT_ENTRY, nil, @EntryIter);
  dbus_message_iter_append_basic(@EntryIter, DBUS_TYPE_STRING, @AKey);
  AppendVariantInt64(@EntryIter, AValue);
  dbus_message_iter_close_container(DictIter, @EntryIter);
end;

procedure AppendDictDouble(DictIter: PDBusMessageIter; AKey: PChar; AValue: Double);
var
  EntryIter: DBusMessageIter;
begin
  dbus_message_iter_open_container(DictIter, DBUS_TYPE_DICT_ENTRY, nil, @EntryIter);
  dbus_message_iter_append_basic(@EntryIter, DBUS_TYPE_STRING, @AKey);
  AppendVariantDouble(@EntryIter, AValue);
  dbus_message_iter_close_container(DictIter, @EntryIter);
end;

procedure AppendDictSingleStringArray(DictIter: PDBusMessageIter; AKey: PChar; const AValue: string);
var
  EntryIter: DBusMessageIter;
begin
  dbus_message_iter_open_container(DictIter, DBUS_TYPE_DICT_ENTRY, nil, @EntryIter);
  dbus_message_iter_append_basic(@EntryIter, DBUS_TYPE_STRING, @AKey);
  AppendVariantSingleStringArray(@EntryIter, AValue);
  dbus_message_iter_close_container(DictIter, @EntryIter);
end;

procedure append_metadata_array(MessageIter: PDBusMessageIter; BackEnd: IBackEnd);
var
  VarIter, DictIter: DBusMessageIter;
  Tags: TCommonTags;
  TrackNum: Integer;
  TrackIdStr, UrlStr, CoverUrl, ArtistStr, AlbumStr: string;
begin
  Tags := BackEnd.GetMetadata;

  dbus_message_iter_open_container(MessageIter, DBUS_TYPE_VARIANT, 'a{sv}', @VarIter);
  dbus_message_iter_open_container(@VarIter, DBUS_TYPE_ARRAY, '{sv}', @DictIter);

  // Duration is in milliseconds (* 1000 -> microseconds).
  AppendDictInt64(@DictIter, 'mpris:length', Int64(Tags.Duration) * 1000);

  // D-Bus object paths cannot contain '-'.
  TrackNum := Tags.Track;
  if TrackNum < 0 then
    TrackNum := 0;
  TrackIdStr := '/org/mpris/MediaPlayer2/Track/' + IntToStr(TrackNum);
  AppendDictObjectPath(@DictIter, 'mpris:trackid', TrackIdStr);

  if Tags.FileName <> '' then
  begin
    if Pos('://', Tags.FileName) > 0 then
      UrlStr := Tags.FileName
    else
      UrlStr := FilenameToURI(Tags.FileName);
    AppendDictString(@DictIter, 'xesam:url', UrlStr);
  end;

  AppendDictString(@DictIter, 'xesam:title', Tags.Title);

  if Tags.Artist = '' then
    ArtistStr := 'Unknown Artist'
  else
    ArtistStr := Tags.Artist;
  AppendDictSingleStringArray(@DictIter, 'xesam:artist', ArtistStr);

  CoverUrl := BackEnd.GetCoverURL;
  if CoverUrl <> '' then
    AppendDictString(@DictIter, 'mpris:artUrl', CoverUrl);

  if Tags.Album = '' then
    AlbumStr := 'Unknown Album'
  else
    AlbumStr := Tags.Album;
  AppendDictString(@DictIter, 'xesam:album', AlbumStr);

  if Tags.AlbumArtist <> '' then
    AppendDictSingleStringArray(@DictIter, 'xesam:albumArtist', Tags.AlbumArtist);

  AppendDictInt32(@DictIter, 'xesam:trackNumber', TrackNum);

  dbus_message_iter_close_container(@VarIter, @DictIter);
  dbus_message_iter_close_container(MessageIter, @VarIter);
end;

function IsHandledMessage(AMessage: PDBusMessage): Boolean;
var
  MsgPath, MsgMember: PChar;
  MsgType: cint;
begin
  Result := False;
  MsgPath := dbus_message_get_path(AMessage);
  if MsgPath = nil then
    Exit;

  if (StrComp(MsgPath, MPRIS_PATH) <> 0) and (StrComp(MsgPath, '/') <> 0) then
    Exit;

  MsgType := dbus_message_get_type(AMessage);
  if MsgType = DBUS_MESSAGE_TYPE_SIGNAL then
  begin
    MsgMember := dbus_message_get_member(AMessage);
    Result := (MsgMember <> nil) and (StrComp(MsgMember, 'Add') = 0);
    Exit;
  end;

  if MsgType = DBUS_MESSAGE_TYPE_METHOD_CALL then
  begin
    Result :=
      (dbus_message_is_method_call(AMessage, 'org.freedesktop.DBus.Introspectable', 'Introspect') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.freedesktop.DBus.Properties', 'GetAll') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.freedesktop.DBus.Properties', 'Get') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.freedesktop.DBus.Properties', 'Set') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2', 'Raise') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2', 'Quit') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'Pause') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'PlayPause') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'Stop') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'Play') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'Next') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'Previous') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'Seek') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'SetPosition') <> 0) or
      (dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'OpenUri') <> 0);
  end;
end;

function mpris_filter_func(connection: PDBusConnection; message_: PDBusMessage;
  user_data: Pointer): DBusHandlerResult; cdecl;
var
  Owner: TMpris2;
begin
  Result := DBUS_HANDLER_RESULT_NOT_YET_HANDLED;
  if (user_data = nil) or (message_ = nil) then
    Exit;

  Owner := TMpris2(user_data);
  if IsHandledMessage(message_) then
  begin
    Owner.EnqueueMessage(message_);
    Result := DBUS_HANDLER_RESULT_HANDLED;
  end;
end;

{ TMprisThread }

constructor TMprisThread.Create(AOwner: TMpris2; AConnection: PDBusConnection);
begin
  FOwner := AOwner;
  FConnection := AConnection;
  FreeOnTerminate := False;
  inherited Create(True);
end;

procedure TMprisThread.DrainOutgoing;
var
  LocalList: TFPList;
  I: Integer;
  Msg: PDBusMessage;
begin
  LocalList := TFPList.Create;
  try
    EnterCriticalSection(FOwner.FLock);
    try
      for I := 0 to FOwner.FOutgoingMessages.Count - 1 do
        LocalList.Add(FOwner.FOutgoingMessages[I]);
      FOwner.FOutgoingMessages.Clear;
    finally
      LeaveCriticalSection(FOwner.FLock);
    end;

    for I := 0 to LocalList.Count - 1 do
    begin
      Msg := PDBusMessage(LocalList[I]);
      if Msg <> nil then
      begin
        dbus_connection_send(FConnection, Msg, nil);
        dbus_message_unref(Msg);
      end;
    end;
  finally
    LocalList.Free;
  end;
end;

procedure TMprisThread.Execute;
var
  DbusFd, PollRes: cint;
  Fds: array[0..1] of TPollFD;
begin
  if FConnection = nil then
    Exit;

  DbusFd := -1;
  if dbus_connection_get_unix_fd(FConnection, @DbusFd) = 0 then
    DbusFd := -1;

  while not Terminated do
  begin
    DrainOutgoing;
    dbus_connection_flush(FConnection);

    while (not Terminated) and
          (dbus_connection_dispatch(FConnection) = DBUS_DISPATCH_DATA_REMAINS) do
      ;

    if Terminated or (dbus_connection_get_is_connected(FConnection) = 0) then
      Break;

    if DbusFd < 0 then
    begin
      if dbus_connection_read_write_dispatch(FConnection, 20) = 0 then
        Break;
      Continue;
    end;

    Fds[0].fd := DbusFd;
    Fds[0].events := POLLIN;
    if dbus_connection_has_messages_to_send(FConnection) <> 0 then
      Fds[0].events := Fds[0].events or POLLOUT;
    Fds[0].revents := 0;

    Fds[1].fd := FOwner.FWakePipe[0];
    Fds[1].events := POLLIN;
    Fds[1].revents := 0;

    PollRes := fpPoll(@Fds[0], 2, 250);
    if PollRes < 0 then
    begin
      if fpgeterrno = ESysEINTR then
        Continue
      else
        Break;
    end;

    if (Fds[1].revents and POLLIN) <> 0 then
      FOwner.DrainWakePipe;

    if (Fds[0].revents and (POLLHUP or POLLERR or POLLNVAL)) <> 0 then
      Break;

    if (Fds[0].revents and (POLLIN or POLLOUT)) <> 0 then
      dbus_connection_read_write(FConnection, 0);
  end;
end;

{ TMpris2 }

constructor TMpris2.Create;
begin
  inherited Create;
  mpris_connection := nil;
  fBackEnd := nil;
  FThread := nil;
  FActive := False;
  FWakePipe[0] := -1;
  FWakePipe[1] := -1;
  FPendingMessages := TFPList.Create;
  FOutgoingMessages := TFPList.Create;
  InitCriticalSection(FLock);
end;

destructor TMpris2.Destroy;
begin
  DeActivate;
  FreeAndNil(FPendingMessages);
  FreeAndNil(FOutgoingMessages);
  DoneCriticalSection(FLock);
  inherited Destroy;
end;

function TMpris2.OpenWakePipe: Boolean;
var
  Flags: cint;
begin
  CloseWakePipe;
  Result := fpPipe(FWakePipe) = 0;
  if not Result then
    Exit;

  Flags := fpFcntl(FWakePipe[0], F_GETFL, 0);
  if Flags >= 0 then
    fpFcntl(FWakePipe[0], F_SETFL, Flags or O_NONBLOCK);

  Flags := fpFcntl(FWakePipe[1], F_GETFL, 0);
  if Flags >= 0 then
    fpFcntl(FWakePipe[1], F_SETFL, Flags or O_NONBLOCK);
end;

procedure TMpris2.CloseWakePipe;
begin
  if FWakePipe[0] >= 0 then
  begin
    fpClose(FWakePipe[0]);
    FWakePipe[0] := -1;
  end;
  if FWakePipe[1] >= 0 then
  begin
    fpClose(FWakePipe[1]);
    FWakePipe[1] := -1;
  end;
end;

procedure TMpris2.WakeThread;
var
  B: Byte;
begin
  if FWakePipe[1] >= 0 then
  begin
    B := 1;
    fpWrite(FWakePipe[1], @B, 1);
  end;
end;

procedure TMpris2.DrainWakePipe;
var
  Buf: array[0..63] of Byte;
begin
  if FWakePipe[0] >= 0 then
  begin
    while fpRead(FWakePipe[0], @Buf[0], SizeOf(Buf)) > 0 do
      ;
  end;
end;

procedure TMpris2.QueueOutgoing(AMessage: PDBusMessage);
begin
  if AMessage = nil then
    Exit;

  if not FActive then
  begin
    dbus_message_unref(AMessage);
    Exit;
  end;

  EnterCriticalSection(FLock);
  try
    FOutgoingMessages.Add(AMessage);
  finally
    LeaveCriticalSection(FLock);
  end;

  WakeThread;
end;

function TMpris2.Activate(BackEnd: IBackEnd): Boolean;
var
  Error: DBusError;
  ReqRet: cint;
begin
  Result := False;
  if not Assigned(BackEnd) then
    Exit;

  if FActive then
    DeActivate;

  if not OpenWakePipe then
  begin
    DebugLn('Failed to create MPRIS wakeup pipe');
    Exit;
  end;

  fBackEnd := BackEnd;

  if dbus_threads_init_default() = 0 then
    DebugLn('Warning: dbus_threads_init_default failed');

  dbus_error_init(@Error);
  mpris_connection := dbus_bus_get_private(DBUS_BUS_SESSION, @Error);
  if mpris_connection = nil then
  begin
    DebugLn('Failed to open connection to session message bus: %s', [Error.message]);
    dbus_error_free(@Error);
    CloseWakePipe;
    fBackEnd := nil;
    Exit;
  end;

  dbus_connection_set_exit_on_disconnect(mpris_connection, 0);

  dbus_error_init(@Error);
  dbus_bus_add_match(mpris_connection, MATCH_MPRIS_ROOT, @Error);
  if dbus_error_is_set(@Error) <> 0 then
    DebugLn('Failed to add MPRIS root match: %s', [Error.message]);
  dbus_error_free(@Error);

  dbus_error_init(@Error);
  dbus_bus_add_match(mpris_connection, MATCH_MPRIS_PLAYER, @Error);
  if dbus_error_is_set(@Error) <> 0 then
    DebugLn('Failed to add MPRIS player match: %s', [Error.message]);
  dbus_error_free(@Error);

  dbus_error_init(@Error);
  ReqRet := dbus_bus_request_name(mpris_connection, BUS_NAME, 0, @Error);
  if dbus_error_is_set(@Error) <> 0 then
  begin
    DebugLn('Failed to request MPRIS bus name %s: %s', [BUS_NAME, Error.message]);
    dbus_error_free(@Error);
    DeActivate;
    Exit;
  end;
  dbus_error_free(@Error);

  if (ReqRet <> DBUS_REQUEST_NAME_REPLY_PRIMARY_OWNER) and
     (ReqRet <> DBUS_REQUEST_NAME_REPLY_ALREADY_OWNER) then
  begin
    DebugLn('MPRIS bus name %s already owned (code %d)', [BUS_NAME, ReqRet]);
    DeActivate;
    Exit;
  end;

  dbus_connection_add_filter(mpris_connection, @mpris_filter_func, Self, nil);
  dbus_connection_flush(mpris_connection);

  FActive := True;
  fBackEnd.Attach(Self);

  FThread := TMprisThread.Create(Self, mpris_connection);
  FThread.Start;

  Result := True;
end;

procedure TMpris2.DeActivate;
var
  Error: DBusError;
  I: Integer;
  Msg: PDBusMessage;
begin
  FActive := False;

  if Assigned(FThread) then
  begin
    FThread.Terminate;
    WakeThread;
    FThread.WaitFor;
    TThread.RemoveQueuedEvents(FThread);
    FreeAndNil(FThread);
  end;

  EnterCriticalSection(FLock);
  try
    if Assigned(FPendingMessages) then
    begin
      for I := 0 to FPendingMessages.Count - 1 do
      begin
        Msg := PDBusMessage(FPendingMessages[I]);
        if Msg <> nil then
          dbus_message_unref(Msg);
      end;
      FPendingMessages.Clear;
    end;

    if Assigned(FOutgoingMessages) then
    begin
      for I := 0 to FOutgoingMessages.Count - 1 do
      begin
        Msg := PDBusMessage(FOutgoingMessages[I]);
        if Msg <> nil then
          dbus_message_unref(Msg);
      end;
      FOutgoingMessages.Clear;
    end;
  finally
    LeaveCriticalSection(FLock);
  end;

  if Assigned(mpris_connection) then
  begin
    dbus_connection_remove_filter(mpris_connection, @mpris_filter_func, Self);

    dbus_error_init(@Error);
    dbus_bus_remove_match(mpris_connection, MATCH_MPRIS_ROOT, @Error);
    dbus_error_free(@Error);

    dbus_error_init(@Error);
    dbus_bus_remove_match(mpris_connection, MATCH_MPRIS_PLAYER, @Error);
    dbus_error_free(@Error);

    dbus_error_init(@Error);
    dbus_bus_release_name(mpris_connection, BUS_NAME, @Error);
    dbus_error_free(@Error);

    dbus_connection_flush(mpris_connection);
    dbus_connection_close(mpris_connection);
    dbus_connection_unref(mpris_connection);
    mpris_connection := nil;
  end;

  CloseWakePipe;

  if Assigned(fBackEnd) then
  begin
    fBackEnd.Remove(Self);
    fBackEnd := nil;
  end;
end;

procedure TMpris2.EnqueueMessage(AMessage: PDBusMessage);
var
  ShouldNotify: Boolean;
begin
  if (AMessage = nil) or (not FActive) then
    Exit;

  dbus_message_ref(AMessage);
  EnterCriticalSection(FLock);
  try
    ShouldNotify := FPendingMessages.Count = 0;
    FPendingMessages.Add(AMessage);
  finally
    LeaveCriticalSection(FLock);
  end;

  if ShouldNotify and Assigned(FThread) then
    TThread.Queue(FThread, @DrainQueue);
end;

procedure TMpris2.DrainQueue;
var
  LocalList: TFPList;
  I: Integer;
  Msg: PDBusMessage;
begin
  LocalList := TFPList.Create;
  try
    EnterCriticalSection(FLock);
    try
      for I := 0 to FPendingMessages.Count - 1 do
        LocalList.Add(FPendingMessages[I]);
      FPendingMessages.Clear;
    finally
      LeaveCriticalSection(FLock);
    end;

    for I := 0 to LocalList.Count - 1 do
    begin
      Msg := PDBusMessage(LocalList[I]);
      if Msg <> nil then
      begin
        try
          if FActive and Assigned(mpris_connection) and Assigned(fBackEnd) then
            HandleMessage(Msg);
        finally
          dbus_message_unref(Msg);
        end;
      end;
    end;
  finally
    LocalList.Free;
  end;
end;

procedure TMpris2.SendEmptyReply(AMessage: PDBusMessage);
var
  Reply: PDBusMessage;
begin
  Reply := dbus_message_new_method_return(AMessage);
  if Reply <> nil then
    QueueOutgoing(Reply);
end;

procedure TMpris2.SendErrorReply(AMessage: PDBusMessage; AErrorName, AErrorText: PChar);
var
  Reply: PDBusMessage;
begin
  Reply := dbus_message_new_error(AMessage, AErrorName, AErrorText);
  if Reply <> nil then
    QueueOutgoing(Reply);
end;

procedure TMpris2.AppendRootProperties(DictIter: PDBusMessageIter);
var
  EntryIter: DBusMessageIter;
  KeyPtr: PChar;
begin
  AppendDictBool(DictIter, 'CanQuit', True);
  AppendDictBool(DictIter, 'CanRaise', True);
  AppendDictBool(DictIter, 'CanSetFullscreen', False);
  AppendDictBool(DictIter, 'Fullscreen', False);
  AppendDictBool(DictIter, 'HasTrackList', False);
  AppendDictString(DictIter, 'Identity', appname);
  AppendDictString(DictIter, 'DesktopEntry', appname);

  dbus_message_iter_open_container(DictIter, DBUS_TYPE_DICT_ENTRY, nil, @EntryIter);
  KeyPtr := 'SupportedUriSchemes';
  dbus_message_iter_append_basic(@EntryIter, DBUS_TYPE_STRING, @KeyPtr);
  AppendVariantSupportedUriSchemes(@EntryIter);
  dbus_message_iter_close_container(DictIter, @EntryIter);

  dbus_message_iter_open_container(DictIter, DBUS_TYPE_DICT_ENTRY, nil, @EntryIter);
  KeyPtr := 'SupportedMimeTypes';
  dbus_message_iter_append_basic(@EntryIter, DBUS_TYPE_STRING, @KeyPtr);
  AppendVariantSupportedMimeTypes(@EntryIter);
  dbus_message_iter_close_container(DictIter, @EntryIter);
end;

procedure TMpris2.AppendPlayerProperties(DictIter: PDBusMessageIter);
var
  EntryIter: DBusMessageIter;
  KeyPtr: PChar;
begin
  AppendDictString(DictIter, 'PlaybackStatus', PlaybackStatusStr(fBackEnd.Status));
  AppendDictDouble(DictIter, 'Volume', fBackEnd.Volume / 255);
  AppendDictDouble(DictIter, 'Rate', 1.0);
  AppendDictDouble(DictIter, 'MinimumRate', 1.0);
  AppendDictDouble(DictIter, 'MaximumRate', 1.0);
  // Position is in seconds (* 1000000 -> microseconds).
  AppendDictInt64(DictIter, 'Position', Int64(fBackEnd.Position) * 1000000);
  AppendDictBool(DictIter, 'CanGoNext', True);
  AppendDictBool(DictIter, 'CanGoPrevious', True);
  AppendDictBool(DictIter, 'CanPlay', True);
  AppendDictBool(DictIter, 'CanPause', True);
  AppendDictBool(DictIter, 'CanSeek', True);
  AppendDictBool(DictIter, 'CanControl', True);

  dbus_message_iter_open_container(DictIter, DBUS_TYPE_DICT_ENTRY, nil, @EntryIter);
  KeyPtr := 'Metadata';
  dbus_message_iter_append_basic(@EntryIter, DBUS_TYPE_STRING, @KeyPtr);
  append_metadata_array(@EntryIter, fBackEnd);
  dbus_message_iter_close_container(DictIter, @EntryIter);
end;

procedure TMpris2.HandleGetAll(AMessage: PDBusMessage);
var
  Iter, DictIter: DBusMessageIter;
  InterfacePtr: PChar;
  Reply: PDBusMessage;
  IncludeRoot, IncludePlayer: Boolean;
begin
  InterfacePtr := nil;
  if dbus_message_iter_init(AMessage, @Iter) <> 0 then
  begin
    if dbus_message_iter_get_arg_type(@Iter) = DBUS_TYPE_STRING then
      dbus_message_iter_get_basic(@Iter, @InterfacePtr);
  end;

  IncludeRoot := (InterfacePtr = nil) or (InterfacePtr[0] = #0) or
                 (StrComp(InterfacePtr, 'org.mpris.MediaPlayer2') = 0);
  IncludePlayer := (InterfacePtr = nil) or (InterfacePtr[0] = #0) or
                   (StrComp(InterfacePtr, 'org.mpris.MediaPlayer2.Player') = 0);

  if (not IncludeRoot) and (not IncludePlayer) then
  begin
    SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Unknown interface');
    Exit;
  end;

  Reply := dbus_message_new_method_return(AMessage);
  if Reply = nil then
    Exit;

  dbus_message_iter_init_append(Reply, @Iter);
  dbus_message_iter_open_container(@Iter, DBUS_TYPE_ARRAY, '{sv}', @DictIter);

  if IncludeRoot then
    AppendRootProperties(@DictIter);
  if IncludePlayer then
    AppendPlayerProperties(@DictIter);

  dbus_message_iter_close_container(@Iter, @DictIter);
  QueueOutgoing(Reply);
end;

procedure TMpris2.HandleGet(AMessage: PDBusMessage);
var
  InIter, OutIter: DBusMessageIter;
  InterfacePtr, PropPtr: PChar;
  Reply: PDBusMessage;
  IsRoot, IsPlayer: Boolean;
begin
  InterfacePtr := nil;
  PropPtr := nil;

  if (dbus_message_iter_init(AMessage, @InIter) = 0) or
     (dbus_message_iter_get_arg_type(@InIter) <> DBUS_TYPE_STRING) then
  begin
    SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Missing interface name');
    Exit;
  end;
  dbus_message_iter_get_basic(@InIter, @InterfacePtr);

  if (dbus_message_iter_next(@InIter) = 0) or
     (dbus_message_iter_get_arg_type(@InIter) <> DBUS_TYPE_STRING) then
  begin
    SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Missing property name');
    Exit;
  end;
  dbus_message_iter_get_basic(@InIter, @PropPtr);

  IsRoot := (InterfacePtr = nil) or (InterfacePtr[0] = #0) or
            (StrComp(InterfacePtr, 'org.mpris.MediaPlayer2') = 0);
  IsPlayer := (InterfacePtr = nil) or (InterfacePtr[0] = #0) or
              (StrComp(InterfacePtr, 'org.mpris.MediaPlayer2.Player') = 0);

  if (not IsRoot) and (not IsPlayer) then
  begin
    SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Unknown interface');
    Exit;
  end;

  Reply := dbus_message_new_method_return(AMessage);
  if Reply = nil then
    Exit;

  dbus_message_iter_init_append(Reply, @OutIter);

  if IsRoot and (StrComp(PropPtr, 'CanQuit') = 0) then
    AppendVariantBool(@OutIter, True)
  else if IsRoot and (StrComp(PropPtr, 'CanRaise') = 0) then
    AppendVariantBool(@OutIter, True)
  else if IsRoot and (StrComp(PropPtr, 'CanSetFullscreen') = 0) then
    AppendVariantBool(@OutIter, False)
  else if IsRoot and (StrComp(PropPtr, 'Fullscreen') = 0) then
    AppendVariantBool(@OutIter, False)
  else if IsRoot and (StrComp(PropPtr, 'HasTrackList') = 0) then
    AppendVariantBool(@OutIter, False)
  else if IsRoot and (StrComp(PropPtr, 'Identity') = 0) then
    AppendVariantString(@OutIter, appname)
  else if IsRoot and (StrComp(PropPtr, 'DesktopEntry') = 0) then
    AppendVariantString(@OutIter, appname)
  else if IsRoot and (StrComp(PropPtr, 'SupportedUriSchemes') = 0) then
    AppendVariantSupportedUriSchemes(@OutIter)
  else if IsRoot and (StrComp(PropPtr, 'SupportedMimeTypes') = 0) then
    AppendVariantSupportedMimeTypes(@OutIter)
  else if IsPlayer and (StrComp(PropPtr, 'PlaybackStatus') = 0) then
    AppendVariantString(@OutIter, PlaybackStatusStr(fBackEnd.Status))
  else if IsPlayer and (StrComp(PropPtr, 'Position') = 0) then
    AppendVariantInt64(@OutIter, Int64(fBackEnd.Position) * 1000000)
  else if IsPlayer and (StrComp(PropPtr, 'Volume') = 0) then
    AppendVariantDouble(@OutIter, fBackEnd.Volume / 255)
  else if IsPlayer and (StrComp(PropPtr, 'Rate') = 0) then
    AppendVariantDouble(@OutIter, 1.0)
  else if IsPlayer and (StrComp(PropPtr, 'MinimumRate') = 0) then
    AppendVariantDouble(@OutIter, 1.0)
  else if IsPlayer and (StrComp(PropPtr, 'MaximumRate') = 0) then
    AppendVariantDouble(@OutIter, 1.0)
  else if IsPlayer and (StrComp(PropPtr, 'CanGoNext') = 0) then
    AppendVariantBool(@OutIter, True)
  else if IsPlayer and (StrComp(PropPtr, 'CanGoPrevious') = 0) then
    AppendVariantBool(@OutIter, True)
  else if IsPlayer and (StrComp(PropPtr, 'CanPlay') = 0) then
    AppendVariantBool(@OutIter, True)
  else if IsPlayer and (StrComp(PropPtr, 'CanPause') = 0) then
    AppendVariantBool(@OutIter, True)
  else if IsPlayer and (StrComp(PropPtr, 'CanSeek') = 0) then
    AppendVariantBool(@OutIter, True)
  else if IsPlayer and (StrComp(PropPtr, 'CanControl') = 0) then
    AppendVariantBool(@OutIter, True)
  else if IsPlayer and (StrComp(PropPtr, 'Metadata') = 0) then
    append_metadata_array(@OutIter, fBackEnd)
  else
  begin
    dbus_message_unref(Reply);
    SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Unknown property');
    Exit;
  end;

  QueueOutgoing(Reply);
end;

procedure TMpris2.HandleSet(AMessage: PDBusMessage);
var
  Iter, VarIter: DBusMessageIter;
  InterfacePtr, PropPtr: PChar;
  DVal: Double;
begin
  if (dbus_message_iter_init(AMessage, @Iter) = 0) or
     (dbus_message_iter_get_arg_type(@Iter) <> DBUS_TYPE_STRING) then
  begin
    SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Missing interface name');
    Exit;
  end;
  dbus_message_iter_get_basic(@Iter, @InterfacePtr);

  if (dbus_message_iter_next(@Iter) = 0) or
     (dbus_message_iter_get_arg_type(@Iter) <> DBUS_TYPE_STRING) then
  begin
    SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Missing property name');
    Exit;
  end;
  dbus_message_iter_get_basic(@Iter, @PropPtr);

  if (StrComp(InterfacePtr, 'org.mpris.MediaPlayer2.Player') = 0) and
     (StrComp(PropPtr, 'Volume') = 0) then
  begin
    if (dbus_message_iter_next(@Iter) = 0) or
       (dbus_message_iter_get_arg_type(@Iter) <> DBUS_TYPE_VARIANT) then
    begin
      SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Expected variant value');
      Exit;
    end;

    dbus_message_iter_recurse(@Iter, @VarIter);
    if dbus_message_iter_get_arg_type(@VarIter) <> DBUS_TYPE_DOUBLE then
    begin
      SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Volume must be a double');
      Exit;
    end;

    dbus_message_iter_get_basic(@VarIter, @DVal);
    if DVal < 0.0 then
      DVal := 0.0
    else if DVal > 1.0 then
      DVal := 1.0;

    fBackEnd.Volume := Round(DVal * 255);
    SendEmptyReply(AMessage);
    Exit;
  end;

  SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Property is read-only or unknown');
end;

procedure TMpris2.HandleMessage(AMessage: PDBusMessage);
var
  MsgType: cint;
  MsgMember, SVal: PChar;
  XVal: Int64;
  Iter: DBusMessageIter;
  XmlStr: string;
  Reply: PDBusMessage;
begin
  MsgType := dbus_message_get_type(AMessage);

  if MsgType = DBUS_MESSAGE_TYPE_SIGNAL then
  begin
    MsgMember := dbus_message_get_member(AMessage);
    if (MsgMember <> nil) and (StrComp(MsgMember, 'Add') = 0) then
    begin
      if (dbus_message_iter_init(AMessage, @Iter) <> 0) and
         (dbus_message_iter_get_arg_type(@Iter) = DBUS_TYPE_STRING) then
      begin
        dbus_message_iter_get_basic(@Iter, @SVal);
        if (SVal <> nil) and (SVal[0] <> #0) then
          fBackEnd.HandleExternalCommand(MakeCommand(CATEGORY_APP, COMMAND_ENQUEUE, StrPas(SVal)));
      end;
    end;
    Exit;
  end;

  if MsgType <> DBUS_MESSAGE_TYPE_METHOD_CALL then
    Exit;

  if dbus_message_is_method_call(AMessage, 'org.freedesktop.DBus.Introspectable', 'Introspect') <> 0 then
  begin
    XmlStr := Introspect_xml;
    SVal := PChar(XmlStr);
    Reply := dbus_message_new_method_return(AMessage);
    if Reply <> nil then
    begin
      dbus_message_iter_init_append(Reply, @Iter);
      dbus_message_iter_append_basic(@Iter, DBUS_TYPE_STRING, @SVal);
      QueueOutgoing(Reply);
    end;
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.freedesktop.DBus.Properties', 'GetAll') <> 0 then
  begin
    HandleGetAll(AMessage);
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.freedesktop.DBus.Properties', 'Get') <> 0 then
  begin
    HandleGet(AMessage);
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.freedesktop.DBus.Properties', 'Set') <> 0 then
  begin
    HandleSet(AMessage);
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2', 'Raise') <> 0 then
  begin
    fMainForm.Show;
    fMainForm.BringToFront;
    SendEmptyReply(AMessage);
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2', 'Quit') <> 0 then
  begin
    SendEmptyReply(AMessage);
    fBackEnd.Quit;
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'Pause') <> 0 then
  begin
    fBackEnd.Pause;
    SendEmptyReply(AMessage);
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'PlayPause') <> 0 then
  begin
    if fBackEnd.Status = engine_play then
      fBackEnd.Pause
    else
      fBackEnd.Play;
    SendEmptyReply(AMessage);
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'Stop') <> 0 then
  begin
    fBackEnd.Stop;
    SendEmptyReply(AMessage);
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'Play') <> 0 then
  begin
    fBackEnd.Play;
    SendEmptyReply(AMessage);
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'Next') <> 0 then
  begin
    fBackEnd.Next;
    SendEmptyReply(AMessage);
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'Previous') <> 0 then
  begin
    fBackEnd.Previous;
    SendEmptyReply(AMessage);
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'Seek') <> 0 then
  begin
    if (dbus_message_iter_init(AMessage, @Iter) <> 0) and
       (dbus_message_iter_get_arg_type(@Iter) = DBUS_TYPE_INT64) then
    begin
      dbus_message_iter_get_basic(@Iter, @XVal);
      fBackEnd.Seek(XVal div 1000000);
      SendEmptyReply(AMessage);
    end
    else
      SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Expected int64 offset');
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'SetPosition') <> 0 then
  begin
    if (dbus_message_iter_init(AMessage, @Iter) <> 0) and
       (dbus_message_iter_get_arg_type(@Iter) = DBUS_TYPE_OBJECT_PATH) and
       (dbus_message_iter_next(@Iter) <> 0) and
       (dbus_message_iter_get_arg_type(@Iter) = DBUS_TYPE_INT64) then
    begin
      dbus_message_iter_get_basic(@Iter, @XVal);
      fBackEnd.Position := XVal div 1000000;
      SendEmptyReply(AMessage);
    end
    else
      SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Expected object path and int64 position');
    Exit;
  end;

  if dbus_message_is_method_call(AMessage, 'org.mpris.MediaPlayer2.Player', 'OpenUri') <> 0 then
  begin
    if (dbus_message_iter_init(AMessage, @Iter) <> 0) and
       (dbus_message_iter_get_arg_type(@Iter) = DBUS_TYPE_STRING) then
    begin
      dbus_message_iter_get_basic(@Iter, @SVal);
      if (SVal <> nil) and (SVal[0] <> #0) then
        fBackEnd.OpenURI(StrPas(SVal));
      SendEmptyReply(AMessage);
    end
    else
      SendErrorReply(AMessage, DBUS_ERR_INVALID_ARGS, 'Expected string URI');
    Exit;
  end;
end;

procedure TMpris2.UpdateProperty(Kind: TChangedProperty);
begin
  if (not FActive) or (not Assigned(mpris_connection)) or (not Assigned(fBackEnd)) then
    Exit;

  case Kind of
    // Updated_Metadata already includes Metadata, CanSeek, and PlaybackStatus.
    cpStatus,
    cpMetadata: mpris_send_signal_Updated_Metadata;
    cpVolume: mpris_send_signal_VolumeChanged;
    cpPosition: mpris_send_signal_Seeked;
  end;
end;

procedure TMpris2.mpris_send_signal_Updated_Metadata;
var
  Msg: PDBusMessage;
  Iter, DictIter, EntryIter, InvalidatedIter: DBusMessageIter;
  InterfacePtr, KeyPtr: PChar;
begin
  Msg := dbus_message_new_signal(MPRIS_PATH, 'org.freedesktop.DBus.Properties', 'PropertiesChanged');
  if Msg = nil then
    Exit;

  InterfacePtr := 'org.mpris.MediaPlayer2.Player';
  dbus_message_iter_init_append(Msg, @Iter);
  dbus_message_iter_append_basic(@Iter, DBUS_TYPE_STRING, @InterfacePtr);

  dbus_message_iter_open_container(@Iter, DBUS_TYPE_ARRAY, '{sv}', @DictIter);

  dbus_message_iter_open_container(@DictIter, DBUS_TYPE_DICT_ENTRY, nil, @EntryIter);
  KeyPtr := 'Metadata';
  dbus_message_iter_append_basic(@EntryIter, DBUS_TYPE_STRING, @KeyPtr);
  append_metadata_array(@EntryIter, fBackEnd);
  dbus_message_iter_close_container(@DictIter, @EntryIter);

  AppendDictBool(@DictIter, 'CanSeek', True);
  AppendDictString(@DictIter, 'PlaybackStatus', PlaybackStatusStr(fBackEnd.Status));

  dbus_message_iter_close_container(@Iter, @DictIter);

  dbus_message_iter_open_container(@Iter, DBUS_TYPE_ARRAY, 's', @InvalidatedIter);
  dbus_message_iter_close_container(@Iter, @InvalidatedIter);

  QueueOutgoing(Msg);
end;

procedure TMpris2.mpris_send_signal_Seeked;
var
  Msg: PDBusMessage;
  Iter: DBusMessageIter;
  XVal: Int64;
begin
  Msg := dbus_message_new_signal(MPRIS_PATH, 'org.mpris.MediaPlayer2.Player', 'Seeked');
  if Msg = nil then
    Exit;

  dbus_message_iter_init_append(Msg, @Iter);
  XVal := Int64(fBackEnd.Position) * 1000000;
  dbus_message_iter_append_basic(@Iter, DBUS_TYPE_INT64, @XVal);

  QueueOutgoing(Msg);
end;

procedure TMpris2.mpris_send_signal_VolumeChanged;
var
  Msg: PDBusMessage;
  Iter, DictIter, InvalidatedIter: DBusMessageIter;
  InterfacePtr: PChar;
begin
  Msg := dbus_message_new_signal(MPRIS_PATH, 'org.freedesktop.DBus.Properties', 'PropertiesChanged');
  if Msg = nil then
    Exit;

  InterfacePtr := 'org.mpris.MediaPlayer2.Player';
  dbus_message_iter_init_append(Msg, @Iter);
  dbus_message_iter_append_basic(@Iter, DBUS_TYPE_STRING, @InterfacePtr);

  dbus_message_iter_open_container(@Iter, DBUS_TYPE_ARRAY, '{sv}', @DictIter);
  AppendDictDouble(@DictIter, 'Volume', fBackEnd.Volume / 255);
  dbus_message_iter_close_container(@Iter, @DictIter);

  dbus_message_iter_open_container(@Iter, DBUS_TYPE_ARRAY, 's', @InvalidatedIter);
  dbus_message_iter_close_container(@Iter, @InvalidatedIter);

  QueueOutgoing(Msg);
end;

end.
