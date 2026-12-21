{%MainUnit ../multimediakeys.pas}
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
uses
  DBUS, ctypes, BaseUnix, LazLoggerBase, AppConsts, x, xlib;

type

  { TKeyCaptureThreaded }

  TKeyCaptureThreaded = class(TKeyCapture)
  private
    FLock: TRTLCriticalSection;
    FPendingCommands: TFPList;
    procedure DrainCommands;
  protected
    FThread: TThread;
    FActive: Boolean;
    fGrabbed: Boolean;
    function GetGrabbed: Boolean; override;
    procedure EnqueueCommand(ACommand: TEngineCommand);
    procedure StopThreadAndClearQueue;
  public
    constructor Create;
    destructor Destroy; override;
  end;

  { TkeyCaptureDBUS }

  TkeyCaptureDBUS = class(TKeyCaptureThreaded)
  private
    fBus: PDBusConnection;
    FServiceName: string;
    function TryGrabOnService(const AServiceName: string): Boolean;
  public
    procedure BeginGrab; override;
    procedure EndGrab; override;
  end;

  { TkeyCaptureXGrab }

  TkeyCaptureXGrab = class(TKeyCaptureThreaded)
  private
    FDisplay: PDisplay;
    FRoot: TWindow;
    FKeyCodes: array[0..4] of TKeyCode;
    FGrabbedKey: array[0..4] of Boolean;
    procedure GrabKeys(Grab: Boolean);
  public
    procedure BeginGrab; override;
    procedure EndGrab; override;
  end;

  { TDBusKeyThread }

  TDBusKeyThread = class(TThread)
  private
    FConnection: PDBusConnection;
  protected
    procedure Execute; override;
  public
    constructor Create(AConnection: PDBusConnection);
  end;

  { TXGrabThread }

  TXGrabThread = class(TThread)
  private
    FOwner: TkeyCaptureXGrab;
    FDisplay: PDisplay;
  protected
    procedure Execute; override;
  public
    constructor Create(AOwner: TkeyCaptureXGrab; ADisplay: PDisplay);
  end;

const
  XF86XK_AudioPlay  = $1008FF14;   // Start playing of audio >
  XF86XK_AudioStop  = $1008FF15;   // Stop playing audio
  XF86XK_AudioPrev  = $1008FF16;   // Previous track
  XF86XK_AudioNext  = $1008FF17;   // Next track
  XF86XK_AudioPause = $1008FF31;

  KeySyms: array[0..4] of cuint = (
    XF86XK_AudioPlay,
    XF86XK_AudioStop,
    XF86XK_AudioPrev,
    XF86XK_AudioNext,
    XF86XK_AudioPause
  );

  KeyCommands: array[0..4] of TEngineCommand = (
    ecPlay,
    ecStop,
    ecPrevious,
    ecNext,
    ecPause
  );

  IgnoredModMasks: array[0..7] of cuint = (
    0,
    Mod2Mask,
    Mod5Mask,
    LockMask,
    Mod2Mask or Mod5Mask,
    Mod2Mask or LockMask,
    Mod5Mask or LockMask,
    Mod2Mask or Mod5Mask or LockMask
  );

  GNOME_SETTINGS_DAEMON_PATH      = '/org/gnome/SettingsDaemon/MediaKeys';
  GNOME_SETTINGS_DAEMON_INTERFACE = 'org.gnome.SettingsDaemon.MediaKeys';
  GNOME_SETTINGS_DAEMON_NAME_NEW  = 'org.gnome.SettingsDaemon.MediaKeys';
  GNOME_SETTINGS_DAEMON_NAME_OLD  = 'org.gnome.SettingsDaemon';
  MATCH_MEDIA_KEYS =
    'type=''signal'',' +
    'interface=''' + GNOME_SETTINGS_DAEMON_INTERFACE + ''',' +
    'path=''' + GNOME_SETTINGS_DAEMON_PATH + '''';

var
  GXGrabError: Boolean = False;

function XGrabErrorHandler(ADisplay: PDisplay; AError: PXErrorEvent): cint; cdecl;
begin
  GXGrabError := True;
  Result := 0;
end;

{ TKeyCaptureThreaded }

constructor TKeyCaptureThreaded.Create;
begin
  inherited Create;
  FThread := nil;
  FActive := False;
  fGrabbed := False;
  FPendingCommands := TFPList.Create;
  InitCriticalSection(FLock);
end;

destructor TKeyCaptureThreaded.Destroy;
begin
  EndGrab;
  FreeAndNil(FPendingCommands);
  DoneCriticalSection(FLock);
  inherited Destroy;
end;

function TKeyCaptureThreaded.GetGrabbed: Boolean;
begin
  Result := fGrabbed;
end;

procedure TKeyCaptureThreaded.EnqueueCommand(ACommand: TEngineCommand);
var
  ShouldNotify: Boolean;
begin
  if (not FActive) or (ACommand = ecInvalid) then
    Exit;

  EnterCriticalSection(FLock);
  try
    ShouldNotify := FPendingCommands.Count = 0;
    FPendingCommands.Add(Pointer(PtrUInt(Ord(ACommand))));
  finally
    LeaveCriticalSection(FLock);
  end;

  if ShouldNotify and Assigned(FThread) then
    TThread.Queue(FThread, @DrainCommands);
end;

procedure TKeyCaptureThreaded.DrainCommands;
var
  LocalList: TFPList;
  I: Integer;
  Cmd: TEngineCommand;
begin
  LocalList := TFPList.Create;
  try
    EnterCriticalSection(FLock);
    try
      for I := 0 to FPendingCommands.Count - 1 do
        LocalList.Add(FPendingCommands[I]);
      FPendingCommands.Clear;
    finally
      LeaveCriticalSection(FLock);
    end;

    for I := 0 to LocalList.Count - 1 do
    begin
      if FActive and Assigned(Owner) and Assigned(Owner.fBackEnd) then
      begin
        Cmd := TEngineCommand(PtrUInt(LocalList[I]));
        Owner.fBackEnd.HandleCommand(Cmd);
      end;
    end;
  finally
    LocalList.Free;
  end;
end;

procedure TKeyCaptureThreaded.StopThreadAndClearQueue;
begin
  FActive := False;
  if Assigned(FThread) then
  begin
    FThread.Terminate;
    FThread.WaitFor;
    TThread.RemoveQueuedEvents(FThread);
    FreeAndNil(FThread);
  end;

  if Assigned(FPendingCommands) then
  begin
    EnterCriticalSection(FLock);
    try
      FPendingCommands.Clear;
    finally
      LeaveCriticalSection(FLock);
    end;
  end;
end;

{ TDBusKeyThread }

constructor TDBusKeyThread.Create(AConnection: PDBusConnection);
begin
  FConnection := AConnection;
  FreeOnTerminate := False;
  inherited Create(True);
end;

procedure TDBusKeyThread.Execute;
begin
  while (not Terminated) and (FConnection <> nil) do
  begin
    if dbus_connection_read_write_dispatch(FConnection, 100) = 0 then
      Break;
  end;
end;

{ TkeyCaptureDBUS }

function filter_func(connection: PDBusConnection; message_: PDBusMessage;
  user_data: Pointer): DBusHandlerResult; cdecl;
var
  TargetApp, KeyPtr: PChar;
  Args: DBusMessageIter;
  Obj: TkeyCaptureDBUS;
  Wp: TEngineCommand;
  Command: string;
begin
  Result := DBUS_HANDLER_RESULT_NOT_YET_HANDLED;
  if (user_data = nil) or (message_ = nil) then
    Exit;

  if dbus_message_is_signal(message_, GNOME_SETTINGS_DAEMON_INTERFACE, 'MediaPlayerKeyPressed') = 0 then
    Exit;

  if (dbus_message_iter_init(message_, @Args) = 0) or
     (dbus_message_iter_get_arg_type(@Args) <> DBUS_TYPE_STRING) then
    Exit;

  TargetApp := nil;
  dbus_message_iter_get_basic(@Args, @TargetApp);

  if (dbus_message_iter_next(@Args) = 0) or
     (dbus_message_iter_get_arg_type(@Args) <> DBUS_TYPE_STRING) then
    Exit;

  KeyPtr := nil;
  dbus_message_iter_get_basic(@Args, @KeyPtr);

  if (TargetApp <> nil) and (not SameText(StrPas(TargetApp), appname)) then
  begin
    Result := DBUS_HANDLER_RESULT_HANDLED;
    Exit;
  end;

  if KeyPtr <> nil then
    Command := LowerCase(Trim(StrPas(KeyPtr)))
  else
    Command := '';

  Obj := TkeyCaptureDBUS(user_data);
  Wp := ecInvalid;
  if Command = 'stop' then
    Wp := ecStop
  else if Command = 'play' then
    Wp := ecPlay
  else if Command = 'pause' then
    Wp := ecPause
  else if Command = 'previous' then
    Wp := ecPrevious
  else if Command = 'next' then
    Wp := ecNext;

  if Wp <> ecInvalid then
    Obj.EnqueueCommand(Wp);

  Result := DBUS_HANDLER_RESULT_HANDLED;
end;

function TkeyCaptureDBUS.TryGrabOnService(const AServiceName: string): Boolean;
var
  Err: DBusError;
  Msg, Reply: PDBusMessage;
  Args: DBusMessageIter;
  Pl: PChar;
  TimeStamp: dword;
begin
  Result := False;
  Msg := dbus_message_new_method_call(
    PChar(AServiceName),
    GNOME_SETTINGS_DAEMON_PATH,
    GNOME_SETTINGS_DAEMON_INTERFACE,
    'GrabMediaPlayerKeys'
  );
  if Msg = nil then
    Exit;

  try
    Pl := PChar(appname);
    TimeStamp := 0;
    dbus_message_iter_init_append(Msg, @Args);
    dbus_message_iter_append_basic(@Args, DBUS_TYPE_STRING, @Pl);
    dbus_message_iter_append_basic(@Args, DBUS_TYPE_UINT32, @TimeStamp);

    dbus_error_init(@Err);
    Reply := dbus_connection_send_with_reply_and_block(fBus, Msg, 1000, @Err);
    try
      if (dbus_error_is_set(@Err) = 0) and (Reply <> nil) and
         (dbus_message_get_type(Reply) <> DBUS_MESSAGE_TYPE_ERROR) then
      begin
        FServiceName := AServiceName;
        Result := True;
      end;
    finally
      dbus_error_free(@Err);
      if Reply <> nil then
        dbus_message_unref(Reply);
    end;
  finally
    dbus_message_unref(Msg);
  end;
end;

procedure TkeyCaptureDBUS.BeginGrab;
var
  Err: DBusError;
begin
  if fBus <> nil then
    EndGrab;

  if dbus_threads_init_default() = 0 then
    DebugLn('Warning: dbus_threads_init_default failed');

  dbus_error_init(@Err);
  fBus := dbus_bus_get_private(DBUS_BUS_SESSION, @Err);
  if fBus = nil then
  begin
    DebugLn('Failed to open session D-Bus for MediaKeys: %s', [Err.message]);
    dbus_error_free(@Err);
    Exit;
  end;
  dbus_error_free(@Err);

  dbus_connection_set_exit_on_disconnect(fBus, 0);

  // Try modern split GNOME Settings Daemon name first, then legacy name.
  if TryGrabOnService(GNOME_SETTINGS_DAEMON_NAME_NEW) or
     TryGrabOnService(GNOME_SETTINGS_DAEMON_NAME_OLD) then
  begin
    fGrabbed := True;
    dbus_error_init(@Err);
    dbus_bus_add_match(fBus, MATCH_MEDIA_KEYS, @Err);
    if dbus_error_is_set(@Err) <> 0 then
      DebugLn('Failed to add MediaKeys match rule: %s', [Err.message]);
    dbus_error_free(@Err);

    dbus_connection_add_filter(fBus, @filter_func, Self, nil);
    dbus_connection_flush(fBus);

    FActive := True;
    FThread := TDBusKeyThread.Create(fBus);
    FThread.Start;
  end
  else
  begin
    fGrabbed := False;
    dbus_connection_close(fBus);
    dbus_connection_unref(fBus);
    fBus := nil;
  end;
end;

procedure TkeyCaptureDBUS.EndGrab;
var
  Err: DBusError;
  Msg: PDBusMessage;
  Args: DBusMessageIter;
  Pl: PChar;
begin
  StopThreadAndClearQueue;

  if fBus = nil then
  begin
    fGrabbed := False;
    Exit;
  end;

  if fGrabbed and (FServiceName <> '') then
  begin
    Msg := dbus_message_new_method_call(
      PChar(FServiceName),
      GNOME_SETTINGS_DAEMON_PATH,
      GNOME_SETTINGS_DAEMON_INTERFACE,
      'ReleaseMediaPlayerKeys'
    );
    if Msg <> nil then
    begin
      Pl := PChar(appname);
      dbus_message_iter_init_append(Msg, @Args);
      dbus_message_iter_append_basic(@Args, DBUS_TYPE_STRING, @Pl);
      dbus_connection_send(fBus, Msg, nil);
      dbus_message_unref(Msg);
    end;
  end;

  dbus_connection_remove_filter(fBus, @filter_func, Self);

  dbus_error_init(@Err);
  dbus_bus_remove_match(fBus, MATCH_MEDIA_KEYS, @Err);
  dbus_error_free(@Err);

  dbus_connection_flush(fBus);
  dbus_connection_close(fBus);
  dbus_connection_unref(fBus);
  fBus := nil;
  FServiceName := '';
  fGrabbed := False;
end;

{ TXGrabThread }

constructor TXGrabThread.Create(AOwner: TkeyCaptureXGrab; ADisplay: PDisplay);
begin
  FOwner := AOwner;
  FDisplay := ADisplay;
  FreeOnTerminate := False;
  inherited Create(True);
end;

procedure TXGrabThread.Execute;
var
  Ev: TXEvent;
  Pfd: TPollFD;
  Xfd, PollRes, I: cint;
begin
  if FDisplay = nil then
    Exit;

  Xfd := ConnectionNumber(FDisplay);
  while not Terminated do
  begin
    while XPending(FDisplay) > 0 do
    begin
      XNextEvent(FDisplay, @Ev);
      if Ev._type = KeyPress then
      begin
        for I := Low(FOwner.FKeyCodes) to High(FOwner.FKeyCodes) do
        begin
          if (FOwner.FKeyCodes[I] <> 0) and (Ev.xkey.keycode = cuint(FOwner.FKeyCodes[I])) then
          begin
            FOwner.EnqueueCommand(KeyCommands[I]);
            Break;
          end;
        end;
      end;
    end;

    if Terminated then
      Break;

    Pfd.fd := Xfd;
    Pfd.events := POLLIN;
    Pfd.revents := 0;
    PollRes := fpPoll(@Pfd, 1, 100);
    if PollRes < 0 then
    begin
      if fpgeterrno = ESysEINTR then
        Continue
      else
        Break;
    end;

    if (Pfd.revents and (POLLHUP or POLLERR or POLLNVAL)) <> 0 then
      Break;
  end;
end;

{ TkeyCaptureXGrab }

procedure TkeyCaptureXGrab.GrabKeys(Grab: Boolean);
var
  PrevHandler: TXErrorHandler;
  I, M, GrabbedCount: Integer;
begin
  if FDisplay = nil then
  begin
    fGrabbed := False;
    Exit;
  end;

  GrabbedCount := 0;
  PrevHandler := XSetErrorHandler(@XGrabErrorHandler);
  try
    for I := Low(FKeyCodes) to High(FKeyCodes) do
    begin
      if FKeyCodes[I] = 0 then
        Continue;

      if Grab then
      begin
        GXGrabError := False;
        for M := Low(IgnoredModMasks) to High(IgnoredModMasks) do
          XGrabKey(FDisplay, cint(FKeyCodes[I]), IgnoredModMasks[M], FRoot,
            1, GrabModeAsync, GrabModeAsync);
        XSync(FDisplay, 0);

        if not GXGrabError then
        begin
          FGrabbedKey[I] := True;
          Inc(GrabbedCount);
        end
        else
        begin
          // Clean up any partial modifier grabs for this key.
          FGrabbedKey[I] := False;
          for M := Low(IgnoredModMasks) to High(IgnoredModMasks) do
            XUngrabKey(FDisplay, cint(FKeyCodes[I]), IgnoredModMasks[M], FRoot);
          XSync(FDisplay, 0);
        end;
      end
      else if FGrabbedKey[I] then
      begin
        for M := Low(IgnoredModMasks) to High(IgnoredModMasks) do
          XUngrabKey(FDisplay, cint(FKeyCodes[I]), IgnoredModMasks[M], FRoot);
        FGrabbedKey[I] := False;
      end;
    end;

    if not Grab then
      XSync(FDisplay, 0);
  finally
    XSetErrorHandler(PrevHandler);
  end;

  if Grab then
    fGrabbed := GrabbedCount > 0
  else
    fGrabbed := False;
end;

procedure TkeyCaptureXGrab.BeginGrab;
var
  I: Integer;
begin
  if FDisplay <> nil then
    EndGrab;

  FDisplay := XOpenDisplay(nil);
  if FDisplay = nil then
  begin
    DebugLn('XOpenDisplay failed; global X11 multimedia key grab unavailable');
    fGrabbed := False;
    Exit;
  end;

  FRoot := DefaultRootWindow(FDisplay);
  for I := Low(KeySyms) to High(KeySyms) do
  begin
    FKeyCodes[I] := XKeysymToKeycode(FDisplay, KeySyms[I]);
    FGrabbedKey[I] := False;
  end;

  GrabKeys(True);
  if fGrabbed then
  begin
    FActive := True;
    FThread := TXGrabThread.Create(Self, FDisplay);
    FThread.Start;
  end
  else
  begin
    XCloseDisplay(FDisplay);
    FDisplay := nil;
  end;
end;

procedure TkeyCaptureXGrab.EndGrab;
begin
  StopThreadAndClearQueue;

  if FDisplay <> nil then
  begin
    GrabKeys(False);
    XCloseDisplay(FDisplay);
    FDisplay := nil;
  end;
  fGrabbed := False;
end;

{ TMultimediaKeys }

constructor TMultimediaKeys.Create(Mode: Integer; BackEnd: IBackEnd);
begin
  inherited Create;
  fMode := Mode;
  if fMode = 0 then
    KeyCapture := TkeyCaptureDBUS.Create
  else
    KeyCapture := TkeyCaptureXGrab.Create;

  fBackEnd := BackEnd;
  KeyCapture.Owner := Self;
  KeyCapture.BeginGrab;
end;

destructor TMultimediaKeys.Destroy;
begin
  if Assigned(KeyCapture) then
  begin
    KeyCapture.EndGrab;
    FreeAndNil(KeyCapture);
  end;
  inherited Destroy;
end;
