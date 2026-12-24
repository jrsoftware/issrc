unit Toolbar.Accessibility;

{
  Inno Setup
  Copyright (C) 1997-2026 Jordan Russell
  Portions by Martijn Laan
  For conditions of distribution and use, see LICENSE.TXT.

  Accessibility support for TToolBar when ShowCaptions is False

  Requires buttons to have their Caption set. The accessibility is achieved
  by simply telling Windows about these Captions, which VCL does not do.
  Works for both regular buttons and split buttons.

  Activates only after receiving WM_GETOBJECT from a screen reader.

  Does not use MSAA or UIA functions. MSAA dynamic annotation was tested as
  well, but that does not work for split buttons.

  Does not change looks or layout of the buttons. This has been tested all
  the way back to Windows 7 with themes turned off. Narration has been tested
  on Windows 8 with Narrator (use Caps Lock+Arrow), and with NVDA and
  Narrator on Windows 11.

  Tip for Narrator on Windows 11: Turn on its mouse-tracking option.
  Tip for NVDA: Set sound volume to 0 and use Tools->Speech viewer.
}

interface

uses
  Messages, Classes, Controls, ComCtrls;

type
  TToolBarAccessibility = class(TComponent)
  private
    FToolBar: TToolBar;
    FSavedWindowProc: TWndMethod;
    FDestroyingHandle: Boolean;
    procedure WindowProc(var Message: TMessage);
  public
    constructor Create(const AToolBar: TToolBar); reintroduce;
    destructor Destroy; override;
  end;

implementation

uses
  Windows, CommCtrl, SysUtils;

constructor TToolBarAccessibility.Create(const AToolBar: TToolBar);
begin
  inherited Create(AToolBar);
  FToolBar := AToolBar;
  FSavedWindowProc := FToolBar.WindowProc;
  FToolBar.WindowProc := WindowProc;
end;

destructor TToolBarAccessibility.Destroy;
begin
  FToolBar.WindowProc := FSavedWindowProc;
  inherited;
end;

procedure TToolBarAccessibility.WindowProc(var Message: TMessage);

  procedure SetButtonTexts;
  { Sets the native text of each button to its Caption }
  const
    BufferSize = 255;
  var
    Buffer: array[0..BufferSize-1] of Char;
  begin
    const Handle = FToolBar.Handle;

    if SendMessage(Handle, TB_GETTEXTROWS, 0, 0) <> 0 then begin
      const OldSize = Cardinal(SendMessage(Handle, TB_GETBUTTONSIZE, 0, 0));

      { Hide the captions. This also stops Windows from widening all buttons to
        fit the longest caption. To reproduce without this: send WM_GETOBJECT to
        the toolbar, which shows the captions, then narrow the form until the
        toolbar wraps, which widens the buttons. }
      SendMessage(Handle, TB_SETMAXTEXTROWS, 0, 0);

      { Restore the button size. The above made Windows recalculate it, which can
        give a smaller or larger size than VCL set, depending on the DPI and the
        theme. So adjust the padding by the difference. This can make the padding
        negative, which Windows supports. }
      const NewSize = Cardinal(SendMessage(Handle, TB_GETBUTTONSIZE, 0, 0));
      const Padding = Cardinal(SendMessage(Handle, TB_GETPADDING, 0, 0));
      SendMessage(Handle, TB_SETPADDING, 0,
        MakeLParam(Word(LoWord(Padding) + LoWord(OldSize) - LoWord(NewSize)),
          Word(HiWord(Padding) + HiWord(OldSize) - HiWord(NewSize))));
      { Make Windows recalculate the button size, using the new padding }
      SendMessage(Handle, TB_SETMAXTEXTROWS, 1, 0);
      SendMessage(Handle, TB_SETMAXTEXTROWS, 0, 0);
    end;

    for var I := 0 to FToolBar.ButtonCount - 1 do begin
      { The Buttons[] property is strange: it casts to TToolButton, but the result
        can still be some other control: InsertButton accepts any TControl and
        puts it into the same list as Buttons[] uses. To keep things clean we
        start by casting the 'button' back to TControl. }
      const Control: TControl = FToolBar.Buttons[I];
      if Control is TToolButton then begin
        const Button = TToolButton(Control);
        if not (Button.Style in [tbsSeparator, tbsDivider]) and (Button.Caption <> '') then begin
          var ButtonInfo: TTBButtonInfo;
          FillChar(ButtonInfo, SizeOf(ButtonInfo), 0);
          ButtonInfo.cbSize := SizeOf(ButtonInfo);
          ButtonInfo.dwMask := TBIF_TEXT or TBIF_BYINDEX;
          ButtonInfo.pszText := Buffer;
          ButtonInfo.cchText := BufferSize;
          if (SendMessage(Handle, TB_GETBUTTONINFO, I, LPARAM(@ButtonInfo)) >= 0) and
             (StrComp(Buffer, PChar(Button.Caption)) <> 0) then begin
            ButtonInfo.pszText := PChar(Button.Caption);
            SendMessage(Handle, TB_SETBUTTONINFO, I, LPARAM(@ButtonInfo));
          end;
        end;
      end;
    end;
  end;

begin
  case Message.Msg of
    WM_CREATE:
      FDestroyingHandle := False;
    WM_DESTROY:
      FDestroyingHandle := True;
    WM_GETOBJECT:
      if not FDestroyingHandle then
        SetButtonTexts;
  end;
  FSavedWindowProc(Message);
end;

end.
