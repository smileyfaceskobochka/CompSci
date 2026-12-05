# `mpr.exe` — ассемблер UI-обработчиков

Фрагменты полного листинга `mpr.exe.asm` (см. `mpr.exe.asm.gz`) для каждого обработчика. Адреса и имена — как в IDA.

## `ComboBox1Change` — `Tprovform` @ `0x476200`

```asm
_Tprovform_ComboBox1Change proc near    ; DATA XREF: CODE:0047615B↑o
                push    ebx
                mov     ebx, eax
                mov     eax, [ebx+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 0Eh        ; switch 15 cases
                ja      def_47621A      ; jumptable 0047621A default case
                jmp     jpt_47621A[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_47621A      dd offset loc_47625D    ; DATA XREF: _Tprovform_ComboBox1Change+1A↑r
                dd offset loc_4762D3    ; jump table for switch statement
                dd offset loc_47631F
                dd offset loc_476385
                dd offset loc_4763FB
                dd offset loc_476461
                dd offset loc_4764C7
                dd offset loc_47652D
                dd offset loc_4765A3
                dd offset loc_476619
                dd offset loc_47668F
                dd offset loc_476705
                dd offset loc_47676B
                dd offset loc_4767D1
                dd offset loc_476847
; ---------------------------------------------------------------------------

loc_47625D:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str________________.Text ; jumptable 0047621A case 0
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Y_.Text ; System::AnsiString
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Z_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_4762D3:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str____________Y___.Text ; jumptable 0047621A case 1
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_N_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Y_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     edx, edx        ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_47631F:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________0.Text ; jumptable 0047621A case 2
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_N_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_476385:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________1.Text ; jumptable 0047621A case 3
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Y_.Text ; System::AnsiString
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Z_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_4763FB:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________2.Text ; jumptable 0047621A case 4
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_N_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_476461:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________3.Text ; jumptable 0047621A case 5
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Z_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_4764C7:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________4.Text ; jumptable 0047621A case 6
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_N_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_47652D:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________5.Text ; jumptable 0047621A case 7
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_N_.Text ; System::AnsiString
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Z_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_4765A3:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________6.Text ; jumptable 0047621A case 8
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Y_.Text ; System::AnsiString
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Z_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_476619:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________7.Text ; jumptable 0047621A case 9
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Y_.Text ; System::AnsiString
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_N_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_47668F:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________8.Text ; jumptable 0047621A case 10
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_N_.Text ; System::AnsiString
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Z_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_476705:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________9.Text ; jumptable 0047621A case 11
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_N_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_47676B:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________10.Text ; jumptable 0047621A case 12
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_N_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_4767D1:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________11.Text ; jumptable 0047621A case 13
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_N_.Text ; System::AnsiString
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Z_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_476847:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_47621A↑o
                mov     edx, offset _str_________________12.Text ; jumptable 0047621A case 14
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_X_.Text ; System::AnsiString
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Y_.Text ; System::AnsiString
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Z_.Text ; System::AnsiString
                mov     eax, [ebx+31Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+318h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)

def_47621A:                             ; CODE XREF: _Tprovform_ComboBox1Change+14↑j
                pop     ebx             ; jumptable 0047621A default case
                retn
```

## `Button1Click` — `Tprovform` @ `0x477058`

```asm
_Tprovform_Button1Click proc near       ; DATA XREF: CODE:00476171↑o

var_64          = dword ptr -64h
var_60          = dword ptr -60h
var_5C          = dword ptr -5Ch
var_58          = dword ptr -58h
var_54          = dword ptr -54h
var_50          = dword ptr -50h
var_4C          = dword ptr -4Ch
var_48          = dword ptr -48h
var_44          = dword ptr -44h
var_40          = dword ptr -40h
var_3C          = dword ptr -3Ch
var_38          = dword ptr -38h
var_34          = dword ptr -34h
var_30          = dword ptr -30h
var_2C          = dword ptr -2Ch
var_28          = dword ptr -28h
var_24          = dword ptr -24h
var_20          = dword ptr -20h
var_1C          = dword ptr -1Ch
var_18          = dword ptr -18h
var_14          = dword ptr -14h
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                mov     ecx, 0Ch

loc_477060:                             ; CODE XREF: _Tprovform_Button1Click+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_477060
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     esi, eax
                xor     eax, eax
                push    ebp
                push    offset loc_4775BE
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                cmp     ds:dword_48BC60, 2
                jnz     short loc_4770B7
                lea     edx, [ebp+var_8]
                mov     eax, [esi+304h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                lea     edx, [ebp+var_C]
                mov     eax, [esi+308h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8]
                call    sub_46EE5C
                mov     [ebp+var_4], eax
                mov     eax, [ebp+var_C]
                call    sub_46EE5C
                mov     ebx, eax
                jmp     short loc_477108
; ---------------------------------------------------------------------------

loc_4770B7:                             ; CODE XREF: _Tprovform_Button1Click+2A↑j
                lea     edx, [ebp+var_18]
                mov     eax, [esi+304h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_18] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                mov     [ebp+var_4], eax
                lea     edx, [ebp+var_1C]
                mov     eax, [esi+308h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_1C] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                mov     ebx, eax
                lea     ecx, [ebp+var_8]
                mov     edx, 8
                mov     ax, word ptr [ebp+var_4]
                call    sub_46EFA0
                lea     ecx, [ebp+var_C]
                mov     edx, 8
                mov     eax, ebx
                call    sub_46EFA0

loc_477108:                             ; CODE XREF: _Tprovform_Button1Click+5D↑j
                mov     eax, [esi+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 0Eh        ; switch 15 cases
                ja      def_47711F      ; jumptable 0047711F default case
                jmp     jpt_47711F[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_47711F      dd offset loc_477162    ; DATA XREF: _Tprovform_Button1Click+C7↑r
                dd offset loc_47717E    ; jump table for switch statement
                dd offset loc_4771A6
                dd offset loc_4771F3
                dd offset loc_47720D
                dd offset loc_47725B
                dd offset loc_4772DF
                dd offset loc_47732D
                dd offset loc_477382
                dd offset loc_47739C
                dd offset loc_4773FD
                dd offset loc_477454
                dd offset loc_4774A4
                dd offset loc_4774EF
                dd offset loc_477543
; ---------------------------------------------------------------------------

loc_477162:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                mov     eax, [ebp+var_4] ; jumptable 0047711F case 0
                cdq
                idiv    ebx
                mov     edi, edx
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46EFA0
                jmp     def_47711F      ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_47717E:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                xor     edi, edi        ; jumptable 0047711F case 1
                mov     eax, [ebp+var_4]
                test    eax, eax
                jle     short loc_477192
                mov     ebx, 1

loc_47718C:                             ; CODE XREF: _Tprovform_Button1Click+138↓j
                add     edi, ebx
                inc     ebx
                dec     eax
                jnz     short loc_47718C

loc_477192:                             ; CODE XREF: _Tprovform_Button1Click+12D↑j
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46EFA0
                jmp     def_47711F      ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_4771A6:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                xor     ebx, ebx        ; jumptable 0047711F case 2

loc_4771A8:                             ; CODE XREF: _Tprovform_Button1Click+17B↓j
                lea     eax, [ebp+var_20]
                push    eax
                mov     edx, 8
                sub     edx, ebx
                mov     ecx, 1
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_20]
                mov     edx, offset _str_1_3.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_4771D5
                inc     ebx
                cmp     ebx, 8
                jnz     short loc_4771A8

loc_4771D5:                             ; CODE XREF: _Tprovform_Button1Click+175↑j
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, ebx
                call    sub_46EFA0
                mov     eax, [ebp+var_10]
                call    sub_46EE5C
                mov     edi, eax
                jmp     def_47711F      ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_4771F3:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                mov     edi, [ebp+var_4] ; jumptable 0047711F case 3
                imul    edi, ebx
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46EFA0
                jmp     def_47711F      ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_47720D:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                xor     edi, edi        ; jumptable 0047711F case 4
                mov     ebx, 1

loc_477214:                             ; CODE XREF: _Tprovform_Button1Click+1E3↓j
                lea     eax, [ebp+var_24]
                push    eax
                mov     ecx, 2
                mov     edx, ebx
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_24]
                mov     edx, offset _str_01.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_477237
                inc     edi

loc_477237:                             ; CODE XREF: _Tprovform_Button1Click+1DC↑j
                inc     ebx
                cmp     ebx, 9
                jnz     short loc_477214
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46EFA0
                mov     eax, [ebp+var_10]
                call    sub_46EE5C
                mov     edi, eax
                jmp     def_47711F      ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_47725B:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                lea     eax, [ebp+var_2C] ; jumptable 0047711F case 5
                push    eax
                mov     ecx, 4
                mov     edx, 5
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_2C]
                call    sub_46EE5C
                lea     edx, [ebp+var_28]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     eax, [ebp+var_28]
                push    eax
                lea     eax, [ebp+var_34]
                push    eax
                mov     ecx, 4
                mov     edx, 1
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_34]
                call    sub_46EE5C
                lea     edx, [ebp+var_30]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_30] ; void *
                lea     eax, [ebp+var_14] ; int
                pop     ecx             ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     eax, [ebp+var_14] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                mov     ebx, eax
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, ebx
                call    sub_46EFA0
                mov     eax, [ebp+var_10]
                call    sub_46EE5C
                mov     edi, eax
                jmp     def_47711F      ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_4772DF:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                xor     edi, edi        ; jumptable 0047711F case 6
                mov     ebx, 1

loc_4772E6:                             ; CODE XREF: _Tprovform_Button1Click+2B5↓j
                lea     eax, [ebp+var_38]
                push    eax
                mov     ecx, 1
                mov     edx, ebx
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_38]
                mov     edx, offset _str_1_3.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_477309
                inc     edi

loc_477309:                             ; CODE XREF: _Tprovform_Button1Click+2AE↑j
                inc     ebx
                cmp     ebx, 9
                jnz     short loc_4772E6
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46EFA0
                mov     eax, [ebp+var_10]
                call    sub_46EE5C
                mov     edi, eax
                jmp     def_47711F      ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_47732D:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                lea     eax, [ebp+var_14] ; jumptable 0047711F case 7
                mov     edx, offset _str_00000000.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                lea     eax, [ebp+var_3C]
                push    eax
                mov     ecx, 8
                sub     ecx, ebx
                lea     edx, [ebx+1]
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_3C]
                push    eax
                lea     eax, [ebp+var_40]
                push    eax
                mov     ecx, ebx
                mov     edx, 1
                mov     eax, [ebp+var_14]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     edx, [ebp+var_40] ; void *
                lea     eax, [ebp+var_10] ; int
                pop     ecx             ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     eax, [ebp+var_10]
                call    sub_46EE5C
                mov     edi, eax
                jmp     def_47711F      ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_477382:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                mov     edi, [ebp+var_4] ; jumptable 0047711F case 8
                imul    edi, ebx
                lea     ecx, [ebp+var_10]
                mov     edx, 10h
                mov     eax, edi
                call    sub_46EFA0
                jmp     def_47711F      ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_47739C:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                xor     edi, edi        ; jumptable 0047711F case 9
                mov     ebx, 1

loc_4773A3:                             ; CODE XREF: _Tprovform_Button1Click+385↓j
                lea     eax, [ebp+var_44]
                push    eax
                mov     ecx, 1
                mov     edx, ebx
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_44]
                push    eax
                lea     eax, [ebp+var_48]
                push    eax
                mov     ecx, 1
                mov     edx, ebx
                mov     eax, [ebp+var_C]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     edx, [ebp+var_48]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_4773D9
                inc     edi

loc_4773D9:                             ; CODE XREF: _Tprovform_Button1Click+37E↑j
                inc     ebx
                cmp     ebx, 9
                jnz     short loc_4773A3
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46EFA0
                mov     eax, [ebp+var_10]
                call    sub_46EE5C
                mov     edi, eax
                jmp     def_47711F      ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_4773FD:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                lea     eax, [ebp+var_14] ; jumptable 0047711F case 10
                mov     edx, offset _str_00000000.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                lea     eax, [ebp+var_4C]
                push    eax
                mov     ecx, ebx
                mov     edx, 1
                mov     eax, [ebp+var_14]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_4C]
                push    eax
                lea     eax, [ebp+var_50]
                push    eax
                mov     ecx, 8
                sub     ecx, ebx
                mov     edx, 1
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     edx, [ebp+var_50] ; void *
                lea     eax, [ebp+var_10] ; int
                pop     ecx             ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     eax, [ebp+var_10]
                call    sub_46EE5C
                mov     edi, eax
                jmp     def_47711F      ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_477454:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                mov     ebx, 7          ; jumptable 0047711F case 11

loc_477459:                             ; CODE XREF: _Tprovform_Button1Click+42C↓j
                lea     eax, [ebp+var_54]
                push    eax
                mov     edx, 8
                sub     edx, ebx
                mov     ecx, 1
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_54]
                mov     edx, offset _str_0_5.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_477486
                dec     ebx
                cmp     ebx, 0FFFFFFFFh
                jnz     short loc_477459

loc_477486:                             ; CODE XREF: _Tprovform_Button1Click+426↑j
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, ebx
                call    sub_46EFA0
                mov     eax, [ebp+var_10]
                call    sub_46EE5C
                mov     edi, eax
                jmp     def_47711F      ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_4774A4:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                xor     edi, edi        ; jumptable 0047711F case 12
                mov     ebx, 1

loc_4774AB:                             ; CODE XREF: _Tprovform_Button1Click+47A↓j
                lea     eax, [ebp+var_58]
                push    eax
                mov     ecx, 2
                mov     edx, ebx
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_58]
                mov     edx, offset _str_11.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_4774CE
                inc     edi

loc_4774CE:                             ; CODE XREF: _Tprovform_Button1Click+473↑j
                inc     ebx
                cmp     ebx, 9
                jnz     short loc_4774AB
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46EFA0
                mov     eax, [ebp+var_10]
                call    sub_46EE5C
                mov     edi, eax
                jmp     short def_47711F ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_4774EF:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                lea     eax, [ebp+var_14] ; jumptable 0047711F case 13
                mov     edx, offset _str_00000000.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                lea     eax, [ebp+var_5C]
                push    eax
                mov     ecx, ebx
                mov     edx, 1
                mov     eax, [ebp+var_14]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_5C]
                push    eax
                lea     eax, [ebp+var_60]
                push    eax
                mov     ecx, 8
                sub     ecx, ebx
                mov     edx, 1
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     edx, [ebp+var_60] ; void *
                lea     eax, [ebp+var_10] ; int
                pop     ecx             ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     eax, [ebp+var_10]
                call    sub_46EE5C
                mov     edi, eax
                jmp     short def_47711F ; jumptable 0047711F default case
; ---------------------------------------------------------------------------

loc_477543:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47711F↑o
                mov     edi, [ebp+var_4] ; jumptable 0047711F case 14
                imul    edi, ebx
                lea     ecx, [ebp+var_10]
                mov     edx, 10h
                mov     eax, edi
                call    sub_46EFA0

def_47711F:                             ; CODE XREF: _Tprovform_Button1Click+C1↑j
                                        ; _Tprovform_Button1Click+121↑j ...
                cmp     ds:dword_48BC60, 2 ; jumptable 0047711F default case
                jnz     short loc_477571
                mov     edx, [ebp+var_10] ; System::AnsiString
                mov     eax, [esi+314h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     short loc_477589
; ---------------------------------------------------------------------------

loc_477571:                             ; CODE XREF: _Tprovform_Button1Click+507↑j
                lea     edx, [ebp+var_64]
                mov     eax, edi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_64] ; System::AnsiString
                mov     eax, [esi+314h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_477589:                             ; CODE XREF: _Tprovform_Button1Click+517↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_4775C5

loc_477596:                             ; CODE XREF: _Tprovform_Button1Click+56B↓j
                lea     eax, [ebp+var_64]
                mov     edx, 12h
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_1C]
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_14]

; __fastcall Dbxmetadatareader::TDBXDataTypeDescription::IsFixedLength(void)
@Dbxmetadatareader@TDBXDataTypeDescription@IsFixedLength$qqrv:
                mov     edx, 4
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_4775BE:                             ; DATA XREF: _Tprovform_Button1Click+18↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_477596
; ---------------------------------------------------------------------------

loc_4775C5:                             ; CODE XREF: _Tprovform_Button1Click+565↑j
                                        ; DATA XREF: _Tprovform_Button1Click+539↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `Button2Click` — `Tprovform` @ `0x477610`

```asm
_Tprovform_Button2Click proc near       ; DATA XREF: CODE:00476184↑o

var_34          = dword ptr -34h
var_30          = dword ptr -30h
var_2C          = dword ptr -2Ch
var_28          = dword ptr -28h
var_24          = dword ptr -24h
var_20          = dword ptr -20h
var_1C          = dword ptr -1Ch
var_18          = dword ptr -18h
var_14          = dword ptr -14h
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                mov     ecx, 6

loc_477618:                             ; CODE XREF: _Tprovform_Button2Click+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_477618
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], eax
                xor     eax, eax
                push    ebp
                push    offset loc_477840
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                xor     eax, eax
                push    ebp
                push    offset loc_47778F
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                cmp     ds:dword_48BC60, 2
                jnz     loc_4776E5
                mov     ds:dword_48BC60, 0Ah
                lea     edx, [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+308h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C]
                call    sub_46EE5C
                lea     edx, [ebp+var_8]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_14]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+304h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_14]
                call    sub_46EE5C
                lea     edx, [ebp+var_10]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_10] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_1C]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+314h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_1C]
                call    sub_46EE5C
                lea     edx, [ebp+var_18]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_18] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     loc_477785
; ---------------------------------------------------------------------------

loc_4776E5:                             ; CODE XREF: _Tprovform_Button2Click+39↑j
                mov     ds:dword_48BC60, 2
                lea     edx, [ebp+var_24]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+308h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_24] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                lea     ecx, [ebp+var_20]
                mov     edx, 8
                call    sub_46EFA0
                mov     edx, [ebp+var_20] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_2C]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+304h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_2C] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                lea     ecx, [ebp+var_28]
                mov     edx, 8
                call    sub_46EFA0
                mov     edx, [ebp+var_28] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_34]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+314h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_34] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                lea     ecx, [ebp+var_30]
                mov     edx, 8
                call    sub_46EFA0
                mov     edx, [ebp+var_30] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_477785:                             ; CODE XREF: _Tprovform_Button2Click+D0↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                jmp     short loc_4777D2
; ---------------------------------------------------------------------------

loc_47778F:                             ; DATA XREF: _Tprovform_Button2Click+27↑o
                jmp     @System@@HandleAnyException$qqrv ; System::__linkproc__ HandleAnyException(void)
; ---------------------------------------------------------------------------
                mov     eax, [ebp+var_4]
                mov     eax, [eax+314h] ; this
                mov     edx, offset _str_error.Text ; System::AnsiString
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebp+var_4]
                mov     eax, [eax+304h] ; this
                mov     edx, offset _str_0_6.Text ; System::AnsiString
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebp+var_4]
                mov     eax, [eax+308h] ; this
                mov     edx, offset _str_0_6.Text ; System::AnsiString
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                call    @System@@DoneExcept$qqrv ; System::__linkproc__ DoneExcept(void)

loc_4777D2:                             ; CODE XREF: _Tprovform_Button2Click+17D↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_477847

loc_4777DF:                             ; CODE XREF: _Tprovform_Button2Click+235↓j
                lea     eax, [ebp+var_34]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_30]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_2C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_28]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_24]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_20]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_1C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_18]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_14]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_10]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_477840:                             ; DATA XREF: _Tprovform_Button2Click+19↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_4777DF
; ---------------------------------------------------------------------------

loc_477847:                             ; CODE XREF: _Tprovform_Button2Click+22F↑j
                                        ; DATA XREF: _Tprovform_Button2Click+1CA↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `FormCreate` — `Tprovform` @ `0x47786c`

```asm
_Tprovform_FormCreate proc near         ; DATA XREF: CODE:00476197↑o
                mov     ds:dword_48BC60, 0Ah
                retn
```

## `SpeedButton1Click` — `Tprovform` @ `0x477878`

```asm
_Tprovform_SpeedButton1Click proc near  ; DATA XREF: CODE:004761A8↑o

var_34          = dword ptr -34h
var_30          = dword ptr -30h
var_2C          = dword ptr -2Ch
var_28          = dword ptr -28h
var_24          = dword ptr -24h
var_20          = dword ptr -20h
var_1C          = dword ptr -1Ch
var_18          = dword ptr -18h
var_14          = dword ptr -14h
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                mov     ecx, 6

loc_477880:                             ; CODE XREF: _Tprovform_SpeedButton1Click+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_477880
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], eax
                xor     eax, eax
                push    ebp
                push    offset loc_477ADD
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 8
                jz      short loc_4778C8
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 0Eh
                jnz     short loc_4778CF

loc_4778C8:                             ; CODE XREF: _Tprovform_SpeedButton1Click+38↑j
                mov     ebx, 10h
                jmp     short loc_4778D4
; ---------------------------------------------------------------------------

loc_4778CF:                             ; CODE XREF: _Tprovform_SpeedButton1Click+4E↑j
                mov     ebx, 8

loc_4778D4:                             ; CODE XREF: _Tprovform_SpeedButton1Click+55↑j
                xor     eax, eax
                push    ebp
                push    offset loc_477A2C
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                cmp     ds:dword_48BC60, 2
                jnz     loc_477985
                mov     ds:dword_48BC60, 0Ah
                lea     edx, [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+308h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C]
                call    sub_46EE5C
                lea     edx, [ebp+var_8]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_14]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+304h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_14]
                call    sub_46EE5C
                lea     edx, [ebp+var_10]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_10] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_1C]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+314h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_1C]
                call    sub_46EE5C
                lea     edx, [ebp+var_18]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_18] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     loc_477A22
; ---------------------------------------------------------------------------

loc_477985:                             ; CODE XREF: _Tprovform_SpeedButton1Click+71↑j
                mov     ds:dword_48BC60, 2
                lea     edx, [ebp+var_24]
                mov     eax, [ebp+var_4]
                mov     esi, [eax+308h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_24] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                lea     ecx, [ebp+var_20]
                mov     edx, 8
                call    sub_46EFA0
                mov     edx, [ebp+var_20] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_2C]
                mov     eax, [ebp+var_4]
                mov     esi, [eax+304h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_2C] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                lea     ecx, [ebp+var_28]
                mov     edx, 8
                call    sub_46EFA0
                mov     edx, [ebp+var_28] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_34]
                mov     eax, [ebp+var_4]
                mov     esi, [eax+314h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_34] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                lea     ecx, [ebp+var_30]
                mov     edx, ebx
                call    sub_46EFA0
                mov     edx, [ebp+var_30] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_477A22:                             ; CODE XREF: _Tprovform_SpeedButton1Click+108↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                jmp     short loc_477A6F
; ---------------------------------------------------------------------------

loc_477A2C:                             ; DATA XREF: _Tprovform_SpeedButton1Click+5F↑o
                jmp     @System@@HandleAnyException$qqrv ; System::__linkproc__ HandleAnyException(void)
; ---------------------------------------------------------------------------
                mov     eax, [ebp+var_4]
                mov     eax, [eax+314h] ; this
                mov     edx, offset _str_error_0.Text ; System::AnsiString
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebp+var_4]
                mov     eax, [eax+304h] ; this
                mov     edx, offset _str_0_7.Text ; System::AnsiString
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebp+var_4]
                mov     eax, [eax+308h] ; this
                mov     edx, offset _str_0_7.Text ; System::AnsiString
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                call    @System@@DoneExcept$qqrv ; System::__linkproc__ DoneExcept(void)

loc_477A6F:                             ; CODE XREF: _Tprovform_SpeedButton1Click+1B2↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_477AE4

loc_477A7C:                             ; CODE XREF: _Tprovform_SpeedButton1Click+26A↓j
                lea     eax, [ebp+var_34]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_30]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_2C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_28]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_24]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_20]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_1C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_18]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_14]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_10]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_477ADD:                             ; DATA XREF: _Tprovform_SpeedButton1Click+19↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_477A7C
; ---------------------------------------------------------------------------

loc_477AE4:                             ; CODE XREF: _Tprovform_SpeedButton1Click+264↑j
                                        ; DATA XREF: _Tprovform_SpeedButton1Click+1FF↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `FormCreate` — `TFormPerforator000000` @ `0x479350`

```asm
_TFormPerforator000000_FormCreate proc near ; DATA XREF: CODE:0047891E↑o

var_B8          = dword ptr -0B8h
var_B4          = dword ptr -0B4h
var_B0          = dword ptr -0B0h
var_AC          = dword ptr -0ACh
var_A8          = dword ptr -0A8h
var_A4          = dword ptr -0A4h
var_A0          = dword ptr -0A0h
var_9C          = dword ptr -9Ch
var_98          = dword ptr -98h
var_94          = dword ptr -94h
var_90          = dword ptr -90h
var_8C          = dword ptr -8Ch
var_88          = dword ptr -88h
var_84          = dword ptr -84h
var_80          = dword ptr -80h
var_7C          = dword ptr -7Ch
var_78          = dword ptr -78h
var_74          = dword ptr -74h
var_70          = dword ptr -70h
var_6C          = dword ptr -6Ch
var_68          = dword ptr -68h
var_64          = dword ptr -64h
var_60          = dword ptr -60h
var_5C          = dword ptr -5Ch
var_58          = dword ptr -58h
var_54          = dword ptr -54h
var_50          = dword ptr -50h
var_4C          = dword ptr -4Ch
var_48          = dword ptr -48h
var_44          = dword ptr -44h
var_40          = dword ptr -40h
var_3C          = dword ptr -3Ch
var_38          = dword ptr -38h
var_34          = dword ptr -34h
var_30          = dword ptr -30h
var_2C          = dword ptr -2Ch
var_28          = dword ptr -28h
var_24          = dword ptr -24h
var_20          = dword ptr -20h
var_1C          = dword ptr -1Ch
var_18          = dword ptr -18h
var_14          = dword ptr -14h
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                mov     ecx, 17h

loc_479358:                             ; CODE XREF: _TFormPerforator000000_FormCreate+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_479358
                push    ebx
                push    esi
                push    edi
                mov     esi, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47A659
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     dword ptr [esi+0C38h], 808080h
                xor     eax, eax
                mov     [esi+0C3Ch], eax
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___19.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___20.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___21.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___22.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___23.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___24.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___25.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___27.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___24.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___24.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___24.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___24.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___24.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___28.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___29.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___30.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___29.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___31.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___32.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___29.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___24.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___33.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___34.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___19.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [esi+0C24h] ; int
                mov     edx, offset _str___34.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     eax, [esi+0C24h]
                call    unknown_libname_84 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     ebx, eax
                test    ebx, ebx
                jle     short loc_47956A
                mov     edi, 1

loc_47954A:                             ; CODE XREF: _TFormPerforator000000_FormCreate+218↓j
                lea     eax, [esi+0C24h]
                call    j_unknown_libname_85_0
                mov     edx, [esi+0C24h]
                mov     dl, [edx+edi-1]
                add     dl, 41h ; 'A'
                mov     [eax+edi-1], dl
                inc     edi
                dec     ebx
                jnz     short loc_47954A

loc_47956A:                             ; CODE XREF: _TFormPerforator000000_FormCreate+1F3↑j
                mov     dword ptr [esi+0C28h], offset sub_47922C
                mov     dword ptr [esi+0C2Ch], offset sub_479330
                mov     dword ptr [esi+0C34h], offset sub_479234
                mov     dword ptr [esi+0C30h], offset sub_479338
                mov     byte ptr [esi+61Ah], 0
                mov     byte ptr [esi+61Bh], 0
                mov     byte ptr [esi+616h], 0
                mov     byte ptr [esi+61Ch], 0
                mov     byte ptr [esi+61Eh], 1
                mov     byte ptr [esi+5FAh], 0
                lea     eax, [esi+5F0h]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     edx, [ebp+var_4]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_4]
                lea     eax, [esi+5F4h]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     edx, [ebp+var_8]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                lea     eax, [ebp+var_8] ; int
                mov     edx, offset _str_____________.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     word ptr [esi+0C20h], 0
                mov     eax, ds:dword_48BC70
                push    eax             ; char
                push    1               ; Controls::TWinControl *
                mov     ecx, 100h       ; int
                mov     edx, offset _str_NN__777_F_F__1_.Text ; int
                mov     eax, [esi+5B0h] ; this
                call    sub_46F96C
                mov     eax, esi        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                sub     eax, 186h
                push    eax
                push    3               ; nIndex
                call    GetSystemMetrics
                add     eax, 14h
                pop     edx
                call    sub_46EE54
                mov     edx, eax        ; int
                mov     cl, 3
                mov     eax, [esi+5B0h] ; this
                call    sub_46F85C
                mov     dl, 30h ; '0'
                mov     eax, [esi+3CCh]
                call    sub_46F954
                mov     eax, ds:dword_48BC70
                push    eax             ; char
                push    0               ; Controls::TWinControl *
                mov     ecx, 100h       ; int
                mov     edx, offset _str_NN__11111111111.Text ; int
                mov     eax, [esi+3CCh] ; this
                call    sub_46F96C
                mov     cl, 2
                mov     edx, 16h
                mov     eax, [esi+3CCh] ; this
                call    sub_46F7E0
                mov     eax, [esi+3CCh]
                call    sub_46F95C
                mov     dl, 30h ; '0'
                mov     eax, [esi+3D0h]
                call    sub_46F954
                mov     eax, ds:dword_48BC70
                push    eax             ; char
                push    0               ; Controls::TWinControl *
                mov     ecx, 100h       ; int
                mov     edx, offset _str_NN__11111111.Text ; int
                mov     eax, [esi+3D0h] ; this
                call    sub_46F96C
                mov     cl, 2
                mov     edx, 16h
                mov     eax, [esi+3D0h] ; this
                call    sub_46F7E0
                mov     eax, [esi+3D0h]
                call    sub_46F95C
                mov     dl, 30h ; '0'
                mov     eax, [esi+3D4h]
                call    sub_46F954
                mov     eax, ds:dword_48BC70
                push    eax             ; char
                push    0               ; Controls::TWinControl *
                mov     ecx, 100h       ; int
                mov     edx, offset _str_NN__11111111.Text ; int
                mov     eax, [esi+3D4h] ; this
                call    sub_46F96C
                mov     cl, 2
                mov     edx, 16h
                mov     eax, [esi+3D4h] ; this
                call    sub_46F7E0
                mov     eax, [esi+3D4h]
                call    sub_46F95C
                push    offset sub_46F214 ; int
                mov     cx, 2           ; int
                mov     dx, 1           ; int
                mov     eax, [esi+5B0h] ; this
                call    sub_473614
                push    offset sub_46F214 ; int
                mov     cx, 2           ; int
                mov     dx, 1           ; int
                mov     eax, [esi+3CCh] ; this
                call    sub_473614
                push    offset sub_46F214 ; int
                mov     cx, 2           ; int
                mov     dx, 1           ; int
                mov     eax, [esi+3D0h] ; this
                call    sub_473614
                push    offset sub_46F214 ; int
                mov     cx, 2           ; int
                mov     dx, 1           ; int
                mov     eax, [esi+3D4h] ; this
                call    sub_473614
                mov     eax, [esi+5B0h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [esi+5D4h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [esi+5D4h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [esi+5B4h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [esi+5B4h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [esi+444h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, off_43CADC
                mov     [esi+5FCh], eax
                xor     edi, edi

loc_4797D9:                             ; CODE XREF: _TFormPerforator000000_FormCreate+755↓j
                mov     ecx, [esi+548h]
                mov     dl, 1
                mov     eax, [esi+5FCh]
                call    dword ptr [eax+2Ch]
                mov     ebx, eax
                mov     [esi+edi*4+670h], ebx
                mov     edx, [esi+548h]
                mov     eax, ebx
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                xor     edx, edx        ; int
                mov     eax, [esi+edi*4+670h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                imul    ebx, edi, 0Dh
                mov     edx, ebx        ; int
                mov     eax, [esi+edi*4+670h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                lea     edx, [ebp+var_10]
                lea     eax, [edi+3E8h] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_10] ; void *
                lea     eax, [ebp+var_C] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_C]
                mov     eax, [esi+edi*4+670h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     eax, [esi+5B0h]
                mov     edx, [eax+68h]
                mov     eax, [esi+edi*4+670h]
                call    unknown_libname_834 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                xor     edx, edx
                mov     eax, [esi+edi*4+670h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+670h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx
                mov     eax, [esi+edi*4+670h]
                call    unknown_libname_684 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     ecx, [esi+54Ch]
                mov     dl, 1
                mov     eax, [esi+5FCh]
                call    dword ptr [eax+2Ch]
                mov     [esi+edi*4+690h], eax
                mov     edx, [esi+54Ch]
                mov     eax, [esi+edi*4+690h]
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                xor     edx, edx        ; int
                mov     eax, [esi+edi*4+690h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, ebx        ; int
                mov     eax, [esi+edi*4+690h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                lea     edx, [ebp+var_18]
                lea     eax, [edi+44Ch] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_18] ; void *
                lea     eax, [ebp+var_14] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_14]
                mov     eax, [esi+edi*4+690h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     eax, [esi+5B0h]
                mov     edx, [eax+68h]
                mov     eax, [esi+edi*4+690h]
                call    unknown_libname_834 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                xor     edx, edx
                mov     eax, [esi+edi*4+690h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+690h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx
                mov     eax, [esi+edi*4+690h]
                call    unknown_libname_684 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     ecx, [esi+514h]
                mov     dl, 1
                mov     eax, [esi+5FCh]
                call    dword ptr [eax+2Ch]
                mov     [esi+edi*4+6B0h], eax
                mov     edx, [esi+514h]
                mov     eax, [esi+edi*4+6B0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                xor     edx, edx        ; int
                mov     eax, [esi+edi*4+6B0h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, ebx        ; int
                mov     eax, [esi+edi*4+6B0h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                lea     edx, [ebp+var_20]
                lea     eax, [edi+4B0h] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_20] ; void *
                lea     eax, [ebp+var_1C] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_1C]
                mov     eax, [esi+edi*4+6B0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     eax, [esi+5B0h]
                mov     edx, [eax+68h]
                mov     eax, [esi+edi*4+6B0h]
                call    unknown_libname_834 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                xor     edx, edx
                mov     eax, [esi+edi*4+6B0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+6B0h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx
                mov     eax, [esi+edi*4+6B0h]
                call    unknown_libname_684 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     ecx, [esi+510h]
                mov     dl, 1
                mov     eax, [esi+5FCh]
                call    dword ptr [eax+2Ch]
                mov     [esi+edi*4+6D0h], eax
                mov     edx, [esi+510h]
                mov     eax, [esi+edi*4+6D0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                xor     edx, edx        ; int
                mov     eax, [esi+edi*4+6D0h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, ebx        ; int
                mov     eax, [esi+edi*4+6D0h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                lea     edx, [ebp+var_28]
                lea     eax, [edi+514h] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_28] ; void *
                lea     eax, [ebp+var_24] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_24]
                mov     eax, [esi+edi*4+6D0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     eax, [esi+5B0h]
                mov     edx, [eax+68h]
                mov     eax, [esi+edi*4+6D0h]
                call    unknown_libname_834 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                xor     edx, edx
                mov     eax, [esi+edi*4+6D0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+6D0h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx
                mov     eax, [esi+edi*4+6D0h]
                call    unknown_libname_684 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                inc     edi
                cmp     edi, 8
                jnz     loc_4797D9
                mov     edi, 1

loc_479AB0:                             ; CODE XREF: _TFormPerforator000000_FormCreate+8AC↓j
                mov     ecx, [esi+59Ch]
                mov     dl, 1
                mov     eax, [esi+5FCh]
                call    dword ptr [eax+2Ch]
                mov     ebx, eax
                mov     [esi+edi*4+644h], ebx
                mov     edx, [esi+59Ch]
                mov     eax, ebx
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 2          ; int
                mov     eax, [esi+edi*4+644h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                imul    edx, edi, 0Dh
                sub     edx, 0Ch        ; int
                mov     eax, [esi+edi*4+644h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                lea     edx, [ebp+var_30]
                mov     eax, edi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_30] ; void *
                lea     eax, [ebp+var_2C] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_2C]
                mov     eax, [esi+edi*4+644h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     eax, [esi+5B0h]
                mov     edx, [eax+68h]
                mov     eax, [esi+edi*4+644h]
                call    unknown_libname_834 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+644h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx
                mov     eax, [esi+edi*4+644h]
                call    unknown_libname_684 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     ecx, [esi+4F8h]
                mov     dl, 1
                mov     eax, [esi+5FCh]
                call    dword ptr [eax+2Ch]
                mov     ebx, eax
                mov     [esi+edi*4+658h], ebx
                mov     edx, [esi+4F8h]
                mov     eax, ebx
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 2          ; int
                mov     eax, [esi+edi*4+658h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                imul    edx, edi, 0Dh
                sub     edx, 0Ch        ; int
                mov     eax, [esi+edi*4+658h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                lea     edx, [ebp+var_38]
                mov     eax, edi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_38] ; void *
                lea     eax, [ebp+var_34] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_34]
                mov     eax, [esi+edi*4+658h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     eax, [esi+5B0h]
                mov     edx, [eax+68h]
                mov     eax, [esi+edi*4+658h]
                call    unknown_libname_834 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+658h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx
                mov     eax, [esi+edi*4+658h]
                call    unknown_libname_684 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                inc     edi
                cmp     edi, 6
                jnz     loc_479AB0
                xor     edi, edi

loc_479C04:                             ; CODE XREF: _TFormPerforator000000_FormCreate+A90↓j
                mov     ecx, [esi+444h]
                mov     dl, 1
                mov     eax, [esi+5FCh]
                call    dword ptr [eax+2Ch]
                mov     ebx, eax
                mov     [esi+edi*4+6F0h], ebx
                mov     edx, [esi+444h]
                mov     eax, ebx
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 0A1h       ; int
                mov     eax, [esi+edi*4+6F0h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, 25h ; '%'  ; int
                mov     eax, [esi+edi*4+6F0h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     edx, 0Dh        ; int
                mov     eax, [esi+edi*4+6F0h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                imul    edx, edi, 0Dh
                add     edx, 0C9h       ; int
                mov     eax, [esi+edi*4+6F0h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1
                mov     eax, [esi+edi*4+6F0h]
                call    @Stdctrls@TCustomLabel@SetAlignment$qqr18Classes@TAlignment ; Stdctrls::TCustomLabel::SetAlignment(Classes::TAlignment)
                xor     edx, edx
                mov     eax, [esi+edi*4+6F0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+5Ch]
                lea     edx, [ebp+var_3C]
                mov     eax, edi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                lea     eax, [ebp+var_3C] ; int
                mov     edx, offset _str___0.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_3C] ; System::AnsiString
                mov     eax, [esi+edi*4+6F0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_44]
                lea     eax, [edi+3E8h] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_44] ; void *
                lea     eax, [ebp+var_40] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_40]
                mov     eax, [esi+edi*4+6F0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+6F0h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     ecx, [esi+49Ch]
                mov     dl, 1
                mov     eax, [esi+5FCh]
                call    dword ptr [eax+2Ch]
                mov     ebx, eax
                mov     [esi+edi*4+708h], ebx
                mov     edx, [esi+49Ch]
                mov     eax, ebx
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 0A4h       ; int
                mov     eax, [esi+edi*4+708h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, 25h ; '%'  ; int
                mov     eax, [esi+edi*4+708h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     edx, 0Dh        ; int
                mov     eax, [esi+edi*4+708h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                imul    edx, edi, 0Dh
                add     edx, 0A9h       ; int
                mov     eax, [esi+edi*4+708h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1
                mov     eax, [esi+edi*4+708h]
                call    @Stdctrls@TCustomLabel@SetAlignment$qqr18Classes@TAlignment ; Stdctrls::TCustomLabel::SetAlignment(Classes::TAlignment)
                xor     edx, edx
                mov     eax, [esi+edi*4+708h]
                mov     ecx, [eax]
                call    dword ptr [ecx+5Ch]
                lea     edx, [ebp+var_48]
                mov     eax, edi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                lea     eax, [ebp+var_48] ; int
                mov     edx, offset _str___0.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_48] ; System::AnsiString
                mov     eax, [esi+edi*4+708h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_50]
                lea     eax, [edi+44Ch] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_50] ; void *
                lea     eax, [ebp+var_4C] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_4C]
                mov     eax, [esi+edi*4+708h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+708h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                inc     edi
                cmp     edi, 6
                jnz     loc_479C04
                mov     eax, off_43D378
                mov     [esi+600h], eax
                xor     edi, edi

loc_479DF3:                             ; CODE XREF: _TFormPerforator000000_FormCreate+1111↓j
                mov     ecx, [esi+444h]
                mov     dl, 1
                mov     eax, [esi+5FCh]
                call    dword ptr [eax+2Ch]
                mov     ebx, eax
                mov     [esi+edi*4+720h], ebx
                mov     edx, [esi+444h]
                mov     eax, ebx
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                xor     edx, edx        ; int
                mov     eax, [esi+edi*4+720h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, 1Eh        ; int
                mov     eax, [esi+edi*4+720h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     edx, 0Dh        ; int
                mov     eax, [esi+edi*4+720h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                imul    edx, edi, 0Dh
                add     edx, 30h ; '0'  ; int
                mov     eax, [esi+edi*4+720h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1
                mov     eax, [esi+edi*4+720h]
                call    @Stdctrls@TCustomLabel@SetAlignment$qqr18Classes@TAlignment ; Stdctrls::TCustomLabel::SetAlignment(Classes::TAlignment)
                xor     edx, edx
                mov     eax, [esi+edi*4+720h]
                mov     ecx, [eax]
                call    dword ptr [ecx+5Ch]
                mov     edx, offset _str___0.Text ; System::AnsiString
                mov     eax, [esi+edi*4+720h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_58]
                lea     eax, [edi+7D0h] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_58] ; void *
                lea     eax, [ebp+var_54] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_54]
                mov     eax, [esi+edi*4+720h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+720h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     eax, [esi+edi*4+720h]
                mov     eax, [eax+68h]
                mov     edx, [esi+0C38h]
                call    unknown_libname_438 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [esi+edi*4+720h]
                mov     [eax+12Ch], esi
                mov     dword ptr [eax+128h], offset _TFormPerforator000000_lRegName1Click
                mov     ecx, [esi+444h]
                mov     dl, 1
                mov     eax, [esi+600h]
                call    dword ptr [eax+2Ch]
                mov     ebx, eax
                mov     [esi+edi*4+7A0h], ebx
                mov     edx, [esi+444h]
                mov     eax, ebx
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                xor     edx, edx        ; int
                mov     eax, [esi+edi*4+7A0h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, 1Ch        ; int
                mov     eax, [esi+edi*4+7A0h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     edx, 0Dh        ; int
                mov     eax, [esi+edi*4+7A0h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                imul    edx, edi, 0Dh
                add     edx, 30h ; '0'  ; int
                mov     eax, [esi+edi*4+7A0h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1
                mov     eax, [esi+edi*4+7A0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+5Ch]
                xor     edx, edx
                mov     eax, [esi+edi*4+7A0h] ; this
                call    @Stdctrls@TCustomEdit@SetBorderStyle$qqr22Forms@TFormBorderStyle ; Stdctrls::TCustomEdit::SetBorderStyle(Forms::TFormBorderStyle)
                lea     edx, [ebp+var_60]
                lea     eax, [edi+7D0h] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_60] ; void *
                lea     eax, [ebp+var_5C] ; int
                mov     edx, offset _str_edit.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_5C]
                mov     eax, [esi+edi*4+7A0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+7A0h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, 0FF00000Fh
                mov     eax, [esi+edi*4+7A0h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                lea     edx, [ebp+var_68]
                mov     eax, edi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_68] ; void *
                lea     eax, [ebp+var_64] ; int
                mov     edx, offset _str________.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_64] ; System::AnsiString
                mov     eax, [esi+edi*4+7A0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     edx, edx
                mov     eax, [esi+edi*4+7A0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     eax, [esi+edi*4+7A0h]
                mov     [eax+12Ch], esi
                mov     dword ptr [eax+128h], offset _TFormPerforator000000_lRegED1Click
                mov     [eax+21Ch], esi
                mov     dword ptr [eax+218h], offset _TFormPerforator000000_lRegED1Change
                mov     ecx, [esi+444h]
                mov     dl, 1
                mov     eax, [esi+5FCh]
                call    dword ptr [eax+2Ch]
                mov     ebx, eax
                mov     [esi+edi*4+740h], ebx
                mov     edx, [esi+444h]
                mov     eax, ebx
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 0A8h       ; int
                mov     eax, [esi+edi*4+740h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, 1Eh        ; int
                mov     eax, [esi+edi*4+740h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     edx, 0Dh        ; int
                mov     eax, [esi+edi*4+740h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                imul    edx, edi, 0Dh
                add     edx, 30h ; '0'  ; int
                mov     eax, [esi+edi*4+740h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1
                mov     eax, [esi+edi*4+740h]
                call    @Stdctrls@TCustomLabel@SetAlignment$qqr18Classes@TAlignment ; Stdctrls::TCustomLabel::SetAlignment(Classes::TAlignment)
                xor     edx, edx
                mov     eax, [esi+edi*4+740h]
                mov     ecx, [eax]
                call    dword ptr [ecx+5Ch]
                mov     edx, offset _str___0.Text ; System::AnsiString
                mov     eax, [esi+edi*4+740h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_70]
                lea     eax, [edi+7D8h] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_70] ; void *
                lea     eax, [ebp+var_6C] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_6C]
                mov     eax, [esi+edi*4+740h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+740h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     eax, [esi+edi*4+740h]
                mov     eax, [eax+68h]
                mov     edx, [esi+0C38h]
                call    unknown_libname_438 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [esi+edi*4+740h]
                mov     [eax+12Ch], esi
                mov     dword ptr [eax+128h], offset _TFormPerforator000000_lRegName1Click
                mov     ecx, [esi+444h]
                mov     dl, 1
                mov     eax, [esi+600h]
                call    dword ptr [eax+2Ch]
                mov     ebx, eax
                mov     [esi+edi*4+7C0h], ebx
                mov     edx, [esi+444h]
                mov     eax, ebx
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 0A8h       ; int
                mov     eax, [esi+edi*4+7C0h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, 1Ch        ; int
                mov     eax, [esi+edi*4+7C0h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     edx, 0Dh        ; int
                mov     eax, [esi+edi*4+7C0h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                imul    edx, edi, 0Dh
                add     edx, 30h ; '0'  ; int
                mov     eax, [esi+edi*4+7C0h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1
                mov     eax, [esi+edi*4+7C0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+5Ch]
                xor     edx, edx
                mov     eax, [esi+edi*4+7C0h] ; this
                call    @Stdctrls@TCustomEdit@SetBorderStyle$qqr22Forms@TFormBorderStyle ; Stdctrls::TCustomEdit::SetBorderStyle(Forms::TFormBorderStyle)
                lea     edx, [ebp+var_78]
                lea     eax, [edi+7D8h] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_78] ; void *
                lea     eax, [ebp+var_74] ; int
                mov     edx, offset _str_edit.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_74]
                mov     eax, [esi+edi*4+7C0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+7C0h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, 0FF00000Fh
                mov     eax, [esi+edi*4+7C0h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                lea     edx, [ebp+var_80]
                lea     eax, [edi+8]    ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_80] ; void *
                lea     eax, [ebp+var_7C] ; int
                mov     edx, offset _str_______0.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_7C] ; System::AnsiString
                mov     eax, [esi+edi*4+7C0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     edx, edx
                mov     eax, [esi+edi*4+7C0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     eax, [esi+edi*4+7C0h]
                mov     [eax+12Ch], esi
                mov     dword ptr [eax+128h], offset _TFormPerforator000000_lRegED1Click
                mov     [eax+21Ch], esi
                mov     dword ptr [eax+218h], offset _TFormPerforator000000_lRegED1Change
                mov     ecx, [esi+49Ch]
                mov     dl, 1
                mov     eax, [esi+5FCh]
                call    dword ptr [eax+2Ch]
                mov     ebx, eax
                mov     [esi+edi*4+760h], ebx
                mov     edx, [esi+49Ch]
                mov     eax, ebx
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 12h        ; int
                mov     eax, [esi+edi*4+760h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, 0Dh        ; int
                mov     eax, [esi+edi*4+760h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     edx, 0Dh        ; int
                mov     eax, [esi+edi*4+760h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                imul    edx, edi, 0Dh
                add     edx, 10h        ; int
                mov     eax, [esi+edi*4+760h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1
                mov     eax, [esi+edi*4+760h]
                call    @Stdctrls@TCustomLabel@SetAlignment$qqr18Classes@TAlignment ; Stdctrls::TCustomLabel::SetAlignment(Classes::TAlignment)
                lea     edx, [ebp+var_84]
                mov     eax, edi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                lea     eax, [ebp+var_84] ; int
                mov     edx, offset _str___0.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_84] ; System::AnsiString
                mov     eax, [esi+edi*4+760h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_8C]
                lea     eax, [edi+834h] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_8C] ; void *
                lea     eax, [ebp+var_88] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_88]
                mov     eax, [esi+edi*4+760h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+760h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     eax, [esi+edi*4+760h]
                mov     eax, [eax+68h]
                mov     edx, [esi+0C38h]
                call    unknown_libname_438 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     ecx, [esi+49Ch]
                mov     dl, 1
                mov     eax, [esi+5FCh]
                call    dword ptr [eax+2Ch]
                mov     ebx, eax
                mov     [esi+edi*4+780h], ebx
                mov     edx, [esi+49Ch]
                mov     eax, ebx
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 0BBh       ; int
                mov     eax, [esi+edi*4+780h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, 0Fh        ; int
                mov     eax, [esi+edi*4+780h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     edx, 0Dh        ; int
                mov     eax, [esi+edi*4+780h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                imul    edx, edi, 0Dh
                add     edx, 10h        ; int
                mov     eax, [esi+edi*4+780h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1
                mov     eax, [esi+edi*4+780h]
                call    @Stdctrls@TCustomLabel@SetAlignment$qqr18Classes@TAlignment ; Stdctrls::TCustomLabel::SetAlignment(Classes::TAlignment)
                lea     edx, [ebp+var_90]
                lea     eax, [edi+8]    ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                lea     eax, [ebp+var_90] ; int
                mov     edx, offset _str___0.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_90] ; System::AnsiString
                mov     eax, [esi+edi*4+780h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_98]
                lea     eax, [edi+83Ch] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_98] ; void *
                lea     eax, [ebp+var_94] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_94]
                mov     eax, [esi+edi*4+780h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     dl, 1           ; bool
                mov     eax, [esi+edi*4+780h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     eax, [esi+edi*4+780h]
                mov     eax, [eax+68h]
                mov     edx, [esi+0C38h]
                call    unknown_libname_438 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                inc     edi
                cmp     edi, 8
                jnz     loc_479DF3
                lea     edx, [ebp+var_9C]
                mov     eax, [esi+5B0h]
                mov     eax, [eax+68h]  ; this
                call    @Graphics@TFont@GetName$qqrv ; Graphics::TFont::GetName(void)
                mov     eax, [ebp+var_9C]
                mov     edx, offset _str_Fixedsys_0.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_47A4B3
                mov     eax, [esi+398h]
                mov     eax, [eax+68h]  ; this
                mov     edx, offset _str_Arial_Cyr.Text ; System::AnsiString
                call    @Graphics@TFont@SetName$qqrx17System@AnsiString ; Graphics::TFont::SetName(System::AnsiString)
                mov     eax, [esi+398h]
                mov     eax, [eax+68h]  ; this
                mov     edx, 0FFFFFFF5h ; int
                call    @Graphics@TFont@SetHeight$qqri ; Graphics::TFont::SetHeight(int)

loc_47A4B3:                             ; CODE XREF: _TFormPerforator000000_FormCreate+113B↑j
                mov     eax, esi
                call    _TFormPerforator000000_FormReset
                call    @System@ParamCount$qqrv ; System::ParamCount(void)
                test    eax, eax
                jle     loc_47A5FC
                lea     edx, [ebp+var_A0]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                mov     eax, [ebp+var_A0] ; System::AnsiString
                call    @Sysutils@FileExists$qqrx17System@AnsiString ; Sysutils::FileExists(System::AnsiString)
                test    al, al
                jz      loc_47A5A5
                lea     edx, [ebp+var_A4]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                mov     edx, [ebp+var_A4]
                mov     eax, esi
                call    _TFormPerforator000000_LoadAll
                test    al, al
                jz      short loc_47A54E
                lea     edx, [esi+5F0h]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                push    dword ptr [esi+5F4h]
                push    offset _str____.Text
                push    dword ptr [esi+5F0h]
                lea     eax, [ebp+var_A8]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_A8] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     loc_47A5F5
; ---------------------------------------------------------------------------

loc_47A54E:                             ; CODE XREF: _TFormPerforator000000_FormCreate+11B9↑j
                push    10h             ; uType
                push    offset _str_________________13.Text
                lea     edx, [ebp+var_B0]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                push    [ebp+var_B0]
                push    offset _str_________________14.Text
                push    offset _str_________________15.Text
                lea     eax, [ebp+var_AC]
                mov     edx, 4
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_AC]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47A8C0 ; lpCaption
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_47A5F5
; ---------------------------------------------------------------------------

loc_47A5A5:                             ; CODE XREF: _TFormPerforator000000_FormCreate+1194↑j
                push    10h             ; uType
                push    offset dword_47A8D0
                lea     edx, [ebp+var_B8]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                push    [ebp+var_B8]
                push    offset dword_47A8F0
                lea     eax, [ebp+var_B4]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_B4]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47A8C0 ; lpCaption
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)

loc_47A5F5:                             ; CODE XREF: _TFormPerforator000000_FormCreate+11F9↑j
                                        ; _TFormPerforator000000_FormCreate+1253↑j
                mov     eax, esi
                call    sub_47BBE0

loc_47A5FC:                             ; CODE XREF: _TFormPerforator000000_FormCreate+1171↑j
                mov     eax, ds:off_48A430
                mov     eax, [eax]
                mov     [eax+134h], esi
                mov     dword ptr [eax+130h], offset _TFormPerforator000000_DoShowHint
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47A660

loc_47A620:                             ; CODE XREF: _TFormPerforator000000_FormCreate+130E↓j
                lea     eax, [ebp+var_B8]
                mov     edx, 7
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_9C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_98]
                mov     edx, 24h ; '$'
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_8]

; __fastcall Dbxmetadatareader::TDBXDataTypeDescription::IsBestMatch(void)
@Dbxmetadatareader@TDBXDataTypeDescription@IsBestMatch$qqrv:
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_47A659:                             ; DATA XREF: _TFormPerforator000000_FormCreate+17↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47A620
; ---------------------------------------------------------------------------

loc_47A660:                             ; CODE XREF: _TFormPerforator000000_FormCreate+1308↑j
                                        ; DATA XREF: _TFormPerforator000000_FormCreate+12CB↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `ShowHint` — `TFormPerforator000000` @ `0x47a8f4`

_Функция схлопнута в листинге._

## `DoShowHint` — `TFormPerforator000000` @ `0x47a8f8`

```asm
_TFormPerforator000000_DoShowHint proc near ; DATA XREF: CODE:0047893E↑o
                                        ; _TFormPerforator000000_FormCreate+12B9↑o

var_4           = dword ptr -4
arg_0           = dword ptr  8

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                push    esi
                push    edi
                mov     edi, edx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47AA63
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebp+arg_0]
                mov     eax, [eax]
                mov     esi, [ebx+440h]
                cmp     eax, esi
                jnz     loc_47AA4D
                mov     eax, [ebx+608h]
                mov     edx, offset _str__RLD.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47A94C
                lea     eax, [esi+80h]
                mov     edx, offset _str_1______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     loc_47AA0E
; ---------------------------------------------------------------------------

loc_47A94C:                             ; CODE XREF: _TFormPerforator000000_DoShowHint+3D↑j
                mov     eax, [ebx+608h]
                mov     edx, offset _str__CCE.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47A973
                lea     eax, [esi+80h]
                mov     edx, offset _str_1_______________0.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     loc_47AA0E
; ---------------------------------------------------------------------------

loc_47A973:                             ; CODE XREF: _TFormPerforator000000_DoShowHint+64↑j
                mov     eax, [ebx+608h]
                mov     edx, offset _str_CO.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47A997
                lea     eax, [esi+80h]
                mov     edx, offset _str_1_______________1.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_47AA0E
; ---------------------------------------------------------------------------

loc_47A997:                             ; CODE XREF: _TFormPerforator000000_DoShowHint+8B↑j
                mov     eax, [ebx+608h]
                mov     edx, offset _str__OE.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47A9BB
                lea     eax, [esi+80h]
                mov     edx, offset _str_1_______________2.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_47AA0E
; ---------------------------------------------------------------------------

loc_47A9BB:                             ; CODE XREF: _TFormPerforator000000_DoShowHint+AF↑j
                mov     eax, [ebx+608h]
                mov     edx, offset _str_C0.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47A9DF
                lea     eax, [esi+80h]
                mov     edx, offset _str_________________16.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_47AA0E
; ---------------------------------------------------------------------------

loc_47A9DF:                             ; CODE XREF: _TFormPerforator000000_DoShowHint+D3↑j
                mov     eax, [ebx+608h]
                mov     edx, offset _str__0E.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47AA03
                lea     eax, [esi+80h]
                mov     edx, offset _str_0______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_47AA0E
; ---------------------------------------------------------------------------

loc_47AA03:                             ; CODE XREF: _TFormPerforator000000_DoShowHint+F7↑j
                lea     eax, [esi+80h]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)

loc_47AA0E:                             ; CODE XREF: _TFormPerforator000000_DoShowHint+4F↑j
                                        ; _TFormPerforator000000_DoShowHint+76↑j ...
                mov     eax, [ebx+440h]
                mov     edx, [eax+80h]
                mov     eax, offset _str___35.Text
                call    unknown_libname_86 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     esi, eax
                lea     eax, [ebp+var_4]
                push    eax
                mov     ecx, esi
                dec     ecx
                mov     eax, [ebx+440h]
                mov     eax, [eax+80h]
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, edi
                mov     edx, [ebp+var_4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)

loc_47AA4D:                             ; CODE XREF: _TFormPerforator000000_DoShowHint+27↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47AA6A

loc_47AA5A:                             ; CODE XREF: _TFormPerforator000000_DoShowHint+170↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47AA63:                             ; DATA XREF: _TFormPerforator000000_DoShowHint+F↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47AA5A
; ---------------------------------------------------------------------------

loc_47AA6A:                             ; CODE XREF: _TFormPerforator000000_DoShowHint+16A↑j
                                        ; DATA XREF: _TFormPerforator000000_DoShowHint+15D↑o
                pop     edi
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn    4
```

## `MenuEnterMKClick` — `TFormPerforator000000` @ `0x47bed8`

```asm
_TFormPerforator000000_MenuEnterMKClick proc near
                                        ; CODE XREF: _TFormPerforator000000_MKMemo1DblClick+18↓p
                                        ; _TFormPerforator000000_TabSheet1Enter+1A↓p
                                        ; DATA XREF: ...
                push    ebx
                push    esi
                mov     ebx, eax
                mov     eax, [ebx+444h] ; this
                cmp     byte ptr [eax+57h], 0
                jz      short loc_47BF39
                xor     edx, edx        ; bool
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 82h        ; int
                mov     cl, 2
                mov     eax, [ebx+5B0h] ; this
                call    sub_46F85C
                mov     eax, [ebx+5B0h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+5D4h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+5D4h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+5B4h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)

loc_47BF39:                             ; CODE XREF: _TFormPerforator000000_MenuEnterMKClick+E↑j
                mov     edx, [ebx+438h] ; Comctrls::TTabSheet *
                mov     eax, [ebx+398h] ; this
                call    @Comctrls@TPageControl@SetActivePage$qqrp18Comctrls@TTabSheet ; Comctrls::TPageControl::SetActivePage(Comctrls::TTabSheet *)
                xor     edx, edx        ; bool
                mov     eax, [ebx+32Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+348h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+350h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+3F8h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+37Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+374h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+394h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+320h] ; this
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                xor     edx, edx
                mov     eax, [ebx+3B8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3C0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3BCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3C8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+5E4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+40Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+368h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+36Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46ECA4
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47C038
                mov     eax, esi
                call    sub_473D34

loc_47C038:                             ; CODE XREF: _TFormPerforator000000_MenuEnterMKClick+157↑j
                mov     eax, ebx
                call    sub_47BBE0
                pop     esi
                pop     ebx
                retn
```

## `MenuExecMKClick` — `TFormPerforator000000` @ `0x47c044`

```asm
_TFormPerforator000000_MenuExecMKClick proc near
                                        ; CODE XREF: _TFormPerforator000000_MKMemo1DblClick:loc_481C73↓p
                                        ; _TFormPerforator000000_TabSheet1Enter+11↓p
                                        ; DATA XREF: ...
                push    ebx
                push    esi
                mov     ebx, eax
                mov     eax, [ebx+444h]
                cmp     byte ptr [eax+57h], 0
                jnz     short loc_47C0CE
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 19Ch
                mov     eax, 14h
                call    sub_46EE54
                mov     edx, eax        ; int
                mov     cl, 2
                mov     eax, [ebx+5B0h] ; this
                call    sub_46F85C
                mov     eax, [ebx+5B0h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+5D4h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+5D4h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+5B4h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+5B4h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+444h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+444h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)

loc_47C0CE:                             ; CODE XREF: _TFormPerforator000000_MenuExecMKClick+E↑j
                mov     edx, [ebx+438h] ; Comctrls::TTabSheet *
                mov     eax, [ebx+398h] ; this
                call    @Comctrls@TPageControl@SetActivePage$qqrp18Comctrls@TTabSheet ; Comctrls::TPageControl::SetActivePage(Comctrls::TTabSheet *)
                mov     dl, 1           ; bool
                mov     eax, [ebx+324h] ; this
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+32Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+348h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+350h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+3F8h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+37Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+374h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+394h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1
                mov     eax, [ebx+3B8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+3C0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+5E4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3BCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+3C8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+40Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+368h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+36Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46ECA4
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47C1CD
                mov     eax, esi
                call    sub_473D34

loc_47C1CD:                             ; CODE XREF: _TFormPerforator000000_MenuExecMKClick+180↑j
                mov     eax, ebx
                call    sub_47BBE0
                pop     esi
                pop     ebx
                retn
```

## `MenuExitClick` — `TFormPerforator000000` @ `0x47c1d8`

```asm
_TFormPerforator000000_MenuExitClick proc near ; DATA XREF: CODE:0047897C↑o
                call    @Forms@TCustomForm@Close$qqrv ; Forms::TCustomForm::Close(void)
                retn
```

## `LoadAll` — `TFormPerforator000000` @ `0x47c1e0`

```asm
_TFormPerforator000000_LoadAll proc near
                                        ; CODE XREF: _TFormPerforator000000_FormCreate+11B2↑p
                                        ; _TFormPerforator000000_MenuOpenClick+DF↓p
                                        ; DATA XREF: ...

var_1DC         = dword ptr -1DCh
var_1D8         = byte ptr -1D8h
var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                add     esp, 0FFFFFE24h
                push    ebx
                push    esi
                push    edi
                xor     ecx, ecx
                mov     [ebp+var_1DC], ecx
                mov     [ebp+var_8], ecx
                mov     [ebp+var_C], ecx
                mov     [ebp+var_4], edx
                mov     esi, eax
                mov     eax, [ebp+var_4]
                call    @System@@LStrAddRef$qqrpv ; System::__linkproc__ LStrAddRef(void *)
                xor     eax, eax
                push    ebp
                push    offset loc_47C4A4
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     edx, [ebp+var_4]
                lea     eax, [ebp+var_1D8]
                call    @System@@Assign$qqrr15System@TTextRecx17System@AnsiString ; System::__linkproc__ Assign(System::TTextRec &,System::AnsiString)
                lea     eax, [ebp+var_1D8]
                call    @System@@ResetText$qqrr15System@TTextRec ; System::__linkproc__ ResetText(System::TTextRec &)
                mov     bl, 1
                test    bl, bl
                jz      short loc_47C246
                lea     edx, [ebp+var_8]
                lea     eax, [ebp+var_1D8]
                call    sub_46F698
                test    al, al
                jnz     short loc_47C24A

loc_47C246:                             ; CODE XREF: _TFormPerforator000000_LoadAll+52↑j
                xor     eax, eax
                jmp     short loc_47C24C
; ---------------------------------------------------------------------------

loc_47C24A:                             ; CODE XREF: _TFormPerforator000000_LoadAll+64↑j
                mov     al, 1

loc_47C24C:                             ; CODE XREF: _TFormPerforator000000_LoadAll+68↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C267
                lea     edx, [ebp+var_1D8]
                mov     eax, [esi+5B0h] ; this
                call    sub_47077C
                test    al, al
                jnz     short loc_47C26B

loc_47C267:                             ; CODE XREF: _TFormPerforator000000_LoadAll+70↑j
                xor     eax, eax
                jmp     short loc_47C26D
; ---------------------------------------------------------------------------

loc_47C26B:                             ; CODE XREF: _TFormPerforator000000_LoadAll+85↑j
                mov     al, 1

loc_47C26D:                             ; CODE XREF: _TFormPerforator000000_LoadAll+89↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C285
                lea     edx, [ebp+var_8]
                lea     eax, [ebp+var_1D8]
                call    sub_46F698
                test    al, al
                jnz     short loc_47C289

loc_47C285:                             ; CODE XREF: _TFormPerforator000000_LoadAll+91↑j
                xor     eax, eax
                jmp     short loc_47C28B
; ---------------------------------------------------------------------------

loc_47C289:                             ; CODE XREF: _TFormPerforator000000_LoadAll+A3↑j
                mov     al, 1

loc_47C28B:                             ; CODE XREF: _TFormPerforator000000_LoadAll+A7↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C2A6
                lea     edx, [ebp+var_1D8]
                mov     eax, [esi+3CCh] ; this
                call    sub_47077C
                test    al, al
                jnz     short loc_47C2AA

loc_47C2A6:                             ; CODE XREF: _TFormPerforator000000_LoadAll+AF↑j
                xor     eax, eax
                jmp     short loc_47C2AC
; ---------------------------------------------------------------------------

loc_47C2AA:                             ; CODE XREF: _TFormPerforator000000_LoadAll+C4↑j
                mov     al, 1

loc_47C2AC:                             ; CODE XREF: _TFormPerforator000000_LoadAll+C8↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C2C4
                lea     edx, [ebp+var_8]
                lea     eax, [ebp+var_1D8]
                call    sub_46F698
                test    al, al
                jnz     short loc_47C2C8

loc_47C2C4:                             ; CODE XREF: _TFormPerforator000000_LoadAll+D0↑j
                xor     eax, eax
                jmp     short loc_47C2CA
; ---------------------------------------------------------------------------

loc_47C2C8:                             ; CODE XREF: _TFormPerforator000000_LoadAll+E2↑j
                mov     al, 1

loc_47C2CA:                             ; CODE XREF: _TFormPerforator000000_LoadAll+E6↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C2E5
                lea     edx, [ebp+var_1D8]
                mov     eax, [esi+3D0h] ; this
                call    sub_47077C
                test    al, al
                jnz     short loc_47C2E9

loc_47C2E5:                             ; CODE XREF: _TFormPerforator000000_LoadAll+EE↑j
                xor     eax, eax
                jmp     short loc_47C2EB
; ---------------------------------------------------------------------------

loc_47C2E9:                             ; CODE XREF: _TFormPerforator000000_LoadAll+103↑j
                mov     al, 1

loc_47C2EB:                             ; CODE XREF: _TFormPerforator000000_LoadAll+107↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C303
                lea     edx, [ebp+var_8]
                lea     eax, [ebp+var_1D8]
                call    sub_46F698
                test    al, al
                jnz     short loc_47C307

loc_47C303:                             ; CODE XREF: _TFormPerforator000000_LoadAll+10F↑j
                xor     eax, eax
                jmp     short loc_47C309
; ---------------------------------------------------------------------------

loc_47C307:                             ; CODE XREF: _TFormPerforator000000_LoadAll+121↑j
                mov     al, 1

loc_47C309:                             ; CODE XREF: _TFormPerforator000000_LoadAll+125↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C324
                lea     edx, [ebp+var_1D8]
                mov     eax, [esi+3D4h] ; this
                call    sub_47077C
                test    al, al
                jnz     short loc_47C328

loc_47C324:                             ; CODE XREF: _TFormPerforator000000_LoadAll+12D↑j
                xor     eax, eax
                jmp     short loc_47C32A
; ---------------------------------------------------------------------------

loc_47C328:                             ; CODE XREF: _TFormPerforator000000_LoadAll+142↑j
                mov     al, 1

loc_47C32A:                             ; CODE XREF: _TFormPerforator000000_LoadAll+146↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C345
                lea     edx, [ebp+var_1D8]
                mov     eax, [esi+5B0h]
                call    sub_473FC4
                test    al, al
                jnz     short loc_47C349

loc_47C345:                             ; CODE XREF: _TFormPerforator000000_LoadAll+14E↑j
                xor     eax, eax
                jmp     short loc_47C34B
; ---------------------------------------------------------------------------

loc_47C349:                             ; CODE XREF: _TFormPerforator000000_LoadAll+163↑j
                mov     al, 1

loc_47C34B:                             ; CODE XREF: _TFormPerforator000000_LoadAll+167↑j
                mov     ebx, eax
                xor     edi, edi

loc_47C34F:                             ; CODE XREF: _TFormPerforator000000_LoadAll+19F↓j
                lea     edx, [ebp+var_C]
                lea     eax, [ebp+var_1D8]
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                lea     eax, [ebp+var_1D8]
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                movzx   eax, di
                mov     eax, [esi+eax*4+7A0h] ; this
                mov     edx, [ebp+var_C] ; System::AnsiString
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                inc     edi
                cmp     di, 10h
                jnz     short loc_47C34F
                xor     edi, edi

loc_47C383:                             ; CODE XREF: _TFormPerforator000000_LoadAll+268↓j
                lea     edx, [ebp+var_C]
                lea     eax, [ebp+var_1D8]
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                lea     eax, [ebp+var_1D8]
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47C3F8
                movzx   eax, di
                mov     eax, [esi+eax*4+7A0h]
                mov     dl, 1
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                movzx   eax, di
                mov     eax, [esi+eax*4+670h]
                mov     dl, 1
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                movzx   eax, di
                mov     eax, [esi+eax*4+6B0h]
                mov     dl, 1
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                movzx   eax, di
                mov     eax, [esi+eax*4+760h]
                mov     eax, [eax+68h]
                mov     edx, [esi+0C3Ch]
                call    unknown_libname_438 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                jmp     short loc_47C443
; ---------------------------------------------------------------------------

loc_47C3F8:                             ; CODE XREF: _TFormPerforator000000_LoadAll+1C9↑j
                movzx   eax, di
                mov     eax, [esi+eax*4+7A0h]
                xor     edx, edx
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                movzx   eax, di
                mov     eax, [esi+eax*4+670h]
                xor     edx, edx
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                movzx   eax, di
                mov     eax, [esi+eax*4+6B0h]
                xor     edx, edx
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                movzx   eax, di
                mov     eax, [esi+eax*4+760h]
                mov     eax, [eax+68h]
                mov     edx, [esi+0C38h]
                call    unknown_libname_438 ; BDS 2005-2007 and Delphi6-7 Visual Component Library

loc_47C443:                             ; CODE XREF: _TFormPerforator000000_LoadAll+216↑j
                inc     edi
                cmp     di, 10h
                jnz     loc_47C383
                lea     eax, [ebp+var_1D8]
                call    @System@@Close$qqrr15System@TTextRec ; System::__linkproc__ Close(System::TTextRec &)
                lea     ecx, [ebp+var_1DC]
                movsx   edx, word ptr [esi+0C20h]
                mov     eax, [esi+5B0h]
                call    sub_473E78
                mov     edx, [ebp+var_1DC] ; System::AnsiString
                mov     eax, esi        ; int
                call    sub_482C1C
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47C4AB

loc_47C48B:                             ; CODE XREF: _TFormPerforator000000_LoadAll+2C9↓j
                lea     eax, [ebp+var_1DC]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_C]
                mov     edx, 3
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_47C4A4:                             ; DATA XREF: _TFormPerforator000000_LoadAll+2A↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47C48B
; ---------------------------------------------------------------------------

loc_47C4AB:                             ; CODE XREF: _TFormPerforator000000_LoadAll+2C3↑j
                                        ; DATA XREF: _TFormPerforator000000_LoadAll+2A6↑o
                mov     eax, ebx
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuOpenClick` — `TFormPerforator000000` @ `0x47c4c0`

```asm
_TFormPerforator000000_MenuOpenClick proc near
                                        ; CODE XREF: _TFormPerforator000000_SBOpenClick↓p
                                        ; DATA XREF: CODE:00478990↑o

var_20          = dword ptr -20h
var_1C          = dword ptr -1Ch
var_18          = dword ptr -18h
var_14          = dword ptr -14h
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                xor     ecx, ecx
                push    ecx
                push    ecx
                push    ecx
                push    ecx
                push    ecx
                push    ecx
                push    ecx
                push    ecx
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47C6F4
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebx+5B0h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jnz     short loc_47C52C
                mov     eax, [ebx+3CCh] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jnz     short loc_47C52C
                mov     eax, [ebx+3D0h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jnz     short loc_47C52C
                mov     eax, [ebx+3D4h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jnz     short loc_47C52C
                mov     eax, [ebx+5D4h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jz      short loc_47C55B

loc_47C52C:                             ; CODE XREF: _TFormPerforator000000_MenuOpenClick+2E↑j
                                        ; _TFormPerforator000000_MenuOpenClick+3D↑j ...
                push    23h ; '#'       ; uType
                mov     ecx, offset dword_47C704 ; lpCaption
                mov     edx, offset dword_47C720 ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                sub     eax, 2
                jz      loc_47C6B4
                sub     eax, 4
                jnz     short loc_47C55B
                mov     edx, esi
                mov     eax, ebx        ; this
                call    _TFormPerforator000000_MenuSaveClick

loc_47C55B:                             ; CODE XREF: _TFormPerforator000000_MenuOpenClick+6A↑j
                                        ; _TFormPerforator000000_MenuOpenClick+90↑j
                mov     eax, [ebx+354h]
                mov     edx, [eax]
                call    dword ptr [edx+3Ch]
                test    al, al
                jz      loc_47C68B
                lea     edx, [ebp+var_4]
                mov     eax, [ebx+354h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     eax, [ebp+var_4] ; System::AnsiString
                call    @Sysutils@FileExists$qqrx17System@AnsiString ; Sysutils::FileExists(System::AnsiString)
                test    al, al
                jz      loc_47C646
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+354h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     edx, [ebp+var_8]
                mov     eax, ebx
                call    _TFormPerforator000000_LoadAll
                test    al, al
                jz      short loc_47C5FA
                lea     edx, [ebp+var_C]
                mov     eax, [ebx+354h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     edx, [ebp+var_C]
                lea     eax, [ebx+5F0h]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                push    dword ptr [ebx+5F4h]
                push    offset dword_47C75C
                push    dword ptr [ebx+5F0h]
                lea     eax, [ebp+var_10]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_10] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, esi
                mov     eax, ebx
                call    _TFormPerforator000000_MenuResetClick
                jmp     loc_47C68B
; ---------------------------------------------------------------------------

loc_47C5FA:                             ; CODE XREF: _TFormPerforator000000_MenuOpenClick+E6↑j
                push    10h             ; uType
                push    offset dword_47C768
                lea     edx, [ebp+var_18]
                mov     eax, [ebx+354h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                push    [ebp+var_18]
                push    offset dword_47C784
                push    offset _str_________________19.Text
                lea     eax, [ebp+var_14]
                mov     edx, 4
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_14]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47C7C8 ; lpCaption
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_47C68B
; ---------------------------------------------------------------------------

loc_47C646:                             ; CODE XREF: _TFormPerforator000000_MenuOpenClick+C6↑j
                push    10h             ; uType
                push    offset dword_47C7D8
                lea     edx, [ebp+var_20]
                mov     eax, [ebx+354h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                push    [ebp+var_20]
                push    offset dword_47C7F8
                lea     eax, [ebp+var_1C]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_1C]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47C7C8 ; lpCaption
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)

loc_47C68B:                             ; CODE XREF: _TFormPerforator000000_MenuOpenClick+A8↑j
                                        ; _TFormPerforator000000_MenuOpenClick+135↑j ...
                mov     eax, [ebx+398h]
                mov     eax, [eax+26Ch]
                cmp     eax, [ebx+438h]
                jnz     short loc_47C6AD
                mov     eax, [ebx+5B0h]
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]

loc_47C6AD:                             ; CODE XREF: _TFormPerforator000000_MenuOpenClick+1DD↑j
                mov     eax, ebx
                call    sub_47BBE0

loc_47C6B4:                             ; CODE XREF: _TFormPerforator000000_MenuOpenClick+87↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47C6FB

loc_47C6C1:                             ; CODE XREF: _TFormPerforator000000_MenuOpenClick+239↓j
                lea     eax, [ebp+var_20]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_1C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_18]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_14]
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_C]
                mov     edx, 3
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_47C6F4:                             ; DATA XREF: _TFormPerforator000000_MenuOpenClick+16↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47C6C1
; ---------------------------------------------------------------------------

loc_47C6FB:                             ; CODE XREF: _TFormPerforator000000_MenuOpenClick+233↑j
                                        ; DATA XREF: _TFormPerforator000000_MenuOpenClick+1FC↑o
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `SaveAll` — `TFormPerforator000000` @ `0x47c7fc`

```asm
_TFormPerforator000000_SaveAll proc near
                                        ; CODE XREF: _TFormPerforator000000_MenuSaveAsClick+C6↓p
                                        ; _TFormPerforator000000_MenuSaveClick+17↓p
                                        ; DATA XREF: ...

var_1D8         = dword ptr -1D8h
var_1D4         = dword ptr -1D4h
var_1D0         = byte ptr -1D0h
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                add     esp, 0FFFFFE28h
                push    ebx
                push    esi
                push    edi
                xor     ecx, ecx
                mov     [ebp+var_1D8], ecx
                mov     [ebp+var_1D4], ecx
                mov     [ebp+var_4], edx
                mov     edi, eax
                mov     eax, [ebp+var_4]
                call    @System@@LStrAddRef$qqrpv ; System::__linkproc__ LStrAddRef(void *)
                xor     eax, eax
                push    ebp
                push    offset loc_47CA40
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     edx, [ebp+var_4]
                lea     eax, [ebp+var_1D0]
                call    @System@@Assign$qqrr15System@TTextRecx17System@AnsiString ; System::__linkproc__ Assign(System::TTextRec &,System::AnsiString)
                lea     eax, [ebp+var_1D0]
                call    @System@@RewritText$qqrr15System@TTextRec ; System::__linkproc__ RewritText(System::TTextRec &)
                mov     bl, 1
                test    bl, bl
                jz      short loc_47C864
                lea     eax, [ebp+var_1D0]
                mov     edx, offset _str_________A_B__C0.Text
                call    sub_46F670
                test    al, al
                jnz     short loc_47C868

loc_47C864:                             ; CODE XREF: _TFormPerforator000000_SaveAll+52↑j
                xor     eax, eax
                jmp     short loc_47C86A
; ---------------------------------------------------------------------------

loc_47C868:                             ; CODE XREF: _TFormPerforator000000_SaveAll+66↑j
                mov     al, 1

loc_47C86A:                             ; CODE XREF: _TFormPerforator000000_SaveAll+6A↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C885
                lea     edx, [ebp+var_1D0]
                mov     eax, [edi+5B0h] ; this
                call    sub_4706D8
                test    al, al
                jnz     short loc_47C889

loc_47C885:                             ; CODE XREF: _TFormPerforator000000_SaveAll+72↑j
                xor     eax, eax
                jmp     short loc_47C88B
; ---------------------------------------------------------------------------

loc_47C889:                             ; CODE XREF: _TFormPerforator000000_SaveAll+87↑j
                mov     al, 1

loc_47C88B:                             ; CODE XREF: _TFormPerforator000000_SaveAll+8B↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C8A5
                lea     eax, [ebp+var_1D0]
                mov     edx, offset _str_____0.Text
                call    sub_46F670
                test    al, al
                jnz     short loc_47C8A9

loc_47C8A5:                             ; CODE XREF: _TFormPerforator000000_SaveAll+93↑j
                xor     eax, eax
                jmp     short loc_47C8AB
; ---------------------------------------------------------------------------

loc_47C8A9:                             ; CODE XREF: _TFormPerforator000000_SaveAll+A7↑j
                mov     al, 1

loc_47C8AB:                             ; CODE XREF: _TFormPerforator000000_SaveAll+AB↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C8C6
                lea     edx, [ebp+var_1D0]
                mov     eax, [edi+3CCh] ; this
                call    sub_4706D8
                test    al, al
                jnz     short loc_47C8CA

loc_47C8C6:                             ; CODE XREF: _TFormPerforator000000_SaveAll+B3↑j
                xor     eax, eax
                jmp     short loc_47C8CC
; ---------------------------------------------------------------------------

loc_47C8CA:                             ; CODE XREF: _TFormPerforator000000_SaveAll+C8↑j
                mov     al, 1

loc_47C8CC:                             ; CODE XREF: _TFormPerforator000000_SaveAll+CC↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C8E6
                lea     eax, [ebp+var_1D0]
                mov     edx, offset _str_____1.Text
                call    sub_46F670
                test    al, al
                jnz     short loc_47C8EA

loc_47C8E6:                             ; CODE XREF: _TFormPerforator000000_SaveAll+D4↑j
                xor     eax, eax
                jmp     short loc_47C8EC
; ---------------------------------------------------------------------------

loc_47C8EA:                             ; CODE XREF: _TFormPerforator000000_SaveAll+E8↑j
                mov     al, 1

loc_47C8EC:                             ; CODE XREF: _TFormPerforator000000_SaveAll+EC↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C907
                lea     edx, [ebp+var_1D0]
                mov     eax, [edi+3D0h] ; this
                call    sub_4706D8
                test    al, al
                jnz     short loc_47C90B

loc_47C907:                             ; CODE XREF: _TFormPerforator000000_SaveAll+F4↑j
                xor     eax, eax
                jmp     short loc_47C90D
; ---------------------------------------------------------------------------

loc_47C90B:                             ; CODE XREF: _TFormPerforator000000_SaveAll+109↑j
                mov     al, 1

loc_47C90D:                             ; CODE XREF: _TFormPerforator000000_SaveAll+10D↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C927
                lea     eax, [ebp+var_1D0]
                mov     edx, offset _str____3.Text
                call    sub_46F670
                test    al, al
                jnz     short loc_47C92B

loc_47C927:                             ; CODE XREF: _TFormPerforator000000_SaveAll+115↑j
                xor     eax, eax
                jmp     short loc_47C92D
; ---------------------------------------------------------------------------

loc_47C92B:                             ; CODE XREF: _TFormPerforator000000_SaveAll+129↑j
                mov     al, 1

loc_47C92D:                             ; CODE XREF: _TFormPerforator000000_SaveAll+12D↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47C948
                lea     edx, [ebp+var_1D0]
                mov     eax, [edi+3D4h] ; this
                call    sub_4706D8
                test    al, al
                jnz     short loc_47C94C

loc_47C948:                             ; CODE XREF: _TFormPerforator000000_SaveAll+135↑j
                xor     eax, eax
                jmp     short loc_47C94E
; ---------------------------------------------------------------------------

loc_47C94C:                             ; CODE XREF: _TFormPerforator000000_SaveAll+14A↑j
                mov     al, 1

loc_47C94E:                             ; CODE XREF: _TFormPerforator000000_SaveAll+14E↑j
                mov     ebx, eax
                lea     edx, [ebp+var_1D4]
                mov     eax, [edi+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_1D4]
                movsx   edx, word ptr [edi+0C20h]
                mov     eax, [edi+5B0h]
                call    sub_473ED0
                lea     edx, [ebp+var_1D0]
                mov     eax, [edi+5B0h]
                call    sub_473F20
                xor     esi, esi

loc_47C98C:                             ; CODE XREF: _TFormPerforator000000_SaveAll+1C0↓j
                movzx   eax, si
                mov     eax, [edi+eax*4+7A0h] ; this
                lea     edx, [ebp+var_1D8]
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_1D8]
                lea     eax, [ebp+var_1D0]
                call    sub_404F58
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                inc     esi
                cmp     si, 10h
                jnz     short loc_47C98C
                xor     esi, esi

loc_47C9C0:                             ; CODE XREF: _TFormPerforator000000_SaveAll+202↓j
                movzx   eax, si
                mov     eax, [edi+eax*4+7A0h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_47C9E7
                mov     dl, 31h ; '1'
                lea     eax, [ebp+var_1D0]
                call    @System@@Write0Char$qqrr15System@TTextRecc ; System::__linkproc__ Write0Char(System::TTextRec &,char)
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                jmp     short loc_47C9F9
; ---------------------------------------------------------------------------

loc_47C9E7:                             ; CODE XREF: _TFormPerforator000000_SaveAll+1D5↑j
                mov     dl, 30h ; '0'
                lea     eax, [ebp+var_1D0]
                call    @System@@Write0Char$qqrr15System@TTextRecc ; System::__linkproc__ Write0Char(System::TTextRec &,char)
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)

loc_47C9F9:                             ; CODE XREF: _TFormPerforator000000_SaveAll+1E9↑j
                inc     esi
                cmp     si, 10h
                jnz     short loc_47C9C0
                lea     eax, [ebp+var_1D0]
                call    @System@@Close$qqrr15System@TTextRec ; System::__linkproc__ Close(System::TTextRec &)
                test    bl, bl
                jnz     short loc_47CA1A
                lea     eax, [ebp+var_1D0]
                call    @System@@Erase$qqrr15System@TFileRec ; System::__linkproc__ Erase(System::TFileRec &)

loc_47CA1A:                             ; CODE XREF: _TFormPerforator000000_SaveAll+211↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47CA47

loc_47CA27:                             ; CODE XREF: _TFormPerforator000000_SaveAll+249↓j
                lea     eax, [ebp+var_1D8]
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47CA40:                             ; DATA XREF: _TFormPerforator000000_SaveAll+2A↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47CA27
; ---------------------------------------------------------------------------

loc_47CA47:                             ; CODE XREF: _TFormPerforator000000_SaveAll+243↑j
                                        ; DATA XREF: _TFormPerforator000000_SaveAll+226↑o
                mov     eax, ebx
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuSaveAsClick` — `TFormPerforator000000` @ `0x47cadc`

```asm
_TFormPerforator000000_MenuSaveAsClick proc near
                                        ; CODE XREF: _TFormPerforator000000_MenuSaveClick+4E↓p
                                        ; DATA XREF: CODE:004789A4↑o

var_18          = dword ptr -18h
var_14          = dword ptr -14h
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                xor     ecx, ecx
                push    ecx
                push    ecx
                push    ecx
                push    ecx
                push    ecx
                push    ecx
                push    ebx
                push    esi
                mov     esi, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47CC49
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     bx, 7
                jmp     short loc_47CB66
; ---------------------------------------------------------------------------

loc_47CAFF:                             ; CODE XREF: _TFormPerforator000000_MenuSaveAsClick+A3↓j
                lea     edx, [ebp+var_4]
                mov     eax, [esi+358h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     eax, [ebp+var_4] ; System::AnsiString
                call    @Sysutils@FileExists$qqrx17System@AnsiString ; Sysutils::FileExists(System::AnsiString)
                test    al, al
                jz      short loc_47CB62
                push    23h ; '#'       ; uType
                push    offset _str________0.Text
                lea     edx, [ebp+var_C]
                mov     eax, [esi+358h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                push    [ebp+var_C]
                push    offset _str_________________20.Text
                lea     eax, [ebp+var_8]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_8]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47CC8C ; lpCaption
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                mov     ebx, eax
                jmp     short loc_47CB66
; ---------------------------------------------------------------------------

loc_47CB62:                             ; CODE XREF: _TFormPerforator000000_MenuSaveAsClick+3B↑j
                mov     bx, 6

loc_47CB66:                             ; CODE XREF: _TFormPerforator000000_MenuSaveAsClick+21↑j
                                        ; _TFormPerforator000000_MenuSaveAsClick+84↑j
                cmp     bx, 6
                jz      short loc_47CB85
                cmp     bx, 2
                jz      short loc_47CB85
                mov     eax, [esi+358h]
                mov     edx, [eax]
                call    dword ptr [edx+3Ch]
                test    al, al
                jnz     loc_47CAFF

loc_47CB85:                             ; CODE XREF: _TFormPerforator000000_MenuSaveAsClick+8E↑j
                                        ; _TFormPerforator000000_MenuSaveAsClick+94↑j
                cmp     bx, 6
                jnz     loc_47CC16
                lea     edx, [ebp+var_10]
                mov     eax, [esi+358h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     edx, [ebp+var_10]
                mov     eax, esi
                call    _TFormPerforator000000_SaveAll
                test    al, al
                jnz     short loc_47CBC5
                push    10h             ; uType
                mov     ecx, offset dword_47CC98 ; lpCaption
                mov     edx, offset dword_47CCA0 ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_47CC16
; ---------------------------------------------------------------------------

loc_47CBC5:                             ; CODE XREF: _TFormPerforator000000_MenuSaveAsClick+CD↑j
                lea     edx, [ebp+var_14]
                mov     eax, [esi+358h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     edx, [ebp+var_14]
                lea     eax, [esi+5F0h]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                push    dword ptr [esi+5F4h]
                push    offset dword_47CD10
                push    dword ptr [esi+5F0h]
                lea     eax, [ebp+var_18]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_18] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     edx, edx        ; bool
                mov     eax, [esi+5D4h] ; this
                call    @Stdctrls@TCustomEdit@SetModified$qqro ; Stdctrls::TCustomEdit::SetModified(bool)

loc_47CC16:                             ; CODE XREF: _TFormPerforator000000_MenuSaveAsClick+AD↑j
                                        ; _TFormPerforator000000_MenuSaveAsClick+E7↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47CC50

loc_47CC23:                             ; CODE XREF: _TFormPerforator000000_MenuSaveAsClick+172↓j
                lea     eax, [ebp+var_18]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_14]
                mov     edx, 3
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47CC49:                             ; DATA XREF: _TFormPerforator000000_MenuSaveAsClick+12↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47CC23
; ---------------------------------------------------------------------------

loc_47CC50:                             ; CODE XREF: _TFormPerforator000000_MenuSaveAsClick+16C↑j
                                        ; DATA XREF: _TFormPerforator000000_MenuSaveAsClick+142↑o
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuSaveClick` — `TFormPerforator000000` @ `0x47cd14`

```asm
_TFormPerforator000000_MenuSaveClick proc near
                                        ; CODE XREF: _TFormPerforator000000_MenuOpenClick+96↑p
                                        ; _TFormPerforator000000_FormClose+7F↓p ...
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                cmp     dword ptr [ebx+5F0h], 0
                jz      short loc_47CD5E
                mov     edx, [ebx+5F0h]
                mov     eax, ebx
                call    _TFormPerforator000000_SaveAll
                test    al, al
                jnz     short loc_47CD4E
                push    10h             ; uType
                mov     ecx, offset dword_47CD6C ; lpCaption
                mov     edx, offset dword_47CD74 ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_47CD67
; ---------------------------------------------------------------------------

loc_47CD4E:                             ; CODE XREF: _TFormPerforator000000_MenuSaveClick+1E↑j
                xor     edx, edx        ; bool
                mov     eax, [ebx+5D4h] ; this
                call    @Stdctrls@TCustomEdit@SetModified$qqro ; Stdctrls::TCustomEdit::SetModified(bool)
                pop     esi
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_47CD5E:                             ; CODE XREF: _TFormPerforator000000_MenuSaveClick+D↑j
                mov     edx, esi
                mov     eax, ebx        ; this
                call    _TFormPerforator000000_MenuSaveAsClick

loc_47CD67:                             ; CODE XREF: _TFormPerforator000000_MenuSaveClick+38↑j
                pop     esi
                pop     ebx
                retn
```

## `MenuAboutClick` — `TFormPerforator000000` @ `0x47cddc`

```asm
_TFormPerforator000000_MenuAboutClick proc near ; DATA XREF: CODE:004789CE↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47CE38
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                push    0               ; uType
                lea     eax, [ebp+var_4] ; int
                mov     ecx, [ebx+0C24h] ; void *
                mov     edx, offset _str_________________21.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     eax, [ebp+var_4]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47CE8C ; lpCaption
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47CE3F

loc_47CE2F:                             ; CODE XREF: _TFormPerforator000000_MenuAboutClick+61↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47CE38:                             ; DATA XREF: _TFormPerforator000000_MenuAboutClick+B↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47CE2F
; ---------------------------------------------------------------------------

loc_47CE3F:                             ; CODE XREF: _TFormPerforator000000_MenuAboutClick+5B↑j
                                        ; DATA XREF: _TFormPerforator000000_MenuAboutClick+4E↑o
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `FillBefore` — `TFormPerforator000000` @ `0x47ce98`

```asm
_TFormPerforator000000_FillBefore proc near
                                        ; CODE XREF: _TFormPerforator000000_FormReset+1B↓p
                                        ; _TFormPerforator000000_SwitchCSRegs+1DC↓p
                                        ; DATA XREF: ...

var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    0
                push    ebx
                push    esi
                mov     esi, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47D042
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                cmp     byte ptr [esi+5FAh], 0
                jz      short loc_47CED6
                lea     eax, [ebp+var_4]
                mov     edx, offset _str________________.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                lea     eax, [ebp+var_8]
                mov     edx, offset _str_____________.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short loc_47CEF0
; ---------------------------------------------------------------------------

loc_47CED6:                             ; CODE XREF: _TFormPerforator000000_FillBefore+20↑j
                lea     eax, [ebp+var_4]
                mov     edx, offset _str________________.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                lea     eax, [ebp+var_8]
                mov     edx, offset _str_____________.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)

loc_47CEF0:                             ; CODE XREF: _TFormPerforator000000_FillBefore+3C↑j
                xor     ebx, ebx

loc_47CEF2:                             ; CODE XREF: _TFormPerforator000000_FillBefore+6D↓j
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [esi+ebx*4+670h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                inc     ebx
                cmp     ebx, 10h
                jnz     short loc_47CEF2
                mov     ebx, 1

loc_47CF0C:                             ; CODE XREF: _TFormPerforator000000_FillBefore+87↓j
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, [esi+ebx*4+644h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                inc     ebx
                cmp     ebx, 6
                jnz     short loc_47CF0C
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, [esi+580h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, [esi+584h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, [esi+588h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [esi+550h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [esi+558h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [esi+58Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [esi+590h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [esi+594h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [esi+598h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [esi+560h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [esi+564h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [esi+568h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [esi+56Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [esi+570h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [esi+574h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [esi+578h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [esi+57Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47D049

loc_47D034:                             ; CODE XREF: _TFormPerforator000000_FillBefore+1AF↓j
                lea     eax, [ebp+var_8]
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_47D042:                             ; DATA XREF: _TFormPerforator000000_FillBefore+E↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47D034
; ---------------------------------------------------------------------------

loc_47D049:                             ; CODE XREF: _TFormPerforator000000_FillBefore+1A9↑j
                                        ; DATA XREF: _TFormPerforator000000_FillBefore+197↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `FillAfter` — `TFormPerforator000000` @ `0x47d0c4`

```asm
_TFormPerforator000000_FillAfter proc near
                                        ; CODE XREF: _TFormPerforator000000_FormReset+22↓p
                                        ; _TFormPerforator000000_SwitchCSRegs+35B↓p
                                        ; DATA XREF: ...

var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    0
                push    ebx
                push    esi
                mov     esi, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47D26E
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                cmp     byte ptr [esi+5FAh], 0
                jz      short loc_47D102
                lea     eax, [ebp+var_4]
                mov     edx, offset _str_________________0.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                lea     eax, [ebp+var_8]
                mov     edx, offset _str______________0.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short loc_47D11C
; ---------------------------------------------------------------------------

loc_47D102:                             ; CODE XREF: _TFormPerforator000000_FillAfter+20↑j
                lea     eax, [ebp+var_4]
                mov     edx, offset _str_________________0.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                lea     eax, [ebp+var_8]
                mov     edx, offset _str______________0.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)

loc_47D11C:                             ; CODE XREF: _TFormPerforator000000_FillAfter+3C↑j
                xor     ebx, ebx

loc_47D11E:                             ; CODE XREF: _TFormPerforator000000_FillAfter+6D↓j
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [esi+ebx*4+6B0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                inc     ebx
                cmp     ebx, 10h
                jnz     short loc_47D11E
                mov     ebx, 1

loc_47D138:                             ; CODE XREF: _TFormPerforator000000_FillAfter+87↓j
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, [esi+ebx*4+658h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                inc     ebx
                cmp     ebx, 6
                jnz     short loc_47D138
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, [esi+50Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, [esi+4F0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, [esi+4F4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [esi+51Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [esi+518h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___9.Text ; System::AnsiString
                mov     eax, [esi+4FCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___9.Text ; System::AnsiString
                mov     eax, [esi+500h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___9.Text ; System::AnsiString
                mov     eax, [esi+504h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___9.Text ; System::AnsiString
                mov     eax, [esi+508h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___9.Text ; System::AnsiString
                mov     eax, [esi+520h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___9.Text ; System::AnsiString
                mov     eax, [esi+524h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___9.Text ; System::AnsiString
                mov     eax, [esi+528h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___9.Text ; System::AnsiString
                mov     eax, [esi+52Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___9.Text ; System::AnsiString
                mov     eax, [esi+530h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___9.Text ; System::AnsiString
                mov     eax, [esi+534h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___9.Text ; System::AnsiString
                mov     eax, [esi+538h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___9.Text ; System::AnsiString
                mov     eax, [esi+53Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47D275

loc_47D260:                             ; CODE XREF: _TFormPerforator000000_FillAfter+1AF↓j
                lea     eax, [ebp+var_8]
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_47D26E:                             ; DATA XREF: _TFormPerforator000000_FillAfter+E↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47D260
; ---------------------------------------------------------------------------

loc_47D275:                             ; CODE XREF: _TFormPerforator000000_FillAfter+1A9↑j
                                        ; DATA XREF: _TFormPerforator000000_FillAfter+197↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `MenuResetClick` — `TFormPerforator000000` @ `0x47d2f0`

```asm
_TFormPerforator000000_MenuResetClick proc near
                                        ; CODE XREF: _TFormPerforator000000_MenuOpenClick+130↑p
                                        ; _TFormPerforator000000_SpeedButton1Click↓p
                                        ; DATA XREF: ...
                push    ebx
                mov     ebx, eax
                mov     eax, ebx
                call    _TFormPerforator000000_FormReset
                mov     eax, [ebx+220h]
                cmp     eax, [ebx+5D4h]
                jnz     short loc_47D320
                mov     edx, [ebx+60Ch]
                mov     eax, [ebx+5B0h] ; this
                call    sub_473E3C
                mov     eax, ebx        ; this
                call    sub_4825C8

loc_47D320:                             ; CODE XREF: _TFormPerforator000000_MenuResetClick+16↑j
                pop     ebx
                retn
```

## `FormReset` — `TFormPerforator000000` @ `0x47d324`

_Функция схлопнута в листинге._

## `FormClose` — `TFormPerforator000000` @ `0x47de44`

```asm
_TFormPerforator000000_FormClose proc near ; DATA XREF: CODE:00478A19↑o
                push    ebx
                push    esi
                push    edi
                mov     esi, ecx
                mov     edi, edx
                mov     ebx, eax
                mov     eax, [ebx+5B0h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jnz     short loc_47DE98
                mov     eax, [ebx+3CCh] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jnz     short loc_47DE98
                mov     eax, [ebx+3D0h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jnz     short loc_47DE98
                mov     eax, [ebx+3D4h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jnz     short loc_47DE98
                mov     eax, [ebx+5D4h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jz      short loc_47DED5

loc_47DE98:                             ; CODE XREF: _TFormPerforator000000_FormClose+16↑j
                                        ; _TFormPerforator000000_FormClose+25↑j ...
                push    23h ; '#'       ; uType
                mov     ecx, offset dword_47DEDC ; lpCaption
                mov     edx, offset dword_47DEF8 ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                sub     eax, 2
                jz      short loc_47DED2
                sub     eax, 4
                jz      short loc_47DEBF
                dec     eax
                jz      short loc_47DECD
                jmp     short loc_47DED5
; ---------------------------------------------------------------------------

loc_47DEBF:                             ; CODE XREF: _TFormPerforator000000_FormClose+74↑j
                mov     edx, edi
                mov     eax, ebx        ; this
                call    _TFormPerforator000000_MenuSaveClick
                mov     byte ptr [esi], 2
                jmp     short loc_47DED5
; ---------------------------------------------------------------------------

loc_47DECD:                             ; CODE XREF: _TFormPerforator000000_FormClose+77↑j
                mov     byte ptr [esi], 2
                jmp     short loc_47DED5
; ---------------------------------------------------------------------------

loc_47DED2:                             ; CODE XREF: _TFormPerforator000000_FormClose+6F↑j
                mov     byte ptr [esi], 0

loc_47DED5:                             ; CODE XREF: _TFormPerforator000000_FormClose+52↑j
                                        ; _TFormPerforator000000_FormClose+79↑j ...
                pop     edi
                pop     esi
                pop     ebx
                retn
```

## `MenuExecMKAndStepClick` — `TFormPerforator000000` @ `0x47df2c`

```asm
_TFormPerforator000000_MenuExecMKAndStepClick proc near
                                        ; CODE XREF: _TFormPerforator000000_SBStepClick↓p
                                        ; DATA XREF: CODE:00478A29↑o
                mov     ecx, [eax+398h]
                mov     ecx, [ecx+26Ch]
                cmp     ecx, [eax+438h]
                jnz     short locret_47DF45
                call    _TFormPerforator000000_Model

locret_47DF45:                          ; CODE XREF: _TFormPerforator000000_MenuExecMKAndStepClick+12↑j
                retn
```

## `Model` — `TFormPerforator000000` @ `0x47eb50`

```asm
_TFormPerforator000000_Model proc near  ; CODE XREF: _TFormPerforator000000_MenuExecMKAndStepClick+14↑p
                                        ; _TFormPerforator000000_Timer1Timer+13↓p
                                        ; DATA XREF: ...

var_150         = dword ptr -150h
var_14C         = dword ptr -14Ch
var_148         = dword ptr -148h
var_144         = dword ptr -144h
var_140         = dword ptr -140h
var_13C         = dword ptr -13Ch
var_138         = dword ptr -138h
var_134         = dword ptr -134h
var_130         = dword ptr -130h
var_12C         = dword ptr -12Ch
var_128         = dword ptr -128h
var_124         = dword ptr -124h
var_120         = dword ptr -120h
var_11C         = dword ptr -11Ch
var_118         = dword ptr -118h
var_114         = dword ptr -114h
var_110         = dword ptr -110h
var_10C         = dword ptr -10Ch
var_108         = dword ptr -108h
var_104         = dword ptr -104h
var_100         = dword ptr -100h
var_FC          = dword ptr -0FCh
var_F8          = dword ptr -0F8h
var_F4          = dword ptr -0F4h
var_F0          = dword ptr -0F0h
var_EC          = dword ptr -0ECh
var_E8          = dword ptr -0E8h
var_E4          = dword ptr -0E4h
var_E0          = dword ptr -0E0h
var_DC          = dword ptr -0DCh
var_D8          = dword ptr -0D8h
var_D4          = dword ptr -0D4h
var_D0          = dword ptr -0D0h
var_CC          = dword ptr -0CCh
var_C8          = dword ptr -0C8h
var_C4          = dword ptr -0C4h
var_C0          = dword ptr -0C0h
var_BC          = dword ptr -0BCh
var_B8          = dword ptr -0B8h
var_B4          = dword ptr -0B4h
var_B0          = dword ptr -0B0h
var_AC          = dword ptr -0ACh
var_A8          = dword ptr -0A8h
var_A4          = dword ptr -0A4h
var_A0          = dword ptr -0A0h
var_9C          = dword ptr -9Ch
var_98          = dword ptr -98h
var_94          = dword ptr -94h
var_90          = dword ptr -90h
var_8C          = dword ptr -8Ch
var_88          = dword ptr -88h
var_84          = dword ptr -84h
var_80          = dword ptr -80h
var_7C          = dword ptr -7Ch
var_78          = dword ptr -78h
var_74          = dword ptr -74h
var_70          = dword ptr -70h
var_6C          = dword ptr -6Ch
var_68          = dword ptr -68h
var_64          = dword ptr -64h
var_60          = dword ptr -60h
var_5C          = dword ptr -5Ch
var_58          = dword ptr -58h
var_53          = byte ptr -53h
var_52          = byte ptr -52h
var_51          = byte ptr -51h
var_50          = byte ptr -50h
var_4F          = byte ptr -4Fh
var_4E          = byte ptr -4Eh
var_4D          = byte ptr -4Dh
var_4C          = byte ptr -4Ch
var_4B          = byte ptr -4Bh
var_4A          = byte ptr -4Ah
var_49          = byte ptr -49h
var_48          = byte ptr -48h
var_47          = byte ptr -47h
var_46          = byte ptr -46h
var_45          = byte ptr -45h
var_44          = byte ptr -44h
var_43          = byte ptr -43h
var_42          = byte ptr -42h
var_41          = byte ptr -41h
var_40          = byte ptr -40h
var_3F          = byte ptr -3Fh
var_3E          = word ptr -3Eh
var_3C          = word ptr -3Ch
var_3A          = word ptr -3Ah
var_38          = word ptr -38h
var_34          = word ptr -34h
var_32          = word ptr -32h
var_30          = word ptr -30h
var_2E          = word ptr -2Eh
var_2C          = word ptr -2Ch
var_2A          = word ptr -2Ah
var_28          = word ptr -28h
var_26          = word ptr -26h
var_22          = word ptr -22h
var_20          = word ptr -20h
var_1E          = byte ptr -1Eh
var_1D          = byte ptr -1Dh
var_1C          = word ptr -1Ch
var_1A          = word ptr -1Ah
var_18          = word ptr -18h
var_15          = byte ptr -15h
var_14          = word ptr -14h
var_11          = byte ptr -11h
var_10          = byte ptr -10h
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                mov     ecx, 2Ah

loc_47EB58:                             ; CODE XREF: _TFormPerforator000000_Model+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_47EB58
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_8], edx
                mov     [ebp+var_4], eax
                lea     ebx, [ebp+var_4]
                xor     eax, eax
                push    ebp
                push    offset loc_48094B
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebx]
                mov     byte ptr [eax+61Eh], 0
                mov     [ebp+var_53], 0
                mov     [ebp+var_22], 0FFFFh
                mov     [ebp+var_38], 0FFFFh
                lea     edx, [ebp+var_58]
                mov     eax, [ebx]
                mov     eax, [eax+50Ch] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_58]
                mov     esi, [ebx]
                call    dword ptr [esi+0C2Ch]
                mov     esi, eax
                movsx   edi, si
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 2
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_2A], ax
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 3
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_3F], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 4
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_40], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 5
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_15], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 6
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_11], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 7
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                shr     eax, 1
                and     al, 3
                mov     [ebp+var_41], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 8
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_42], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 9
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_43], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 0Ah
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_44], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 0Ch
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_28], ax
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 0Dh
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_45], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 0Eh
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_46], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 0Fh
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_47], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 10h
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_48], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 11h
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_49], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 12h
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_4A], al
                mov     edx, edi
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 13h
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_4B], al
                xor     eax, eax
                mov     al, [ebp+var_42]
                shl     eax, 2
                xor     edx, edx
                mov     dl, [ebp+var_43]
                add     edx, edx
                or      ax, dx
                xor     edx, edx
                mov     dl, [ebp+var_44]
                or      ax, dx
                mov     [ebp+var_14], ax
                push    ebp
                call    sub_47E8CC
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                cmp     [ebp+var_14], 3
                jnz     short loc_47EDD5
                mov     eax, [ebx]
                cmp     byte ptr [eax+61Ah], 0
                jnz     short loc_47EDA5
                mov     edx, [ebp+var_8]
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480960 ; lpCaption
                mov     edx, offset dword_480978 ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47EDA5:                             ; CODE XREF: _TFormPerforator000000_Model+22C↑j
                mov     eax, [ebx]
                movsx   edx, word ptr [eax+618h]
                mov     eax, [ebx]
                mov     eax, [eax+3CCh]
                mov     ecx, 2
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_30], ax
                mov     [ebp+var_53], 1
                mov     eax, [ebx]
                mov     ax, [eax+618h]
                mov     [ebp+var_38], ax

loc_47EDD5:                             ; CODE XREF: _TFormPerforator000000_Model+221↑j
                mov     ax, [ebp+var_2A]
                and     ax, 7
                mov     [ebp+var_2C], ax
                movsx   eax, [ebp+var_2A]
                mov     edx, eax
                shr     edx, 6
                and     dx, 7
                mov     [ebp+var_2E], dx
                shr     eax, 3
                and     ax, 7
                mov     [ebp+var_2A], ax
                lea     edx, [ebp+var_5C]
                mov     eax, [ebx]
                mov     eax, [eax+518h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_5C]
                mov     edi, [ebx]
                call    dword ptr [edi+0C28h]
                mov     [ebp+var_20], ax
                mov     ax, [ebp+var_2C]
                add     eax, 0FFFFFFFBh
                sub     ax, 3
                jnb     short loc_47EE83
                cmp     [ebp+var_11], 0
                jnz     short loc_47EE56
                mov     edx, [ebp+var_8]
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_4809DC ; lpCaption
                mov     edx, offset dword_4809F4 ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47EE56:                             ; CODE XREF: _TFormPerforator000000_Model+2DD↑j
                cmp     [ebp+var_53], 0
                jnz     short loc_47EE83
                mov     edx, [ebp+var_8]
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480960 ; lpCaption
                mov     edx, offset dword_480AD8 ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47EE83:                             ; CODE XREF: _TFormPerforator000000_Model+2D7↑j
                                        ; _TFormPerforator000000_Model+30A↑j
                movsx   eax, [ebp+var_2C]
                cmp     eax, 7          ; switch 8 cases
                ja      def_47EE90      ; jumptable 0047EE90 default case
                jmp     jpt_47EE90[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_47EE90      dd offset loc_47EEB7    ; DATA XREF: _TFormPerforator000000_Model+340↑r
                dd offset loc_47EF09    ; jump table for switch statement
                dd offset loc_47EF7E
                dd offset loc_47EFA4
                dd offset loc_47EFED
                dd offset loc_47F036
                dd offset loc_47F080
                dd offset loc_47F0A7
; ---------------------------------------------------------------------------

loc_47EEB7:                             ; CODE XREF: _TFormPerforator000000_Model+340↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47EE90↑o
                xor     eax, eax        ; jumptable 0047EE90 case 0
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h] ; this
                lea     edx, [ebp+var_60]
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_60]
                mov     edi, [ebx]
                call    dword ptr [edi+0C28h]
                mov     [ebp+var_18], ax
                mov     ax, [ebp+var_20]
                mov     [ebp+var_1A], ax
                xor     eax, eax
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     ax, [edx+eax*2+628h]
                mov     [ebp+var_3C], ax
                mov     eax, [ebx]
                mov     ax, [eax+622h]
                mov     [ebp+var_3E], ax
                jmp     def_47EE90      ; jumptable 0047EE90 default case
; ---------------------------------------------------------------------------

loc_47EF09:                             ; CODE XREF: _TFormPerforator000000_Model+340↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47EE90↑o
                xor     eax, eax        ; jumptable 0047EE90 case 1
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h] ; this
                lea     edx, [ebp+var_64]
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_64]
                mov     edi, [ebx]
                call    dword ptr [edi+0C28h]
                mov     [ebp+var_18], ax
                xor     eax, eax
                mov     al, [ebp+var_40]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h] ; this
                lea     edx, [ebp+var_68]
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_68]
                mov     edi, [ebx]
                call    dword ptr [edi+0C28h]
                mov     [ebp+var_1A], ax
                xor     eax, eax
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     ax, [edx+eax*2+628h]
                mov     [ebp+var_3C], ax
                xor     eax, eax
                mov     al, [ebp+var_40]
                mov     edx, [ebx]
                mov     ax, [edx+eax*2+628h]
                mov     [ebp+var_3E], ax
                jmp     def_47EE90      ; jumptable 0047EE90 default case
; ---------------------------------------------------------------------------

loc_47EF7E:                             ; CODE XREF: _TFormPerforator000000_Model+340↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47EE90↑o
                mov     [ebp+var_18], 0 ; jumptable 0047EE90 case 2
                mov     ax, [ebp+var_20]
                mov     [ebp+var_1A], ax
                mov     [ebp+var_3C], 0FFFFh
                mov     eax, [ebx]
                mov     ax, [eax+622h]
                mov     [ebp+var_3E], ax
                jmp     def_47EE90      ; jumptable 0047EE90 default case
; ---------------------------------------------------------------------------

loc_47EFA4:                             ; CODE XREF: _TFormPerforator000000_Model+340↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47EE90↑o
                mov     [ebp+var_18], 0 ; jumptable 0047EE90 case 3
                xor     eax, eax
                mov     al, [ebp+var_40]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h] ; this
                lea     edx, [ebp+var_6C]
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_6C]
                mov     edi, [ebx]
                call    dword ptr [edi+0C28h]
                mov     [ebp+var_1A], ax
                mov     [ebp+var_3C], 0FFFFh
                xor     eax, eax
                mov     al, [ebp+var_40]
                mov     edx, [ebx]
                mov     ax, [edx+eax*2+628h]
                mov     [ebp+var_3E], ax
                jmp     def_47EE90      ; jumptable 0047EE90 default case
; ---------------------------------------------------------------------------

loc_47EFED:                             ; CODE XREF: _TFormPerforator000000_Model+340↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47EE90↑o
                mov     [ebp+var_18], 0 ; jumptable 0047EE90 case 4
                xor     eax, eax
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h] ; this
                lea     edx, [ebp+var_70]
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_70]
                mov     edi, [ebx]
                call    dword ptr [edi+0C28h]
                mov     [ebp+var_1A], ax
                mov     [ebp+var_3C], 0FFFFh
                xor     eax, eax
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     ax, [edx+eax*2+628h]
                mov     [ebp+var_3E], ax
                jmp     def_47EE90      ; jumptable 0047EE90 default case
; ---------------------------------------------------------------------------

loc_47F036:                             ; CODE XREF: _TFormPerforator000000_Model+340↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47EE90↑o
                mov     ax, [ebp+var_30] ; jumptable 0047EE90 case 5
                mov     [ebp+var_18], ax
                xor     eax, eax
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h] ; this
                lea     edx, [ebp+var_74]
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_74]
                mov     edi, [ebx]
                call    dword ptr [edi+0C28h]
                mov     [ebp+var_1A], ax
                mov     ax, [ebp+var_38]
                mov     [ebp+var_3C], ax
                xor     eax, eax
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     ax, [edx+eax*2+628h]
                mov     [ebp+var_3E], ax
                jmp     short def_47EE90 ; jumptable 0047EE90 default case
; ---------------------------------------------------------------------------

loc_47F080:                             ; CODE XREF: _TFormPerforator000000_Model+340↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47EE90↑o
                mov     ax, [ebp+var_30] ; jumptable 0047EE90 case 6
                mov     [ebp+var_18], ax
                mov     ax, [ebp+var_20]
                mov     [ebp+var_1A], ax
                mov     ax, [ebp+var_38]
                mov     [ebp+var_3C], ax
                mov     eax, [ebx]
                mov     ax, [eax+622h]
                mov     [ebp+var_3E], ax
                jmp     short def_47EE90 ; jumptable 0047EE90 default case
; ---------------------------------------------------------------------------

loc_47F0A7:                             ; CODE XREF: _TFormPerforator000000_Model+340↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47EE90↑o
                mov     ax, [ebp+var_30] ; jumptable 0047EE90 case 7
                mov     [ebp+var_18], ax
                mov     [ebp+var_1A], 0
                mov     ax, [ebp+var_38]
                mov     [ebp+var_3C], ax
                mov     [ebp+var_3E], 0FFFFh

def_47EE90:                             ; CODE XREF: _TFormPerforator000000_Model+33A↑j
                                        ; _TFormPerforator000000_Model+3B4↑j ...
                mov     [ebp+var_1D], 0 ; jumptable 0047EE90 default case
                mov     [ebp+var_1E], 0
                movsx   eax, [ebp+var_2A]
                cmp     eax, 7          ; switch 8 cases
                ja      def_47F0D8      ; jumptable 0047F0D8 default case
                jmp     jpt_47F0D8[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_47F0D8      dd offset loc_47F0FF    ; DATA XREF: _TFormPerforator000000_Model+588↑r
                dd offset loc_47F133    ; jump table for switch statement
                dd offset loc_47F164
                dd offset loc_47F195
                dd offset loc_47F1A3
                dd offset loc_47F1B1
                dd offset loc_47F1C2
                dd offset loc_47F1D0
; ---------------------------------------------------------------------------

loc_47F0FF:                             ; CODE XREF: _TFormPerforator000000_Model+588↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F0D8↑o
                push    ax              ; jumptable 0047F0D8 case 0
                push    bx
                pushfw
                clc
                cmp     [ebp+var_15], 0
                jz      short loc_47F10D
                stc

loc_47F10D:                             ; CODE XREF: _TFormPerforator000000_Model+5BA↑j
                mov     ax, [ebp+var_18]
                mov     bx, [ebp+var_1A]
                adc     ax, bx
                mov     [ebp+var_1C], ax
                jnb     short loc_47F122
                mov     [ebp+var_1D], 1

loc_47F122:                             ; CODE XREF: _TFormPerforator000000_Model+5CC↑j
                jno     short loc_47F128
                mov     [ebp+var_1E], 1

loc_47F128:                             ; CODE XREF: _TFormPerforator000000_Model:loc_47F122↑j
                popfw
                pop     bx
                pop     ax
                jmp     def_47F0D8      ; jumptable 0047F0D8 default case
; ---------------------------------------------------------------------------

loc_47F133:                             ; CODE XREF: _TFormPerforator000000_Model+588↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F0D8↑o
                push    ax              ; jumptable 0047F0D8 case 1
                push    bx
                pushfw
                clc
                cmp     [ebp+var_15], 0
                jnz     short loc_47F141
                stc

loc_47F141:                             ; CODE XREF: _TFormPerforator000000_Model+5EE↑j
                mov     ax, [ebp+var_1A]
                mov     bx, [ebp+var_18]
                sbb     ax, bx
                mov     [ebp+var_1C], ax
                jnb     short loc_47F156
                mov     [ebp+var_1D], 1

loc_47F156:                             ; CODE XREF: _TFormPerforator000000_Model+600↑j
                jno     short loc_47F15C
                mov     [ebp+var_1E], 1

loc_47F15C:                             ; CODE XREF: _TFormPerforator000000_Model:loc_47F156↑j
                popfw
                pop     bx
                pop     ax
                jmp     short def_47F0D8 ; jumptable 0047F0D8 default case
; ---------------------------------------------------------------------------

loc_47F164:                             ; CODE XREF: _TFormPerforator000000_Model+588↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F0D8↑o
                push    ax              ; jumptable 0047F0D8 case 2
                push    bx
                pushfw
                clc
                cmp     [ebp+var_15], 0
                jnz     short loc_47F172
                stc

loc_47F172:                             ; CODE XREF: _TFormPerforator000000_Model+61F↑j
                mov     ax, [ebp+var_18]
                mov     bx, [ebp+var_1A]
                sbb     ax, bx
                mov     [ebp+var_1C], ax
                jnb     short loc_47F187
                mov     [ebp+var_1D], 1

loc_47F187:                             ; CODE XREF: _TFormPerforator000000_Model+631↑j
                jno     short loc_47F18D
                mov     [ebp+var_1E], 1

loc_47F18D:                             ; CODE XREF: _TFormPerforator000000_Model:loc_47F187↑j
                popfw
                pop     bx
                pop     ax
                jmp     short def_47F0D8 ; jumptable 0047F0D8 default case
; ---------------------------------------------------------------------------

loc_47F195:                             ; CODE XREF: _TFormPerforator000000_Model+588↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F0D8↑o
                mov     ax, [ebp+var_18] ; jumptable 0047F0D8 case 3
                or      ax, [ebp+var_1A]
                mov     [ebp+var_1C], ax
                jmp     short def_47F0D8 ; jumptable 0047F0D8 default case
; ---------------------------------------------------------------------------

loc_47F1A3:                             ; CODE XREF: _TFormPerforator000000_Model+588↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F0D8↑o
                mov     ax, [ebp+var_18] ; jumptable 0047F0D8 case 4
                and     ax, [ebp+var_1A]
                mov     [ebp+var_1C], ax
                jmp     short def_47F0D8 ; jumptable 0047F0D8 default case
; ---------------------------------------------------------------------------

loc_47F1B1:                             ; CODE XREF: _TFormPerforator000000_Model+588↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F0D8↑o
                mov     ax, [ebp+var_18] ; jumptable 0047F0D8 case 5
                not     ax
                and     ax, [ebp+var_1A]
                mov     [ebp+var_1C], ax
                jmp     short def_47F0D8 ; jumptable 0047F0D8 default case
; ---------------------------------------------------------------------------

loc_47F1C2:                             ; CODE XREF: _TFormPerforator000000_Model+588↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F0D8↑o
                mov     ax, [ebp+var_18] ; jumptable 0047F0D8 case 6
                xor     ax, [ebp+var_1A]
                mov     [ebp+var_1C], ax
                jmp     short def_47F0D8 ; jumptable 0047F0D8 default case
; ---------------------------------------------------------------------------

loc_47F1D0:                             ; CODE XREF: _TFormPerforator000000_Model+588↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F0D8↑o
                mov     ax, [ebp+var_18] ; jumptable 0047F0D8 case 7
                xor     ax, [ebp+var_1A]
                not     ax
                mov     [ebp+var_1C], ax

def_47F0D8:                             ; CODE XREF: _TFormPerforator000000_Model+582↑j
                                        ; _TFormPerforator000000_Model+5DE↑j ...
                movsx   eax, [ebp+var_1C] ; jumptable 0047F0D8 default case
                shr     eax, 0Fh
                and     al, 1
                mov     [ebp+var_4E], al
                cmp     [ebp+var_1C], 0
                jnz     short loc_47F1F8
                mov     [ebp+var_4D], 1
                jmp     short loc_47F1FC
; ---------------------------------------------------------------------------

loc_47F1F8:                             ; CODE XREF: _TFormPerforator000000_Model+6A0↑j
                mov     [ebp+var_4D], 0

loc_47F1FC:                             ; CODE XREF: _TFormPerforator000000_Model+6A6↑j
                cmp     [ebp+var_11], 0
                jnz     loc_47F2AF
                cmp     [ebp+var_2E], 2
                jnz     short loc_47F234
                xor     eax, eax
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h] ; this
                lea     edx, [ebp+var_78]
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_78]
                mov     edi, [ebx]
                call    dword ptr [edi+0C28h]
                mov     [ebp+var_32], ax
                jmp     short loc_47F23C
; ---------------------------------------------------------------------------

loc_47F234:                             ; CODE XREF: _TFormPerforator000000_Model+6BB↑j
                mov     ax, [ebp+var_1C]
                mov     [ebp+var_32], ax

loc_47F23C:                             ; CODE XREF: _TFormPerforator000000_Model+6E2↑j
                mov     ax, [ebp+var_32]
                mov     [ebp+var_30], ax
                mov     [ebp+var_53], 1
                mov     ax, [ebp+var_18]
                cmp     ax, [ebp+var_1C]
                jz      short loc_47F264
                mov     ax, [ebp+var_1A]
                cmp     ax, [ebp+var_1C]
                jz      short loc_47F264
                mov     [ebp+var_38], 0FFFFh
                jmp     short loc_47F2AF
; ---------------------------------------------------------------------------

loc_47F264:                             ; CODE XREF: _TFormPerforator000000_Model+700↑j
                                        ; _TFormPerforator000000_Model+70A↑j
                mov     ax, [ebp+var_18]
                cmp     ax, [ebp+var_1C]
                jnz     short loc_47F293
                mov     ax, [ebp+var_1A]
                cmp     ax, [ebp+var_1C]
                jnz     short loc_47F293
                cmp     [ebp+var_3C], 0
                jl      short loc_47F289
                mov     ax, [ebp+var_3C]
                mov     [ebp+var_38], ax
                jmp     short loc_47F2AF
; ---------------------------------------------------------------------------

loc_47F289:                             ; CODE XREF: _TFormPerforator000000_Model+72D↑j
                mov     ax, [ebp+var_3E]
                mov     [ebp+var_38], ax
                jmp     short loc_47F2AF
; ---------------------------------------------------------------------------

loc_47F293:                             ; CODE XREF: _TFormPerforator000000_Model+71C↑j
                                        ; _TFormPerforator000000_Model+726↑j
                mov     ax, [ebp+var_18]
                cmp     ax, [ebp+var_1C]
                jnz     short loc_47F2A7
                mov     ax, [ebp+var_3C]
                mov     [ebp+var_38], ax
                jmp     short loc_47F2AF
; ---------------------------------------------------------------------------

loc_47F2A7:                             ; CODE XREF: _TFormPerforator000000_Model+74B↑j
                mov     ax, [ebp+var_3E]
                mov     [ebp+var_38], ax

loc_47F2AF:                             ; CODE XREF: _TFormPerforator000000_Model+6B0↑j
                                        ; _TFormPerforator000000_Model+712↑j ...
                mov     ax, [ebp+var_2E]
                add     eax, 0FFFFFFFCh
                sub     ax, 2
                jnb     loc_47F384
                mov     al, byte ptr [ebp+var_20]
                and     al, 1
                mov     [ebp+var_50], al
                mov     al, byte ptr [ebp+var_1C]
                and     al, 1
                mov     [ebp+var_4F], al
                mov     al, [ebp+var_41]
                sub     al, 1
                jb      short loc_47F2E6
                jz      short loc_47F30A
                dec     al
                jz      short loc_47F32E
                dec     al
                jz      short loc_47F34E
                jmp     loc_47F36C
; ---------------------------------------------------------------------------

loc_47F2E6:                             ; CODE XREF: _TFormPerforator000000_Model+785↑j
                pushfw
                push    ax
                push    bx
                mov     ax, [ebp+var_1C]
                mov     bx, [ebp+var_20]
                shr     ax, 1
                shr     bx, 1
                mov     [ebp+var_1C], ax
                mov     [ebp+var_20], bx
                pop     bx
                pop     ax
                popfw
                jmp     short loc_47F36C
; ---------------------------------------------------------------------------

loc_47F30A:                             ; CODE XREF: _TFormPerforator000000_Model+787↑j
                pushfw
                push    ax
                push    bx
                mov     ax, [ebp+var_1C]
                mov     bx, [ebp+var_20]
                ror     ax, 1
                ror     bx, 1
                mov     [ebp+var_1C], ax
                mov     [ebp+var_20], bx
                pop     bx
                pop     ax
                popfw
                jmp     short loc_47F36C
; ---------------------------------------------------------------------------

loc_47F32E:                             ; CODE XREF: _TFormPerforator000000_Model+78B↑j
                pushfw
                push    eax
                mov     ax, [ebp+var_1C]
                shl     eax, 10h
                mov     ax, [ebp+var_20]
                ror     eax, 1
                mov     [ebp+var_20], ax
                shr     eax, 10h
                mov     [ebp+var_1C], ax
                pop     eax
                popfw
                jmp     short loc_47F36C
; ---------------------------------------------------------------------------

loc_47F34E:                             ; CODE XREF: _TFormPerforator000000_Model+78F↑j
                pushfw
                push    eax
                mov     ax, [ebp+var_1C]
                shl     eax, 10h
                mov     ax, [ebp+var_20]
                sar     eax, 1
                mov     [ebp+var_20], ax
                shr     eax, 10h
                mov     [ebp+var_1C], ax
                pop     eax
                popfw

loc_47F36C:                             ; CODE XREF: _TFormPerforator000000_Model+791↑j
                                        ; _TFormPerforator000000_Model+7B8↑j ...
                movsx   eax, [ebp+var_20]
                shr     eax, 0Fh
                and     al, 1
                mov     [ebp+var_52], al
                movsx   eax, [ebp+var_1C]
                shr     eax, 0Fh
                and     al, 1
                mov     [ebp+var_51], al

loc_47F384:                             ; CODE XREF: _TFormPerforator000000_Model+76A↑j
                mov     ax, [ebp+var_2E]
                add     eax, 0FFFFFFFAh
                sub     ax, 2
                jnb     loc_47F43C
                movsx   eax, [ebp+var_20]
                shr     eax, 0Fh
                and     al, 1
                mov     [ebp+var_52], al
                movsx   eax, [ebp+var_1C]
                shr     eax, 0Fh
                and     al, 1
                mov     [ebp+var_51], al
                mov     al, [ebp+var_41]
                sub     al, 1
                jb      short loc_47F3C0
                jz      short loc_47F3CA
                dec     al
                jz      short loc_47F3EE
                dec     al
                jz      short loc_47F40E
                jmp     short loc_47F42C
; ---------------------------------------------------------------------------

loc_47F3C0:                             ; CODE XREF: _TFormPerforator000000_Model+862↑j
                shl     [ebp+var_1C], 1
                shl     [ebp+var_20], 1
                jmp     short loc_47F42C
; ---------------------------------------------------------------------------

loc_47F3CA:                             ; CODE XREF: _TFormPerforator000000_Model+864↑j
                pushfw
                push    ax
                push    bx
                mov     ax, [ebp+var_1C]
                mov     bx, [ebp+var_20]
                rol     ax, 1
                rol     bx, 1
                mov     [ebp+var_1C], ax
                mov     [ebp+var_20], bx
                pop     bx
                pop     ax
                popfw
                jmp     short loc_47F42C
; ---------------------------------------------------------------------------

loc_47F3EE:                             ; CODE XREF: _TFormPerforator000000_Model+868↑j
                pushfw
                push    eax
                mov     ax, [ebp+var_1C]
                shl     eax, 10h
                mov     ax, [ebp+var_20]
                rol     eax, 1
                mov     [ebp+var_20], ax
                shr     eax, 10h
                mov     [ebp+var_1C], ax
                pop     eax
                popfw
                jmp     short loc_47F42C
; ---------------------------------------------------------------------------

loc_47F40E:                             ; CODE XREF: _TFormPerforator000000_Model+86C↑j
                pushfw
                push    eax
                mov     ax, [ebp+var_1C]
                shl     eax, 10h
                mov     ax, [ebp+var_20]
                shl     eax, 1
                mov     [ebp+var_20], ax
                shr     eax, 10h
                mov     [ebp+var_1C], ax
                pop     eax
                popfw

loc_47F42C:                             ; CODE XREF: _TFormPerforator000000_Model+86E↑j
                                        ; _TFormPerforator000000_Model+878↑j ...
                mov     al, byte ptr [ebp+var_20]
                and     al, 1
                mov     [ebp+var_50], al
                mov     al, byte ptr [ebp+var_1C]
                and     al, 1
                mov     [ebp+var_4F], al

loc_47F43C:                             ; CODE XREF: _TFormPerforator000000_Model+83F↑j
                cmp     [ebp+var_14], 4
                jz      short loc_47F44A
                cmp     [ebp+var_14], 6
                jnz     short loc_47F460

loc_47F44A:                             ; CODE XREF: _TFormPerforator000000_Model+8F1↑j
                mov     eax, [ebx]
                mov     dx, [ebp+var_30]
                mov     [eax+618h], dx
                mov     eax, [ebx]
                mov     byte ptr [eax+61Ah], 1

loc_47F460:                             ; CODE XREF: _TFormPerforator000000_Model+8F8↑j
                movsx   eax, [ebp+var_14]
                cmp     eax, 6          ; switch 7 cases
                ja      def_47F46D      ; jumptable 0047F46D default case, cases 3,5
                jmp     jpt_47F46D[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_47F46D      dd offset loc_47F490    ; DATA XREF: _TFormPerforator000000_Model+91D↑r
                dd offset loc_47F4B7    ; jump table for switch statement
                dd offset loc_47F51A
                dd offset def_47F46D
                dd offset loc_47F541
                dd offset def_47F46D
                dd offset loc_47F541
; ---------------------------------------------------------------------------

loc_47F490:                             ; CODE XREF: _TFormPerforator000000_Model+91D↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F46D↑o
                mov     edx, [ebp+var_8] ; jumptable 0047F46D case 0
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480BB4 ; lpCaption
                mov     edx, offset dword_480BCC ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47F4B7:                             ; CODE XREF: _TFormPerforator000000_Model+91D↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F46D↑o
                cmp     [ebp+var_53], 0 ; jumptable 0047F46D case 1
                jnz     short loc_47F4E4
                mov     edx, [ebp+var_8]
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480960 ; lpCaption
                mov     edx, offset dword_480C64 ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47F4E4:                             ; CODE XREF: _TFormPerforator000000_Model+96B↑j
                mov     eax, [ebx]
                cmp     byte ptr [eax+61Ah], 0
                jnz     def_47F46D      ; jumptable 0047F46D default case, cases 3,5
                mov     edx, [ebp+var_8]
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480960 ; lpCaption
                mov     edx, offset dword_480D20 ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47F51A:                             ; CODE XREF: _TFormPerforator000000_Model+91D↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F46D↑o
                mov     edx, [ebp+var_8] ; jumptable 0047F46D case 2
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480BB4 ; lpCaption
                mov     edx, offset dword_480D8C ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47F541:                             ; CODE XREF: _TFormPerforator000000_Model+91D↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F46D↑o
                cmp     [ebp+var_53], 0 ; jumptable 0047F46D cases 4,6
                jnz     short loc_47F56E
                mov     edx, [ebp+var_8]
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480960 ; lpCaption
                mov     edx, offset dword_480E24 ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47F56E:                             ; CODE XREF: _TFormPerforator000000_Model+9F5↑j
                mov     eax, [ebx]
                cmp     word ptr [eax+618h], 0FFh
                jle     short def_47F46D ; jumptable 0047F46D default case, cases 3,5
                mov     edx, [ebp+var_8]
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480BB4 ; lpCaption
                mov     edx, offset dword_480EEC ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

def_47F46D:                             ; CODE XREF: _TFormPerforator000000_Model+917↑j
                                        ; _TFormPerforator000000_Model+91D↑j ...
                cmp     [ebp+var_48], 1 ; jumptable 0047F46D default case, cases 3,5
                jnz     short loc_47F5B1
                mov     [ebp+var_4C], 1
                jmp     loc_47F6A0
; ---------------------------------------------------------------------------

loc_47F5B1:                             ; CODE XREF: _TFormPerforator000000_Model+A56↑j
                mov     eax, [ebx]
                cmp     byte ptr [eax+61Bh], 0
                jz      loc_47F659
                mov     al, [ebp+var_46]
                sub     al, 1
                jb      short loc_47F5D6
                jz      short loc_47F5F6
                dec     al
                jz      short loc_47F613
                dec     al
                jz      short loc_47F636
                jmp     loc_47F68A
; ---------------------------------------------------------------------------

loc_47F5D6:                             ; CODE XREF: _TFormPerforator000000_Model+A75↑j
                lea     edx, [ebp+var_7C]
                mov     eax, [ebx]
                mov     eax, [eax+520h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_7C]
                call    sub_46EE5C
                mov     [ebp+var_4C], al
                jmp     loc_47F68A
; ---------------------------------------------------------------------------

loc_47F5F6:                             ; CODE XREF: _TFormPerforator000000_Model+A77↑j
                lea     edx, [ebp+var_80]
                mov     eax, [ebx]
                mov     eax, [eax+524h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_80]
                call    sub_46EE5C
                mov     [ebp+var_4C], al
                jmp     short loc_47F68A
; ---------------------------------------------------------------------------

loc_47F613:                             ; CODE XREF: _TFormPerforator000000_Model+A7B↑j
                lea     edx, [ebp+var_84]
                mov     eax, [ebx]
                mov     eax, [eax+528h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_84]
                call    sub_46EE5C
                mov     [ebp+var_4C], al
                jmp     short loc_47F68A
; ---------------------------------------------------------------------------

loc_47F636:                             ; CODE XREF: _TFormPerforator000000_Model+A7F↑j
                lea     edx, [ebp+var_88]
                mov     eax, [ebx]
                mov     eax, [eax+52Ch] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_88]
                call    sub_46EE5C
                mov     [ebp+var_4C], al
                jmp     short loc_47F68A
; ---------------------------------------------------------------------------

loc_47F659:                             ; CODE XREF: _TFormPerforator000000_Model+A6A↑j
                mov     al, [ebp+var_46]
                sub     al, 1
                jb      short loc_47F66C
                jz      short loc_47F674
                dec     al
                jz      short loc_47F67C
                dec     al
                jz      short loc_47F684
                jmp     short loc_47F68A
; ---------------------------------------------------------------------------

loc_47F66C:                             ; CODE XREF: _TFormPerforator000000_Model+B0E↑j
                mov     al, [ebp+var_4D]
                mov     [ebp+var_4C], al
                jmp     short loc_47F68A
; ---------------------------------------------------------------------------

loc_47F674:                             ; CODE XREF: _TFormPerforator000000_Model+B10↑j
                mov     al, [ebp+var_4E]
                mov     [ebp+var_4C], al
                jmp     short loc_47F68A
; ---------------------------------------------------------------------------

loc_47F67C:                             ; CODE XREF: _TFormPerforator000000_Model+B14↑j
                mov     al, [ebp+var_1E]
                mov     [ebp+var_4C], al
                jmp     short loc_47F68A
; ---------------------------------------------------------------------------

loc_47F684:                             ; CODE XREF: _TFormPerforator000000_Model+B18↑j
                mov     al, [ebp+var_1D]
                mov     [ebp+var_4C], al

loc_47F68A:                             ; CODE XREF: _TFormPerforator000000_Model+A81↑j
                                        ; _TFormPerforator000000_Model+AA1↑j ...
                cmp     [ebp+var_47], 0
                jnz     short loc_47F6A0
                cmp     [ebp+var_4C], 0
                jnz     short loc_47F69C
                mov     [ebp+var_4C], 1
                jmp     short loc_47F6A0
; ---------------------------------------------------------------------------

loc_47F69C:                             ; CODE XREF: _TFormPerforator000000_Model+B44↑j
                mov     [ebp+var_4C], 0

loc_47F6A0:                             ; CODE XREF: _TFormPerforator000000_Model+A5C↑j
                                        ; _TFormPerforator000000_Model+B3E↑j ...
                cmp     [ebp+var_4A], 0
                jnz     short loc_47F6B0
                mov     ax, [ebp+var_28]
                mov     [ebp+var_34], ax
                jmp     short loc_47F6D5
; ---------------------------------------------------------------------------

loc_47F6B0:                             ; CODE XREF: _TFormPerforator000000_Model+B54↑j
                lea     edx, [ebp+var_8C]
                mov     eax, [ebx]
                mov     eax, [eax+4F4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8C]
                mov     edi, [ebx]
                call    dword ptr [edi+0C2Ch]
                mov     [ebp+var_34], ax

loc_47F6D5:                             ; CODE XREF: _TFormPerforator000000_Model+B5E↑j
                cmp     [ebp+var_4B], 1
                jnz     short loc_47F702
                mov     edx, [ebp+var_8]
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480F6C ; lpCaption
                mov     edx, offset dword_480F7C ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47F702:                             ; CODE XREF: _TFormPerforator000000_Model+B89↑j
                cmp     [ebp+var_45], 8
                jnz     short loc_47F70F
                cmp     [ebp+var_34], 0
                jnz     short loc_47F73A

loc_47F70F:                             ; CODE XREF: _TFormPerforator000000_Model+BB6↑j
                cmp     [ebp+var_45], 0Ah
                jnz     short loc_47F71B
                cmp     [ebp+var_4C], 1
                jz      short loc_47F73A

loc_47F71B:                             ; CODE XREF: _TFormPerforator000000_Model+BC3↑j
                cmp     [ebp+var_45], 0Dh
                jnz     short loc_47F727
                cmp     [ebp+var_4C], 0
                jz      short loc_47F73A

loc_47F727:                             ; CODE XREF: _TFormPerforator000000_Model+BCF↑j
                cmp     [ebp+var_45], 0Fh
                jnz     short loc_47F751
                cmp     [ebp+var_4C], 0
                jnz     short loc_47F751
                cmp     [ebp+var_34], 0
                jz      short loc_47F751

loc_47F73A:                             ; CODE XREF: _TFormPerforator000000_Model+BBD↑j
                                        ; _TFormPerforator000000_Model+BC9↑j ...
                mov     eax, [ebx]
                cmp     byte ptr [eax+604h], 0
                jnz     short loc_47F751
                push    ebp
                call    sub_47E4A4
                pop     ecx
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47F751:                             ; CODE XREF: _TFormPerforator000000_Model+BDB↑j
                                        ; _TFormPerforator000000_Model+BE1↑j ...
                lea     edx, [ebp+var_90]
                mov     eax, [ebx]
                mov     eax, [eax+4F0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_90]
                mov     edi, [ebx]
                call    dword ptr [edi+0C2Ch]
                mov     [ebp+var_26], ax
                xor     eax, eax
                mov     al, [ebp+var_45]
                cmp     eax, 0Fh        ; switch 16 cases
                ja      def_47F784      ; jumptable 0047F784 default case
                jmp     jpt_47F784[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_47F784      dd offset loc_47F7CB    ; DATA XREF: _TFormPerforator000000_Model+C34↑r
                dd offset loc_47F7F2    ; jump table for switch statement
                dd offset loc_47F83F
                dd offset loc_47F91D
                dd offset loc_47F95F
                dd offset loc_47F9A9
                dd offset loc_47FA1B
                dd offset loc_47FB12
                dd offset loc_47FB6E
                dd offset loc_47FBDB
                dd offset loc_47FC34
                dd offset loc_47FC7C
                dd offset loc_47FCC5
                dd offset loc_47FCFE
                dd offset loc_47FD54
                dd offset loc_47FD73
; ---------------------------------------------------------------------------

loc_47F7CB:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                mov     eax, [ebx]      ; jumptable 0047F784 case 0
                call    sub_47DA28
                push    ebp
                call    sub_47E5A0
                pop     ecx
                push    ebp
                call    sub_47DF48
                pop     ecx
                mov     [ebp+var_26], 0
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47F7F2:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                cmp     [ebp+var_4C], 1 ; jumptable 0047F784 case 1
                jnz     short loc_47F820
                push    ebp
                mov     ax, [ebp+var_28]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E03C
                pop     ecx
                mov     ax, [ebp+var_28]
                mov     [ebp+var_26], ax
                jmp     short loc_47F833
; ---------------------------------------------------------------------------

loc_47F820:                             ; CODE XREF: _TFormPerforator000000_Model+CA6↑j
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5

loc_47F833:                             ; CODE XREF: _TFormPerforator000000_Model+CCE↑j
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47F83F:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                mov     eax, [ebx]      ; jumptable 0047F784 case 2
                cmp     byte ptr [eax+61Bh], 0
                jz      short loc_47F8A6
                mov     eax, [ebx]
                cmp     byte ptr [eax+616h], 0
                jnz     short loc_47F87C
                mov     edx, [ebp+var_8]
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480960 ; lpCaption
                mov     edx, offset dword_48101C ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47F87C:                             ; CODE XREF: _TFormPerforator000000_Model+D03↑j
                mov     eax, [ebx]
                movsx   edx, word ptr [eax+614h]
                shr     edx, 8
                and     edx, 0FFh
                mov     eax, [ebx]
                mov     eax, [eax+3D0h]
                mov     ecx, 2
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_28], ax
                jmp     short loc_47F8F6
; ---------------------------------------------------------------------------

loc_47F8A6:                             ; CODE XREF: _TFormPerforator000000_Model+CF8↑j
                cmp     [ebp+var_53], 0
                jnz     short loc_47F8D3
                mov     edx, [ebp+var_8]
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480960 ; lpCaption
                mov     edx, offset dword_481144 ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47F8D3:                             ; CODE XREF: _TFormPerforator000000_Model+D5A↑j
                movsx   edx, [ebp+var_30]
                shr     edx, 8
                and     edx, 0FFh
                mov     eax, [ebx]
                mov     eax, [eax+3D0h]
                mov     ecx, 2
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_28], ax

loc_47F8F6:                             ; CODE XREF: _TFormPerforator000000_Model+D54↑j
                push    ebp
                mov     ax, [ebp+var_28]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                mov     ax, [ebp+var_28]
                mov     [ebp+var_26], ax
                push    ebp
                call    sub_47E3E4
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47F91D:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                cmp     [ebp+var_4C], 1 ; jumptable 0047F784 case 3
                jnz     short loc_47F940
                push    ebp
                mov     ax, [ebp+var_28]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                mov     ax, [ebp+var_28]
                mov     [ebp+var_26], ax
                jmp     short loc_47F953
; ---------------------------------------------------------------------------

loc_47F940:                             ; CODE XREF: _TFormPerforator000000_Model+DD1↑j
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5

loc_47F953:                             ; CODE XREF: _TFormPerforator000000_Model+DEE↑j
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47F95F:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                push    ebp             ; jumptable 0047F784 case 4
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                cmp     [ebp+var_4C], 1
                jnz     short loc_47F992
                mov     ax, [ebp+var_28]
                mov     [ebp+var_34], ax
                mov     eax, [ebx]
                mov     eax, [eax+4F4h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_47F992:                             ; CODE XREF: _TFormPerforator000000_Model+E26↑j
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E03C
                pop     ecx
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47F9A9:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                cmp     [ebp+var_4C], 1 ; jumptable 0047F784 case 5
                jnz     short loc_47F9D7
                push    ebp
                mov     ax, [ebp+var_28]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E03C
                pop     ecx
                mov     ax, [ebp+var_28]
                mov     [ebp+var_26], ax
                jmp     short loc_47FA0F
; ---------------------------------------------------------------------------

loc_47F9D7:                             ; CODE XREF: _TFormPerforator000000_Model+E5D↑j
                push    ebp
                mov     ax, [ebp+var_34]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E03C
                pop     ecx
                mov     ax, [ebp+var_34]
                mov     [ebp+var_26], ax
                mov     eax, [ebx]
                mov     eax, [eax+4F4h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_47FA0F:                             ; CODE XREF: _TFormPerforator000000_Model+E85↑j
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47FA1B:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                mov     eax, [ebx]      ; jumptable 0047F784 case 6
                cmp     byte ptr [eax+61Bh], 0
                jz      short loc_47FA81
                mov     eax, [ebx]
                cmp     byte ptr [eax+616h], 0
                jnz     short loc_47FA58
                mov     edx, [ebp+var_8]
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480960 ; lpCaption
                mov     edx, offset dword_48101C ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47FA58:                             ; CODE XREF: _TFormPerforator000000_Model+EDF↑j
                mov     eax, [ebx]
                mov     dx, [eax+614h]
                and     dx, 0FFh
                movsx   edx, dx
                mov     eax, [ebx]
                mov     eax, [eax+3D4h]
                mov     ecx, 2
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_28], ax
                jmp     short loc_47FAD0
; ---------------------------------------------------------------------------

loc_47FA81:                             ; CODE XREF: _TFormPerforator000000_Model+ED4↑j
                cmp     [ebp+var_53], 0
                jnz     short loc_47FAAE
                mov     edx, [ebp+var_8]
                mov     eax, [ebx]
                call    _TFormPerforator000000_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_480960 ; lpCaption
                mov     edx, offset dword_48123C ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_4808A5
; ---------------------------------------------------------------------------

loc_47FAAE:                             ; CODE XREF: _TFormPerforator000000_Model+F35↑j
                mov     dx, [ebp+var_30]
                and     dx, 0FFh
                movsx   edx, dx
                mov     eax, [ebx]
                mov     eax, [eax+3D4h]
                mov     ecx, 2
                call    @Reqmulti@TMultipartContentParser@ParseMultipartHeaders$qqrp21Httpparse@THTTPParserpvi ; Reqmulti::TMultipartContentParser::ParseMultipartHeaders(Httpparse::THTTPParser *,void *,int)
                mov     [ebp+var_28], ax

loc_47FAD0:                             ; CODE XREF: _TFormPerforator000000_Model+F2F↑j
                cmp     [ebp+var_4C], 1
                jnz     short loc_47FAF3
                push    ebp
                mov     ax, [ebp+var_28]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                mov     ax, [ebp+var_28]
                mov     [ebp+var_26], ax
                jmp     short loc_47FB06
; ---------------------------------------------------------------------------

loc_47FAF3:                             ; CODE XREF: _TFormPerforator000000_Model+F84↑j
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5

loc_47FB06:                             ; CODE XREF: _TFormPerforator000000_Model+FA1↑j
                push    ebp
                call    sub_47E444
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47FB12:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                cmp     [ebp+var_4C], 1 ; jumptable 0047F784 case 7
                jnz     short loc_47FB35
                push    ebp
                mov     ax, [ebp+var_28]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                mov     ax, [ebp+var_28]
                mov     [ebp+var_26], ax
                jmp     short loc_47FB62
; ---------------------------------------------------------------------------

loc_47FB35:                             ; CODE XREF: _TFormPerforator000000_Model+FC6↑j
                push    ebp
                mov     ax, [ebp+var_34]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                mov     ax, [ebp+var_34]
                mov     [ebp+var_26], ax
                mov     eax, [ebx]
                mov     eax, [eax+4F4h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_47FB62:                             ; CODE XREF: _TFormPerforator000000_Model+FE3↑j
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47FB6E:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                cmp     [ebp+var_34], 0 ; jumptable 0047F784 case 8
                jz      short loc_47FBB5
                push    ebp
                push    ebp
                call    sub_47E1B0
                pop     ecx
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                push    ebp
                call    sub_47E1B0
                pop     ecx
                mov     [ebp+var_26], ax
                push    ebp
                call    sub_47E358
                pop     ecx
                dec     [ebp+var_34]
                mov     eax, [ebx]
                mov     eax, [eax+4F4h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47FBCF
; ---------------------------------------------------------------------------

loc_47FBB5:                             ; CODE XREF: _TFormPerforator000000_Model+1023↑j
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                push    ebp
                call    sub_47E21C
                pop     ecx

loc_47FBCF:                             ; CODE XREF: _TFormPerforator000000_Model+1063↑j
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47FBDB:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                cmp     [ebp+var_34], 0 ; jumptable 0047F784 case 9
                jz      short loc_47FC15
                push    ebp
                mov     ax, [ebp+var_28]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                mov     ax, [ebp+var_28]
                mov     [ebp+var_26], ax
                dec     [ebp+var_34]
                mov     eax, [ebx]
                mov     eax, [eax+4F4h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47FC28
; ---------------------------------------------------------------------------

loc_47FC15:                             ; CODE XREF: _TFormPerforator000000_Model+1090↑j
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5

loc_47FC28:                             ; CODE XREF: _TFormPerforator000000_Model+10C3↑j
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47FC34:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                cmp     [ebp+var_4C], 1 ; jumptable 0047F784 case 10
                jnz     short loc_47FC5D
                push    ebp
                push    ebp
                call    sub_47E1B0
                pop     ecx
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                push    ebp
                call    sub_47E21C
                pop     ecx
                mov     [ebp+var_26], ax
                jmp     short loc_47FC70
; ---------------------------------------------------------------------------

loc_47FC5D:                             ; CODE XREF: _TFormPerforator000000_Model+10E8↑j
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5

loc_47FC70:                             ; CODE XREF: _TFormPerforator000000_Model+110B↑j
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47FC7C:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                cmp     [ebp+var_4C], 1 ; jumptable 0047F784 case 11
                jnz     short loc_47FCA6
                push    ebp
                mov     ax, [ebp+var_28]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                mov     ax, [ebp+var_28]
                mov     [ebp+var_26], ax
                push    ebp
                call    sub_47E21C
                pop     ecx
                jmp     short loc_47FCB9
; ---------------------------------------------------------------------------

loc_47FCA6:                             ; CODE XREF: _TFormPerforator000000_Model+1130↑j
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5

loc_47FCB9:                             ; CODE XREF: _TFormPerforator000000_Model+1154↑j
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47FCC5:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                push    ebp             ; jumptable 0047F784 case 12
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                mov     ax, [ebp+var_28]
                mov     [ebp+var_34], ax
                mov     eax, [ebx]
                mov     eax, [eax+4F4h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47FCFE:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                cmp     [ebp+var_4C], 1 ; jumptable 0047F784 case 13
                jnz     short loc_47FD20
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                push    ebp
                call    sub_47E21C
                pop     ecx
                jmp     short loc_47FD48
; ---------------------------------------------------------------------------

loc_47FD20:                             ; CODE XREF: _TFormPerforator000000_Model+11B2↑j
                push    ebp
                push    ebp
                call    sub_47E1B0
                pop     ecx
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                push    ebp
                call    sub_47E1B0
                pop     ecx
                mov     [ebp+var_26], ax
                push    ebp
                call    sub_47E358
                pop     ecx

loc_47FD48:                             ; CODE XREF: _TFormPerforator000000_Model+11CE↑j
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47FD54:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                push    ebp             ; jumptable 0047F784 case 14
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                push    ebp
                call    sub_47E384
                pop     ecx
                jmp     def_47F784      ; jumptable 0047F784 default case
; ---------------------------------------------------------------------------

loc_47FD73:                             ; CODE XREF: _TFormPerforator000000_Model+C34↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_47F784↑o
                cmp     [ebp+var_34], 0 ; jumptable 0047F784 case 15
                jz      short loc_47FDDC
                cmp     [ebp+var_4C], 1
                jnz     short loc_47FD9C
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                push    ebp
                call    sub_47E21C
                pop     ecx
                jmp     short loc_47FDC4
; ---------------------------------------------------------------------------

loc_47FD9C:                             ; CODE XREF: _TFormPerforator000000_Model+122E↑j
                push    ebp
                push    ebp
                call    sub_47E1B0
                pop     ecx
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                push    ebp
                call    sub_47E1B0
                pop     ecx
                mov     [ebp+var_26], ax
                push    ebp
                call    sub_47E358
                pop     ecx

loc_47FDC4:                             ; CODE XREF: _TFormPerforator000000_Model+124A↑j
                dec     [ebp+var_34]
                mov     eax, [ebx]
                mov     eax, [eax+4F4h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47FE19
; ---------------------------------------------------------------------------

loc_47FDDC:                             ; CODE XREF: _TFormPerforator000000_Model+1228↑j
                cmp     [ebp+var_4C], 1
                jnz     short loc_47FDF7
                push    ebp
                mov     ax, [ebp+var_26]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                jmp     short loc_47FE12
; ---------------------------------------------------------------------------

loc_47FDF7:                             ; CODE XREF: _TFormPerforator000000_Model+1290↑j
                push    ebp
                mov     ax, [ebp+var_28]
                call    sub_47E89C
                pop     ecx
                test    al, al
                jnz     loc_4808A5
                mov     ax, [ebp+var_28]
                mov     [ebp+var_26], ax

loc_47FE12:                             ; CODE XREF: _TFormPerforator000000_Model+12A5↑j
                push    ebp
                call    sub_47E21C
                pop     ecx

loc_47FE19:                             ; CODE XREF: _TFormPerforator000000_Model+128A↑j
                push    ebp
                call    sub_47E384
                pop     ecx

def_47F784:                             ; CODE XREF: _TFormPerforator000000_Model+C2E↑j
                                        ; _TFormPerforator000000_Model+C9D↑j ...
                cmp     [ebp+var_14], 1 ; jumptable 0047F784 default case
                jnz     short loc_47FE47
                movsx   eax, [ebp+var_30]
                push    eax
                mov     eax, [ebx]
                movsx   edx, word ptr [eax+618h]
                mov     eax, [ebx]
                mov     eax, [eax+3CCh]
                mov     ecx, 2
                call    sub_473244

loc_47FE47:                             ; CODE XREF: _TFormPerforator000000_Model+12D5↑j
                cmp     [ebp+var_4A], 0
                jnz     short loc_47FE86
                lea     edx, [ebp+var_94]
                movsx   eax, [ebp+var_28]
                mov     edi, [ebx]
                call    dword ptr [edi+0C30h]
                mov     edx, [ebp+var_94] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+4F4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebx]
                mov     eax, [eax+4F4h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47FEAB
; ---------------------------------------------------------------------------

loc_47FE86:                             ; CODE XREF: _TFormPerforator000000_Model+12FB↑j
                lea     edx, [ebp+var_98]
                movsx   eax, [ebp+var_34]
                mov     edi, [ebx]
                call    dword ptr [edi+0C30h]
                mov     edx, [ebp+var_98] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+4F4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_47FEAB:                             ; CODE XREF: _TFormPerforator000000_Model+1334↑j
                lea     edx, [ebp+var_9C]
                movsx   eax, [ebp+var_26]
                mov     edi, [ebx]
                call    dword ptr [edi+0C30h]
                mov     edx, [ebp+var_9C] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+50Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                movsx   eax, [ebp+var_26]
                xor     edx, edx
                mov     dl, [ebp+var_49]
                add     eax, edx
                lea     edx, [ebp+var_A0]
                mov     edi, [ebx]
                call    dword ptr [edi+0C30h]
                mov     edx, [ebp+var_A0] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+4F0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                cmp     [ebp+var_53], 0
                jz      short loc_47FF27
                mov     eax, [ebx]
                mov     dx, [ebp+var_30]
                mov     [eax+614h], dx
                mov     eax, [ebx]
                mov     dx, [ebp+var_38]
                mov     [eax+624h], dx
                mov     eax, [ebx]
                mov     byte ptr [eax+616h], 1
                jmp     short loc_47FF30
; ---------------------------------------------------------------------------

loc_47FF27:                             ; CODE XREF: _TFormPerforator000000_Model+13B0↑j
                mov     eax, [ebx]
                mov     byte ptr [eax+616h], 0

loc_47FF30:                             ; CODE XREF: _TFormPerforator000000_Model+13D5↑j
                lea     ecx, [ebp+var_A4]
                xor     eax, eax
                mov     al, [ebp+var_1D]
                mov     edx, 1
                call    sub_46EFA0
                mov     edx, [ebp+var_A4] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+52Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     ecx, [ebp+var_A8]
                xor     eax, eax
                mov     al, [ebp+var_1E]
                mov     edx, 1
                call    sub_46EFA0
                mov     edx, [ebp+var_A8] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+528h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     ecx, [ebp+var_AC]
                xor     eax, eax
                mov     al, [ebp+var_4E]
                mov     edx, 1
                call    sub_46EFA0
                mov     edx, [ebp+var_AC] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+524h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     ecx, [ebp+var_B0]
                xor     eax, eax
                mov     al, [ebp+var_4D]
                mov     edx, 1
                call    sub_46EFA0
                mov     edx, [ebp+var_B0] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+520h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_B4]
                mov     eax, [ebx]
                mov     eax, [eax+52Ch] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_B4]
                push    eax
                lea     edx, [ebp+var_B8]
                mov     eax, [ebx]
                mov     eax, [eax+56Ch] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_B8]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_48001D
                mov     eax, [ebx]
                mov     eax, [eax+52Ch]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_48001D:                             ; CODE XREF: _TFormPerforator000000_Model+14B9↑j
                lea     edx, [ebp+var_BC]
                mov     eax, [ebx]
                mov     eax, [eax+528h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_BC]
                push    eax
                lea     edx, [ebp+var_C0]
                mov     eax, [ebx]
                mov     eax, [eax+568h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_C0]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_48006A
                mov     eax, [ebx]
                mov     eax, [eax+528h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_48006A:                             ; CODE XREF: _TFormPerforator000000_Model+1506↑j
                lea     edx, [ebp+var_C4]
                mov     eax, [ebx]
                mov     eax, [eax+524h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C4]
                push    eax
                lea     edx, [ebp+var_C8]
                mov     eax, [ebx]
                mov     eax, [eax+564h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_C8]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_4800B7
                mov     eax, [ebx]
                mov     eax, [eax+524h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_4800B7:                             ; CODE XREF: _TFormPerforator000000_Model+1553↑j
                lea     edx, [ebp+var_CC]
                mov     eax, [ebx]
                mov     eax, [eax+520h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_CC]
                push    eax
                lea     edx, [ebp+var_D0]
                mov     eax, [ebx]
                mov     eax, [eax+560h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_D0]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_480104
                mov     eax, [ebx]
                mov     eax, [eax+520h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_480104:                             ; CODE XREF: _TFormPerforator000000_Model+15A0↑j
                movsx   eax, [ebp+var_2C]
                cmp     eax, 6          ; switch 7 cases
                ja      def_480111      ; jumptable 00480111 default case
                jmp     jpt_480111[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_480111      dd offset loc_480134    ; DATA XREF: _TFormPerforator000000_Model+15C1↑r
                dd offset loc_480163    ; jump table for switch statement
                dd offset loc_480195
                dd offset loc_4801A9
                dd offset loc_4801C3
                dd offset loc_4801DD
                dd offset loc_4801F7
; ---------------------------------------------------------------------------

loc_480134:                             ; CODE XREF: _TFormPerforator000000_Model+15C1↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_480111↑o
                xor     eax, eax        ; jumptable 00480111 case 0
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     eax, [ebx]
                mov     eax, [eax+518h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     def_480111      ; jumptable 00480111 default case
; ---------------------------------------------------------------------------

loc_480163:                             ; CODE XREF: _TFormPerforator000000_Model+15C1↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_480111↑o
                xor     eax, eax        ; jumptable 00480111 case 1
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                xor     eax, eax
                mov     al, [ebp+var_40]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short def_480111 ; jumptable 00480111 default case
; ---------------------------------------------------------------------------

loc_480195:                             ; CODE XREF: _TFormPerforator000000_Model+15C1↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_480111↑o
                mov     eax, [ebx]      ; jumptable 00480111 case 2
                mov     eax, [eax+518h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short def_480111 ; jumptable 00480111 default case
; ---------------------------------------------------------------------------

loc_4801A9:                             ; CODE XREF: _TFormPerforator000000_Model+15C1↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_480111↑o
                xor     eax, eax        ; jumptable 00480111 case 3
                mov     al, [ebp+var_40]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short def_480111 ; jumptable 00480111 default case
; ---------------------------------------------------------------------------

loc_4801C3:                             ; CODE XREF: _TFormPerforator000000_Model+15C1↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_480111↑o
                xor     eax, eax        ; jumptable 00480111 case 4
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short def_480111 ; jumptable 00480111 default case
; ---------------------------------------------------------------------------

loc_4801DD:                             ; CODE XREF: _TFormPerforator000000_Model+15C1↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_480111↑o
                xor     eax, eax        ; jumptable 00480111 case 5
                mov     al, [ebp+var_3F]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short def_480111 ; jumptable 00480111 default case
; ---------------------------------------------------------------------------

loc_4801F7:                             ; CODE XREF: _TFormPerforator000000_Model+15C1↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_480111↑o
                mov     eax, [ebx]      ; jumptable 00480111 case 6
                mov     eax, [eax+518h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

def_480111:                             ; CODE XREF: _TFormPerforator000000_Model+15BB↑j
                                        ; _TFormPerforator000000_Model+160E↑j ...
                mov     ax, [ebp+var_18] ; jumptable 00480111 default case
                cmp     ax, [ebp+var_1C]
                jz      short loc_480225
                mov     ax, [ebp+var_1A]
                cmp     ax, [ebp+var_1C]
                jz      short loc_480225
                mov     [ebp+var_3A], 0FFFFh
                jmp     short loc_480270
; ---------------------------------------------------------------------------

loc_480225:                             ; CODE XREF: _TFormPerforator000000_Model+16C1↑j
                                        ; _TFormPerforator000000_Model+16CB↑j
                mov     ax, [ebp+var_18]
                cmp     ax, [ebp+var_1C]
                jnz     short loc_480254
                mov     ax, [ebp+var_1A]
                cmp     ax, [ebp+var_1C]
                jnz     short loc_480254
                cmp     [ebp+var_3C], 0
                jl      short loc_48024A
                mov     ax, [ebp+var_3C]
                mov     [ebp+var_3A], ax
                jmp     short loc_480270
; ---------------------------------------------------------------------------

loc_48024A:                             ; CODE XREF: _TFormPerforator000000_Model+16EE↑j
                mov     ax, [ebp+var_3E]
                mov     [ebp+var_3A], ax
                jmp     short loc_480270
; ---------------------------------------------------------------------------

loc_480254:                             ; CODE XREF: _TFormPerforator000000_Model+16DD↑j
                                        ; _TFormPerforator000000_Model+16E7↑j
                mov     ax, [ebp+var_18]
                cmp     ax, [ebp+var_1C]
                jnz     short loc_480268
                mov     ax, [ebp+var_3C]
                mov     [ebp+var_3A], ax
                jmp     short loc_480270
; ---------------------------------------------------------------------------

loc_480268:                             ; CODE XREF: _TFormPerforator000000_Model+170C↑j
                mov     ax, [ebp+var_3E]
                mov     [ebp+var_3A], ax

loc_480270:                             ; CODE XREF: _TFormPerforator000000_Model+16D3↑j
                                        ; _TFormPerforator000000_Model+16F8↑j ...
                movsx   eax, [ebp+var_2E]
                cmp     eax, 7          ; switch 8 cases
                ja      def_48027D      ; jumptable 0048027D default case, case 1
                jmp     jpt_48027D[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_48027D      dd offset loc_4802A4    ; DATA XREF: _TFormPerforator000000_Model+172D↑r
                dd offset def_48027D    ; jump table for switch statement
                dd offset loc_4802ED
                dd offset loc_4802ED
                dd offset loc_480348
                dd offset loc_4802ED
                dd offset loc_480348
                dd offset loc_4802ED
; ---------------------------------------------------------------------------

loc_4802A4:                             ; CODE XREF: _TFormPerforator000000_Model+172D↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_48027D↑o
                lea     edx, [ebp+var_D4] ; jumptable 0048027D case 0
                movsx   eax, [ebp+var_1C]
                mov     edi, [ebx]
                call    dword ptr [edi+0C34h]
                mov     edx, [ebp+var_D4] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+518h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebx]
                mov     eax, [eax+518h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     eax, [ebx]
                mov     dx, [ebp+var_3A]
                mov     [eax+622h], dx
                jmp     def_48027D      ; jumptable 0048027D default case, case 1
; ---------------------------------------------------------------------------

loc_4802ED:                             ; CODE XREF: _TFormPerforator000000_Model+172D↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_48027D↑o
                lea     edx, [ebp+var_D8] ; jumptable 0048027D cases 2,3,5,7
                movsx   eax, [ebp+var_1C]
                mov     edi, [ebx]
                call    dword ptr [edi+0C34h]
                mov     edx, [ebp+var_D8] ; System::AnsiString
                xor     eax, eax
                mov     al, [ebp+var_40]
                mov     ecx, [ebx]
                mov     eax, [ecx+eax*4+6B0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     eax, eax
                mov     al, [ebp+var_40]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                xor     eax, eax
                mov     al, [ebp+var_40]
                mov     edx, [ebx]
                mov     cx, [ebp+var_3A]
                mov     [edx+eax*2+628h], cx
                jmp     def_48027D      ; jumptable 0048027D default case, case 1
; ---------------------------------------------------------------------------

loc_480348:                             ; CODE XREF: _TFormPerforator000000_Model+172D↑j
                                        ; DATA XREF: _TFormPerforator000000_Model:jpt_48027D↑o
                lea     edx, [ebp+var_DC] ; jumptable 0048027D cases 4,6
                movsx   eax, [ebp+var_1C]
                mov     edi, [ebx]
                call    dword ptr [edi+0C34h]
                mov     edx, [ebp+var_DC] ; System::AnsiString
                xor     eax, eax
                mov     al, [ebp+var_40]
                mov     ecx, [ebx]
                mov     eax, [ecx+eax*4+6B0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     eax, eax
                mov     al, [ebp+var_40]
                mov     edx, [ebx]
                mov     eax, [edx+eax*4+6B0h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                xor     eax, eax
                mov     al, [ebp+var_40]
                mov     edx, [ebx]
                mov     cx, [ebp+var_3A]
                mov     [edx+eax*2+628h], cx
                lea     edx, [ebp+var_E0]
                mov     eax, [ebx]
                mov     eax, [eax+518h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_E0]
                push    eax
                lea     edx, [ebp+var_E4]
                movsx   eax, [ebp+var_20]
                mov     edi, [ebx]
                call    dword ptr [edi+0C34h]
                mov     edx, [ebp+var_E4]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_4803E3
                mov     eax, [ebx]
                mov     word ptr [eax+622h], 0FFFFh

loc_4803E3:                             ; CODE XREF: _TFormPerforator000000_Model+1886↑j
                lea     edx, [ebp+var_E8]
                movsx   eax, [ebp+var_20]
                mov     edi, [ebx]
                call    dword ptr [edi+0C34h]
                mov     edx, [ebp+var_E8] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+518h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebx]
                mov     eax, [eax+518h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

def_48027D:                             ; CODE XREF: _TFormPerforator000000_Model+1727↑j
                                        ; _TFormPerforator000000_Model+172D↑j ...
                mov     ax, [ebp+var_2E] ; jumptable 0048027D default case, case 1
                sub     ax, 4
                jnb     short loc_480471
                mov     eax, [ebx]
                mov     eax, [eax+538h] ; this
                mov     edx, offset _str_Z.Text ; System::AnsiString
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebx]
                mov     eax, [eax+530h] ; this
                mov     edx, offset _str_Z.Text ; System::AnsiString
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebx]
                mov     eax, [eax+53Ch] ; this
                mov     edx, offset _str_Z.Text ; System::AnsiString
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebx]
                mov     eax, [eax+534h] ; this
                mov     edx, offset _str_Z.Text ; System::AnsiString
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     loc_480511
; ---------------------------------------------------------------------------

loc_480471:                             ; CODE XREF: _TFormPerforator000000_Model+18D2↑j
                lea     ecx, [ebp+var_EC]
                xor     eax, eax
                mov     al, [ebp+var_50]
                mov     edx, 1
                call    sub_46EFA0
                mov     edx, [ebp+var_EC] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+538h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     ecx, [ebp+var_F0]
                xor     eax, eax
                mov     al, [ebp+var_4F]
                mov     edx, 1
                call    sub_46EFA0
                mov     edx, [ebp+var_F0] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+530h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     ecx, [ebp+var_F4]
                xor     eax, eax
                mov     al, [ebp+var_52]
                mov     edx, 1
                call    sub_46EFA0
                mov     edx, [ebp+var_F4] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+53Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     ecx, [ebp+var_F8]
                xor     eax, eax
                mov     al, [ebp+var_51]
                mov     edx, 1
                call    sub_46EFA0
                mov     edx, [ebp+var_F8] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+534h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_480511:                             ; CODE XREF: _TFormPerforator000000_Model+191C↑j
                cmp     [ebp+var_11], 0
                jnz     short loc_48053E
                lea     edx, [ebp+var_FC]
                movsx   eax, [ebp+var_32]
                mov     edi, [ebx]
                call    dword ptr [edi+0C34h]
                mov     edx, [ebp+var_FC] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+51Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     short loc_480550
; ---------------------------------------------------------------------------

loc_48053E:                             ; CODE XREF: _TFormPerforator000000_Model+19C5↑j
                mov     eax, [ebx]
                mov     eax, [eax+51Ch] ; this
                mov     edx, offset _str_ZZZZZZZZZZZZZZZ.Text ; System::AnsiString
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_480550:                             ; CODE XREF: _TFormPerforator000000_Model+19EC↑j
                lea     edx, [ebp+var_100]
                mov     eax, [ebx]
                mov     eax, [eax+53Ch] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_100]
                push    eax
                lea     edx, [ebp+var_104]
                mov     eax, [ebx]
                mov     eax, [eax+57Ch] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_104]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_48059D
                mov     eax, [ebx]
                mov     eax, [eax+53Ch]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_48059D:                             ; CODE XREF: _TFormPerforator000000_Model+1A39↑j
                lea     edx, [ebp+var_108]
                mov     eax, [ebx]
                mov     eax, [eax+538h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_108]
                push    eax
                lea     edx, [ebp+var_10C]
                mov     eax, [ebx]
                mov     eax, [eax+578h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_10C]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_4805EA
                mov     eax, [ebx]
                mov     eax, [eax+538h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_4805EA:                             ; CODE XREF: _TFormPerforator000000_Model+1A86↑j
                lea     edx, [ebp+var_110]
                mov     eax, [ebx]
                mov     eax, [eax+534h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_110]
                push    eax
                lea     edx, [ebp+var_114]
                mov     eax, [ebx]
                mov     eax, [eax+574h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_114]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_480637
                mov     eax, [ebx]
                mov     eax, [eax+534h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_480637:                             ; CODE XREF: _TFormPerforator000000_Model+1AD3↑j
                lea     edx, [ebp+var_118]
                mov     eax, [ebx]
                mov     eax, [eax+530h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_118]
                push    eax
                lea     edx, [ebp+var_11C]
                mov     eax, [ebx]
                mov     eax, [eax+570h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_11C]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_480684
                mov     eax, [ebx]
                mov     eax, [eax+530h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_480684:                             ; CODE XREF: _TFormPerforator000000_Model+1B20↑j
                lea     eax, [ebp+var_124]
                push    eax
                movsx   edx, si
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 1
                call    sub_473060
                mov     ecx, [ebp+var_124] ; void *
                lea     eax, [ebp+var_120] ; int
                mov     edx, offset _str_________________25.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_120] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+540h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     eax, [ebp+var_12C]
                push    eax
                movsx   edx, si
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     ecx, 1
                call    sub_473060
                mov     ecx, [ebp+var_12C] ; void *
                lea     eax, [ebp+var_128] ; int
                mov     edx, offset _str_________________26.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_128] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+544h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     ecx, [ebp+var_130]
                movsx   edx, si
                mov     eax, [ebx]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     edx, [ebp+var_130] ; System::AnsiString
                mov     eax, [ebx]
                mov     eax, [eax+5ACh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_134]
                mov     eax, [ebx]
                mov     eax, [eax+4FCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_134]
                push    eax
                lea     edx, [ebp+var_138]
                mov     eax, [ebx]
                mov     eax, [eax+58Ch] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_138]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_48078A
                mov     eax, [ebx]
                mov     eax, [eax+4FCh]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_48078A:                             ; CODE XREF: _TFormPerforator000000_Model+1C26↑j
                lea     edx, [ebp+var_13C]
                mov     eax, [ebx]
                mov     eax, [eax+500h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_13C]
                push    eax
                lea     edx, [ebp+var_140]
                mov     eax, [ebx]
                mov     eax, [eax+590h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_140]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_4807D7
                mov     eax, [ebx]
                mov     eax, [eax+500h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_4807D7:                             ; CODE XREF: _TFormPerforator000000_Model+1C73↑j
                lea     edx, [ebp+var_144]
                mov     eax, [ebx]
                mov     eax, [eax+504h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_144]
                push    eax
                lea     edx, [ebp+var_148]
                mov     eax, [ebx]
                mov     eax, [eax+594h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_148]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_480824
                mov     eax, [ebx]
                mov     eax, [eax+504h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_480824:                             ; CODE XREF: _TFormPerforator000000_Model+1CC0↑j
                lea     edx, [ebp+var_14C]
                mov     eax, [ebx]
                mov     eax, [eax+508h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_14C]
                push    eax
                lea     edx, [ebp+var_150]
                mov     eax, [ebx]
                mov     eax, [eax+598h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_150]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_480871
                mov     eax, [ebx]
                mov     eax, [eax+508h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_480871:                             ; CODE XREF: _TFormPerforator000000_Model+1D0D↑j
                movsx   edx, [ebp+var_26]
                mov     eax, [ebx]
                mov     eax, [eax+5B0h] ; this
                call    sub_473588
                movsx   edx, [ebp+var_26]
                mov     eax, [ebx]
                mov     eax, [eax+5B0h] ; this
                call    sub_4738D4
                xor     eax, eax
                mov     al, [ebp+var_45]
                mov     [ebp+var_22], ax
                mov     eax, [ebx]
                mov     byte ptr [eax+61Eh], 1

loc_4808A5:                             ; CODE XREF: _TFormPerforator000000_Model+216↑j
                                        ; _TFormPerforator000000_Model+250↑j ...
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_480955

loc_4808B2:                             ; CODE XREF: _TFormPerforator000000_Model+1E00↓j
                lea     eax, [ebp+var_150]
                mov     edx, 8
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_130]
                mov     edx, 5
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_11C]
                mov     edx, 8
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_FC]
                mov     edx, 7
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_E0]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_DC]
                mov     edx, 3
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_D0]
                mov     edx, 8
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_B0]
                mov     edx, 8
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_90]
                mov     edx, 0Fh
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_10]

; __fastcall Dbxmetadatareader::TDBXDataTypeDescription::IsBestMatch(void)
@Dbxmetadatareader@TDBXDataTypeDescription@IsBestMatch$qqrv_0:
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_48094B:                             ; DATA XREF: _TFormPerforator000000_Model+1E↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     loc_4808B2
; ---------------------------------------------------------------------------

loc_480955:                             ; CODE XREF: _TFormPerforator000000_Model+1DFA↑j
                                        ; DATA XREF: _TFormPerforator000000_Model+1D5D↑o
                mov     ax, [ebp+var_22]
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuCutClick` — `TFormPerforator000000` @ `0x48139c`

```asm
_TFormPerforator000000_MenuCutClick proc near
                                        ; CODE XREF: _TFormPerforator000000_SBCutClick↓p
                                        ; _TFormPerforator000000_PopupCutClick↓p
                                        ; DATA XREF: ...

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                push    esi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_481435
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46ECA4
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_4813FA
                mov     eax, esi        ; this
                call    sub_472784
                mov     esi, [ebx+5B0h]
                cmp     esi, [ebx+220h]
                jnz     short loc_4813FA
                lea     ecx, [ebp+var_4]
                movsx   edx, word ptr [ebx+0C20h]
                mov     eax, esi
                call    sub_473E78
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_482C1C

loc_4813FA:                             ; CODE XREF: _TFormPerforator000000_MenuCutClick+2C↑j
                                        ; _TFormPerforator000000_MenuCutClick+41↑j
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_43D378
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_48141F
                mov     eax, esi        ; this
                call    @Stdctrls@TCustomEdit@CutToClipboard$qqrv ; Stdctrls::TCustomEdit::CutToClipboard(void)
                mov     eax, ebx        ; this
                call    sub_4825C8

loc_48141F:                             ; CODE XREF: _TFormPerforator000000_MenuCutClick+73↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_48143C

loc_48142C:                             ; CODE XREF: _TFormPerforator000000_MenuCutClick+9E↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_481435:                             ; DATA XREF: _TFormPerforator000000_MenuCutClick+C↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_48142C
; ---------------------------------------------------------------------------

loc_48143C:                             ; CODE XREF: _TFormPerforator000000_MenuCutClick+98↑j
                                        ; DATA XREF: _TFormPerforator000000_MenuCutClick+8B↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuCopyClick` — `TFormPerforator000000` @ `0x481444`

```asm
_TFormPerforator000000_MenuCopyClick proc near
                                        ; CODE XREF: _TFormPerforator000000_SBCopyClick↓p
                                        ; _TFormPerforator000000_PopupCopyClick↓p
                                        ; DATA XREF: ...
                push    ebx
                push    esi
                mov     ebx, eax
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46ECA4
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_481466
                mov     eax, esi
                call    sub_472520

loc_481466:                             ; CODE XREF: _TFormPerforator000000_MenuCopyClick+19↑j
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_43D378
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_48148B
                mov     eax, esi        ; this
                call    @Stdctrls@TCustomEdit@CopyToClipboard$qqrv ; Stdctrls::TCustomEdit::CopyToClipboard(void)
                mov     eax, ebx        ; this
                call    sub_4825C8

loc_48148B:                             ; CODE XREF: _TFormPerforator000000_MenuCopyClick+37↑j
                pop     esi
                pop     ebx
                retn
```

## `MenuPasteClick` — `TFormPerforator000000` @ `0x481490`

```asm
_TFormPerforator000000_MenuPasteClick proc near
                                        ; CODE XREF: _TFormPerforator000000_SBPasteClick↓p
                                        ; _TFormPerforator000000_PopupPasteClick↓p
                                        ; DATA XREF: ...

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                push    esi
                push    edi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_48153A
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46ECA4
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_4814FF
                mov     eax, esi        ; this
                call    sub_472798
                mov     edi, [ebx+5B0h]
                cmp     edi, [ebx+220h]
                jnz     short loc_4814FF
                mov     eax, edi
                call    sub_47357C
                mov     esi, eax
                mov     [ebx+0C20h], si
                lea     ecx, [ebp+var_4]
                movsx   edx, si
                mov     eax, [ebx+5B0h]
                call    sub_473E78
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_482C1C

loc_4814FF:                             ; CODE XREF: _TFormPerforator000000_MenuPasteClick+2D↑j
                                        ; _TFormPerforator000000_MenuPasteClick+42↑j
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_43D378
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_481524
                mov     eax, esi        ; this
                call    @Stdctrls@TCustomEdit@PasteFromClipboard$qqrv ; Stdctrls::TCustomEdit::PasteFromClipboard(void)
                mov     eax, ebx        ; this
                call    sub_4825C8

loc_481524:                             ; CODE XREF: _TFormPerforator000000_MenuPasteClick+84↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_481541

loc_481531:                             ; CODE XREF: _TFormPerforator000000_MenuPasteClick+AF↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_48153A:                             ; DATA XREF: _TFormPerforator000000_MenuPasteClick+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_481531
; ---------------------------------------------------------------------------

loc_481541:                             ; CODE XREF: _TFormPerforator000000_MenuPasteClick+A9↑j
                                        ; DATA XREF: _TFormPerforator000000_MenuPasteClick+9C↑o
                pop     edi
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuClearClick` — `TFormPerforator000000` @ `0x481548`

```asm
_TFormPerforator000000_MenuClearClick proc near
                                        ; CODE XREF: _TFormPerforator000000_SBClearClick↓p
                                        ; _TFormPerforator000000_PopupClearClick↓p
                                        ; DATA XREF: ...

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                push    esi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_481608
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46ECA4
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_4815A6
                mov     eax, esi        ; this
                call    sub_47209C
                mov     esi, [ebx+5B0h]
                cmp     esi, [ebx+220h]
                jnz     short loc_4815A6
                lea     ecx, [ebp+var_4]
                movsx   edx, word ptr [ebx+0C20h]
                mov     eax, esi
                call    sub_473E78
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_482C1C

loc_4815A6:                             ; CODE XREF: _TFormPerforator000000_MenuClearClick+2C↑j
                                        ; _TFormPerforator000000_MenuClearClick+41↑j
                mov     eax, [ebx+220h]
                mov     edx, off_43D378
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_4815F2
                mov     eax, [ebx+5D4h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                test    eax, eax
                jnz     short loc_4815E0
                mov     edx, 1
                mov     eax, [ebx+5D4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+0D8h]

loc_4815E0:                             ; CODE XREF: _TFormPerforator000000_MenuClearClick+83↑j
                mov     eax, [ebx+220h] ; this
                call    @Stdctrls@TCustomEdit@ClearSelection$qqrv ; Stdctrls::TCustomEdit::ClearSelection(void)
                mov     eax, ebx        ; this
                call    sub_4825C8

loc_4815F2:                             ; CODE XREF: _TFormPerforator000000_MenuClearClick+71↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_48160F

loc_4815FF:                             ; CODE XREF: _TFormPerforator000000_MenuClearClick+C5↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_481608:                             ; DATA XREF: _TFormPerforator000000_MenuClearClick+C↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_4815FF
; ---------------------------------------------------------------------------

loc_48160F:                             ; CODE XREF: _TFormPerforator000000_MenuClearClick+BF↑j
                                        ; DATA XREF: _TFormPerforator000000_MenuClearClick+B2↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuDelLineClick` — `TFormPerforator000000` @ `0x481614`

```asm
_TFormPerforator000000_MenuDelLineClick proc near ; DATA XREF: CODE:00478A97↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                push    esi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_481688
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46ECA4
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_481672
                mov     eax, esi        ; this
                call    sub_472A80
                mov     esi, [ebx+5B0h]
                cmp     esi, [ebx+220h]
                jnz     short loc_481672
                lea     ecx, [ebp+var_4]
                movsx   edx, word ptr [ebx+0C20h]
                mov     eax, esi
                call    sub_473E78
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_482C1C

loc_481672:                             ; CODE XREF: _TFormPerforator000000_MenuDelLineClick+2C↑j
                                        ; _TFormPerforator000000_MenuDelLineClick+41↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_48168F

loc_48167F:                             ; CODE XREF: _TFormPerforator000000_MenuDelLineClick+79↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_481688:                             ; DATA XREF: _TFormPerforator000000_MenuDelLineClick+C↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_48167F
; ---------------------------------------------------------------------------

loc_48168F:                             ; CODE XREF: _TFormPerforator000000_MenuDelLineClick+73↑j
                                        ; DATA XREF: _TFormPerforator000000_MenuDelLineClick+66↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuInsLineClick` — `TFormPerforator000000` @ `0x481694`

```asm
_TFormPerforator000000_MenuInsLineClick proc near ; DATA XREF: CODE:00478AAE↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                push    esi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_481708
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46ECA4
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_4816F2
                mov     eax, esi        ; this
                call    sub_472CF0
                mov     esi, [ebx+5B0h]
                cmp     esi, [ebx+220h]
                jnz     short loc_4816F2
                lea     ecx, [ebp+var_4]
                movsx   edx, word ptr [ebx+0C20h]
                mov     eax, esi
                call    sub_473E78
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_482C1C

loc_4816F2:                             ; CODE XREF: _TFormPerforator000000_MenuInsLineClick+2C↑j
                                        ; _TFormPerforator000000_MenuInsLineClick+41↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_48170F

loc_4816FF:                             ; CODE XREF: _TFormPerforator000000_MenuInsLineClick+79↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_481708:                             ; DATA XREF: _TFormPerforator000000_MenuInsLineClick+C↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_4816FF
; ---------------------------------------------------------------------------

loc_48170F:                             ; CODE XREF: _TFormPerforator000000_MenuInsLineClick+73↑j
                                        ; DATA XREF: _TFormPerforator000000_MenuInsLineClick+66↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuSetBreakpointClick` — `TFormPerforator000000` @ `0x481714`

```asm
_TFormPerforator000000_MenuSetBreakpointClick proc near
                                        ; CODE XREF: _TFormPerforator000000_SBBreakPointClick↓p
                                        ; DATA XREF: CODE:00478AC5↑o
                mov     edx, [eax+220h]
                cmp     edx, [eax+5B0h]
                jnz     short locret_481729
                mov     eax, edx        ; this
                call    sub_47375C

locret_481729:                          ; CODE XREF: _TFormPerforator000000_MenuSetBreakpointClick+C↑j
                retn
```

## `MenuExecMPClick` — `TFormPerforator000000` @ `0x48172c`

```asm
_TFormPerforator000000_MenuExecMPClick proc near
                                        ; CODE XREF: _TFormPerforator000000_SBPlayClick↓p
                                        ; DATA XREF: CODE:00478AE2↑o
                push    ebx
                push    esi
                mov     ebx, eax
                mov     eax, [ebx+398h]
                mov     eax, [eax+26Ch]
                cmp     eax, [ebx+438h]
                jnz     short loc_481765
                mov     eax, [ebx+5B0h]
                mov     si, 0FFB5h
                call    @System@@CallDynaInst$qqrv ; System::__linkproc__ CallDynaInst(void)
                test    al, al
                jnz     short loc_481765
                mov     eax, [ebx+5B0h]
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]

loc_481765:                             ; CODE XREF: _TFormPerforator000000_MenuExecMPClick+16↑j
                                        ; _TFormPerforator000000_MenuExecMPClick+29↑j
                mov     eax, [ebx+444h]
                cmp     byte ptr [eax+57h], 0
                jnz     short loc_4817EB
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 19Ch
                mov     eax, 14h
                call    sub_46EE54
                mov     edx, eax        ; int
                mov     cl, 2
                mov     eax, [ebx+5B0h] ; this
                call    sub_46F85C
                mov     eax, [ebx+5B0h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+5D4h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+5D4h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+5B4h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+5B4h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+444h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+444h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)

loc_4817EB:                             ; CODE XREF: _TFormPerforator000000_MenuExecMPClick+43↑j
                xor     edx, edx
                mov     eax, [ebx+39Ch]
                call    unknown_libname_624 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                xor     edx, edx        ; bool
                mov     eax, [ebx+368h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+36Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+3E8h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+300h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+3FCh] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+408h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+304h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+32Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+348h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+374h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+350h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+3F8h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+37Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+310h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+320h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+394h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+3F0h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+330h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1
                mov     eax, [ebx+3BCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3C4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3A8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3A4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3ACh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3B0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3B4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3B8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3C0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+5E4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+40Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3C8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx        ; bool
                mov     eax, [ebx+414h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+418h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+41Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+420h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx
                mov     eax, [ebx+5D4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+378h]
                call    unknown_libname_548 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     byte ptr [ebx+61Dh], 1
                pop     esi
                pop     ebx
                retn
```

## `Timer1Timer` — `TFormPerforator000000` @ `0x4819d8`

```asm
_TFormPerforator000000_Timer1Timer proc near ; DATA XREF: CODE:00478AF8↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                cmp     byte ptr [ebx+61Eh], 0
                jz      short loc_481A30
                mov     edx, esi
                mov     eax, ebx
                call    _TFormPerforator000000_Model
                cmp     ax, 2
                jnz     short loc_481A06
                cmp     byte ptr [ebx+61Ch], 0
                jnz     short loc_481A06
                mov     byte ptr [ebx+61Dh], 0

loc_481A06:                             ; CODE XREF: _TFormPerforator000000_Timer1Timer+1C↑j
                                        ; _TFormPerforator000000_Timer1Timer+25↑j
                mov     eax, [ebx+5B0h]
                call    sub_473968
                mov     edx, [ebx+5B0h]
                cmp     eax, 0FFh
                ja      short loc_481A25
                bt      [edx+88Ch], eax

loc_481A25:                             ; CODE XREF: _TFormPerforator000000_Timer1Timer+44↑j
                jnb     short loc_481A30
                mov     edx, esi
                mov     eax, ebx
                call    _TFormPerforator000000_MenuProgramResetClick

loc_481A30:                             ; CODE XREF: _TFormPerforator000000_Timer1Timer+D↑j
                                        ; _TFormPerforator000000_Timer1Timer:loc_481A25↑j
                pop     esi
                pop     ebx
                retn
```

## `MenuProgramResetClick` — `TFormPerforator000000` @ `0x481a34`

```asm
_TFormPerforator000000_MenuProgramResetClick proc near ; CODE XREF: sub_47E4A4+F↑p
                                        ; sub_47E8CC+FB↑p ...
                push    ebx
                push    esi
                push    edi
                mov     edi, edx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+39Ch]
                call    unknown_libname_624 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                xor     edx, edx
                mov     eax, [ebx+378h]
                call    unknown_libname_548 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     dl, 1
                mov     eax, [ebx+5D4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     byte ptr [ebx+61Ch], 0
                mov     byte ptr [ebx+61Dh], 1
                mov     byte ptr [ebx+61Eh], 1
                mov     dl, 1           ; bool
                mov     eax, [ebx+300h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+3FCh] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+408h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+3E8h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+310h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+320h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+394h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+3F0h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+330h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+37Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx
                mov     eax, [ebx+3BCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+3C4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+3A4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+3B4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+420h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46ECA4
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_481B65
                mov     eax, esi
                call    sub_473D34

loc_481B65:                             ; CODE XREF: _TFormPerforator000000_MenuProgramResetClick+128↑j
                mov     edx, edi
                mov     eax, ebx        ; this
                call    _TFormPerforator000000_PageControl1Change
                pop     edi
                pop     esi
                pop     ebx
                retn
```

## `MenuHiSpeedClick` — `TFormPerforator000000` @ `0x481b74`

```asm
_TFormPerforator000000_MenuHiSpeedClick proc near ; DATA XREF: CODE:00478B26↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                mov     eax, esi
                mov     edx, off_45C5E4
                call    @System@@AsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ AsClass(System::TObject *,System::TMetaClass *)
                mov     dl, 1           ; bool
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     edx, 32h ; '2'
                mov     eax, [ebx+378h]
                call    unknown_libname_549 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     esi
                pop     ebx
                retn
```

## `MenuMedSpeedClick` — `TFormPerforator000000` @ `0x481ba4`

```asm
_TFormPerforator000000_MenuMedSpeedClick proc near ; DATA XREF: CODE:00478B3D↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                mov     eax, esi
                mov     edx, off_45C5E4
                call    @System@@AsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ AsClass(System::TObject *,System::TMetaClass *)
                mov     dl, 1           ; bool
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     edx, 1F4h
                mov     eax, [ebx+378h]
                call    unknown_libname_549 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     esi
                pop     ebx
                retn
```

## `MenuLoSpeedClick` — `TFormPerforator000000` @ `0x481bd4`

```asm
_TFormPerforator000000_MenuLoSpeedClick proc near ; DATA XREF: CODE:00478B55↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                mov     eax, esi
                mov     edx, off_45C5E4
                call    @System@@AsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ AsClass(System::TObject *,System::TMetaClass *)
                mov     dl, 1           ; bool
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     edx, 3E8h
                mov     eax, [ebx+378h]
                call    unknown_libname_549 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     esi
                pop     ebx
                retn
```

## `SBOpenClick` — `TFormPerforator000000` @ `0x481c04`

```asm
_TFormPerforator000000_SBOpenClick proc near ; DATA XREF: CODE:00478B6C↑o
                call    _TFormPerforator000000_MenuOpenClick
                retn
```

## `SBSaveClick` — `TFormPerforator000000` @ `0x481c0c`

```asm
_TFormPerforator000000_SBSaveClick proc near ; DATA XREF: CODE:00478B7E↑o
                call    _TFormPerforator000000_MenuSaveClick
                retn
```

## `SBCopyClick` — `TFormPerforator000000` @ `0x481c14`

```asm
_TFormPerforator000000_SBCopyClick proc near ; DATA XREF: CODE:00478B90↑o
                call    _TFormPerforator000000_MenuCopyClick
                retn
```

## `SBPasteClick` — `TFormPerforator000000` @ `0x481c1c`

```asm
_TFormPerforator000000_SBPasteClick proc near ; DATA XREF: CODE:00478BA2↑o
                call    _TFormPerforator000000_MenuPasteClick
                retn
```

## `SBCutClick` — `TFormPerforator000000` @ `0x481c24`

```asm
_TFormPerforator000000_SBCutClick proc near ; DATA XREF: CODE:00478BB5↑o
                call    _TFormPerforator000000_MenuCutClick
                retn
```

## `SBClearClick` — `TFormPerforator000000` @ `0x481c2c`

```asm
_TFormPerforator000000_SBClearClick proc near ; DATA XREF: CODE:00478BC6↑o
                call    _TFormPerforator000000_MenuClearClick
                retn
```

## `SBPlayClick` — `TFormPerforator000000` @ `0x481c34`

```asm
_TFormPerforator000000_SBPlayClick proc near ; DATA XREF: CODE:00478BD9↑o
                call    _TFormPerforator000000_MenuExecMPClick
                retn
```

## `SBStepClick` — `TFormPerforator000000` @ `0x481c3c`

```asm
_TFormPerforator000000_SBStepClick proc near ; DATA XREF: CODE:00478BEB↑o
                call    _TFormPerforator000000_MenuExecMKAndStepClick
                retn
```

## `SBPauseClick` — `TFormPerforator000000` @ `0x481c44`

```asm
_TFormPerforator000000_SBPauseClick proc near ; DATA XREF: CODE:00478BFD↑o
                call    _TFormPerforator000000_MenuProgramResetClick
                retn
```

## `SBBreakPointClick` — `TFormPerforator000000` @ `0x481c4c`

```asm
_TFormPerforator000000_SBBreakPointClick proc near ; DATA XREF: CODE:00478C26↑o
                call    _TFormPerforator000000_MenuSetBreakpointClick
                retn
```

## `MKMemo1DblClick` — `TFormPerforator000000` @ `0x481c54`

```asm
_TFormPerforator000000_MKMemo1DblClick proc near
                                        ; CODE XREF: _TFormPerforator000000_SwitchModeClick↓p
                                        ; DATA XREF: CODE:00478C10↑o
                mov     ecx, [eax+378h]
                cmp     byte ptr [ecx+40h], 0
                jnz     short locret_481C78
                mov     ecx, [eax+444h]
                cmp     byte ptr [ecx+57h], 0
                jz      short loc_481C73
                call    _TFormPerforator000000_MenuEnterMKClick
                jmp     short locret_481C78
; ---------------------------------------------------------------------------

loc_481C73:                             ; CODE XREF: _TFormPerforator000000_MKMemo1DblClick+16↑j
                call    _TFormPerforator000000_MenuExecMKClick

locret_481C78:                          ; CODE XREF: _TFormPerforator000000_MKMemo1DblClick+A↑j
                                        ; _TFormPerforator000000_MKMemo1DblClick+1D↑j
                retn
```

## `SwitchModeClick` — `TFormPerforator000000` @ `0x481c7c`

```asm
_TFormPerforator000000_SwitchModeClick proc near ; DATA XREF: CODE:00478C3E↑o
                call    _TFormPerforator000000_MKMemo1DblClick
                retn
```

## `SBSwitchClick` — `TFormPerforator000000` @ `0x481c84`

```asm
_TFormPerforator000000_SBSwitchClick proc near
                                        ; CODE XREF: _TFormPerforator000000_MenuSwitchCSClick↓p
                                        ; DATA XREF: CODE:00478C54↑o
                push    ebx
                push    esi
                mov     ebx, eax
                mov     eax, [ebx+398h]
                mov     eax, [eax+26Ch]
                cmp     eax, [ebx+39Ch]
                jnz     short loc_481CBD
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46ECA4
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_481CD0
                mov     eax, esi        ; this
                call    sub_473970
                pop     esi
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_481CBD:                             ; CODE XREF: _TFormPerforator000000_SBSwitchClick+16↑j
                mov     eax, [ebx+444h]
                cmp     byte ptr [eax+57h], 1
                jnz     short loc_481CD0
                mov     eax, ebx
                call    _TFormPerforator000000_SwitchCSRegs

loc_481CD0:                             ; CODE XREF: _TFormPerforator000000_SBSwitchClick+2D↑j
                                        ; _TFormPerforator000000_SBSwitchClick+43↑j
                pop     esi
                pop     ebx
                retn
```

## `SwitchCSRegs` — `TFormPerforator000000` @ `0x481cd4`

```asm
_TFormPerforator000000_SwitchCSRegs proc near
                                        ; CODE XREF: _TFormPerforator000000_SBSwitchClick+47↑p
                                        ; DATA XREF: CODE:00478C68↑o

var_78          = dword ptr -78h
var_74          = dword ptr -74h
var_70          = dword ptr -70h
var_6C          = dword ptr -6Ch
var_68          = dword ptr -68h
var_64          = dword ptr -64h
var_60          = dword ptr -60h
var_5C          = dword ptr -5Ch
var_58          = dword ptr -58h
var_54          = dword ptr -54h
var_50          = dword ptr -50h
var_4C          = dword ptr -4Ch
var_48          = dword ptr -48h
var_44          = dword ptr -44h
var_40          = dword ptr -40h
var_3C          = dword ptr -3Ch
var_38          = dword ptr -38h
var_34          = dword ptr -34h
var_30          = dword ptr -30h
var_2C          = dword ptr -2Ch
var_28          = dword ptr -28h
var_24          = dword ptr -24h
var_20          = dword ptr -20h
var_1C          = dword ptr -1Ch
var_18          = dword ptr -18h
var_14          = dword ptr -14h
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                mov     ecx, 0Fh

loc_481CDC:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_481CDC
                push    ebx
                push    esi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_482162
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                cmp     byte ptr [ebx+5FAh], 0
                jz      short loc_481D14
                mov     dword ptr [ebx+0C30h], offset sub_479338
                mov     dword ptr [ebx+0C34h], offset sub_479234
                jmp     short loc_481D28
; ---------------------------------------------------------------------------

loc_481D14:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+28↑j
                mov     dword ptr [ebx+0C30h], offset sub_4792A4
                mov     dword ptr [ebx+0C34h], offset sub_4791A0

loc_481D28:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+3E↑j
                mov     al, [ebx+5FAh]
                xor     al, 1
                mov     [ebx+5FAh], al
                lea     edx, [ebp+var_4]
                mov     eax, [ebx+674h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_4]
                cmp     byte ptr [eax], 2Eh ; '.'
                jz      loc_481EAE
                xor     esi, esi

loc_481D52:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+B9↓j
                lea     edx, [ebp+var_C]
                movsx   eax, si
                mov     eax, [ebx+eax*4+670h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C]
                call    dword ptr [ebx+0C28h]
                lea     edx, [ebp+var_8]
                call    dword ptr [ebx+0C34h]
                mov     edx, [ebp+var_8] ; System::AnsiString
                movsx   eax, si
                mov     eax, [ebx+eax*4+670h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                inc     esi
                cmp     si, 10h
                jnz     short loc_481D52
                mov     si, 1

loc_481D93:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+FA↓j
                lea     edx, [ebp+var_14]
                movsx   eax, si
                mov     eax, [ebx+eax*4+644h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_14]
                call    dword ptr [ebx+0C2Ch]
                lea     edx, [ebp+var_10]
                call    dword ptr [ebx+0C30h]
                mov     edx, [ebp+var_10] ; System::AnsiString
                movsx   eax, si
                mov     eax, [ebx+eax*4+644h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                inc     esi
                cmp     si, 6
                jnz     short loc_481D93
                lea     edx, [ebp+var_1C]
                mov     esi, [ebx+580h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_1C]
                call    dword ptr [ebx+0C2Ch]
                lea     edx, [ebp+var_18]
                call    dword ptr [ebx+0C30h]
                mov     edx, [ebp+var_18] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_24]
                mov     esi, [ebx+584h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_24]
                call    dword ptr [ebx+0C2Ch]
                lea     edx, [ebp+var_20]
                call    dword ptr [ebx+0C30h]
                mov     edx, [ebp+var_20] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_2C]
                mov     esi, [ebx+588h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_2C]
                call    dword ptr [ebx+0C2Ch]
                lea     edx, [ebp+var_28]
                call    dword ptr [ebx+0C30h]
                mov     edx, [ebp+var_28] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_34]
                mov     esi, [ebx+558h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_34]
                call    dword ptr [ebx+0C28h]
                lea     edx, [ebp+var_30]
                call    dword ptr [ebx+0C34h]
                mov     edx, [ebp+var_30] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_3C]
                mov     esi, [ebx+550h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_3C]
                call    dword ptr [ebx+0C28h]
                lea     edx, [ebp+var_38]
                call    dword ptr [ebx+0C34h]
                mov     edx, [ebp+var_38] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     short loc_481EB5
; ---------------------------------------------------------------------------

loc_481EAE:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+76↑j
                mov     eax, ebx
                call    _TFormPerforator000000_FillBefore

loc_481EB5:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+1D8↑j
                lea     edx, [ebp+var_40]
                mov     eax, [ebx+6B4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_40]
                cmp     byte ptr [eax], 2Eh ; '.'
                jz      loc_48202D
                xor     esi, esi

loc_481ED1:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+238↓j
                lea     edx, [ebp+var_48]
                movsx   eax, si
                mov     eax, [ebx+eax*4+6B0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_48]
                call    dword ptr [ebx+0C28h]
                lea     edx, [ebp+var_44]
                call    dword ptr [ebx+0C34h]
                mov     edx, [ebp+var_44] ; System::AnsiString
                movsx   eax, si
                mov     eax, [ebx+eax*4+6B0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                inc     esi
                cmp     si, 10h
                jnz     short loc_481ED1
                mov     si, 1

loc_481F12:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+279↓j
                lea     edx, [ebp+var_50]
                movsx   eax, si
                mov     eax, [ebx+eax*4+658h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_50]
                call    dword ptr [ebx+0C2Ch]
                lea     edx, [ebp+var_4C]
                call    dword ptr [ebx+0C30h]
                mov     edx, [ebp+var_4C] ; System::AnsiString
                movsx   eax, si
                mov     eax, [ebx+eax*4+658h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                inc     esi
                cmp     si, 6
                jnz     short loc_481F12
                lea     edx, [ebp+var_58]
                mov     esi, [ebx+50Ch]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_58]
                call    dword ptr [ebx+0C2Ch]
                lea     edx, [ebp+var_54]
                call    dword ptr [ebx+0C30h]
                mov     edx, [ebp+var_54] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_60]
                mov     esi, [ebx+4F0h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_60]
                call    dword ptr [ebx+0C2Ch]
                lea     edx, [ebp+var_5C]
                call    dword ptr [ebx+0C30h]
                mov     edx, [ebp+var_5C] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_68]
                mov     esi, [ebx+4F4h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_68]
                call    dword ptr [ebx+0C2Ch]
                lea     edx, [ebp+var_64]
                call    dword ptr [ebx+0C30h]
                mov     edx, [ebp+var_64] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_70]
                mov     esi, [ebx+518h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_70]
                call    dword ptr [ebx+0C28h]
                lea     edx, [ebp+var_6C]
                call    dword ptr [ebx+0C34h]
                mov     edx, [ebp+var_6C] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_78]
                mov     esi, [ebx+51Ch]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_78]
                call    dword ptr [ebx+0C28h]
                lea     edx, [ebp+var_74]
                call    dword ptr [ebx+0C34h]
                mov     edx, [ebp+var_74] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     short loc_482034
; ---------------------------------------------------------------------------

loc_48202D:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+1F5↑j
                mov     eax, ebx
                call    _TFormPerforator000000_FillAfter

loc_482034:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+357↑j
                cmp     byte ptr [ebx+5FAh], 0
                jz      short loc_482053
                mov     dword ptr [ebx+0C28h], offset sub_479148
                mov     dword ptr [ebx+0C2Ch], offset sub_47924C
                jmp     short loc_482067
; ---------------------------------------------------------------------------

loc_482053:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+367↑j
                mov     dword ptr [ebx+0C28h], offset sub_47922C
                mov     dword ptr [ebx+0C2Ch], offset sub_479330

loc_482067:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+37D↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_48216C

loc_482074:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+493↓j
                lea     eax, [ebp+var_78]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_74]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_70]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_6C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_68]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_64]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_60]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_5C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_58]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_54]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_50]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_48]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_44]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_40]
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_38]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_34]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_30]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_2C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_28]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_24]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_20]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_1C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_18]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_14]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_10]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_482162:                             ; DATA XREF: _TFormPerforator000000_SwitchCSRegs+16↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     loc_482074
; ---------------------------------------------------------------------------

loc_48216C:                             ; CODE XREF: _TFormPerforator000000_SwitchCSRegs+48D↑j
                                        ; DATA XREF: _TFormPerforator000000_SwitchCSRegs+39B↑o
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuEditRAMClick` — `TFormPerforator000000` @ `0x482174`

```asm
_TFormPerforator000000_MenuEditRAMClick proc near
                                        ; CODE XREF: _TFormPerforator000000_PageControl1Change+3B↓p
                                        ; DATA XREF: CODE:00478C7B↑o
                push    ebx
                push    esi
                mov     ebx, eax
                mov     edx, [ebx+39Ch] ; Comctrls::TTabSheet *
                mov     eax, [ebx+398h] ; this
                call    @Comctrls@TPageControl@SetActivePage$qqrp18Comctrls@TTabSheet ; Comctrls::TPageControl::SetActivePage(Comctrls::TTabSheet *)
                mov     dl, 1           ; bool
                mov     eax, [ebx+3E8h] ; this
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+32Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+348h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+350h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+3F8h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+37Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+374h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+394h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx
                mov     eax, [ebx+3B8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3C0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+5E4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3BCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+3C8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+40Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+3E8h] ; this
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+368h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+36Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46ECA4
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_482284
                mov     eax, esi
                call    sub_473D34

loc_482284:                             ; CODE XREF: _TFormPerforator000000_MenuEditRAMClick+107↑j
                pop     esi
                pop     ebx
                retn
```

## `MenuSwitchConveyerClick` — `TFormPerforator000000` @ `0x482288`

```asm
_TFormPerforator000000_MenuSwitchConveyerClick proc near
                                        ; DATA XREF: CODE:00478C92↑o
                push    ebx
                mov     ebx, eax
                mov     eax, [ebx+3F0h] ; this
                mov     dl, [eax+38h]
                xor     dl, 1           ; bool
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     word ptr [ebx+614h], 0
                mov     byte ptr [ebx+616h], 0
                mov     eax, [ebx+3F0h]
                cmp     byte ptr [eax+38h], 0
                jz      short loc_4822C1
                mov     byte ptr [ebx+61Bh], 1
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_4822C1:                             ; CODE XREF: _TFormPerforator000000_MenuSwitchConveyerClick+2E↑j
                mov     byte ptr [ebx+61Bh], 0
                pop     ebx
                retn
```

## `TabSheet1Enter` — `TFormPerforator000000` @ `0x4822cc`

```asm
_TFormPerforator000000_TabSheet1Enter proc near
                                        ; CODE XREF: _TFormPerforator000000_PageControl1Change+1E↓p
                                        ; DATA XREF: CODE:00478CB0↑o
                push    ebx
                mov     ebx, eax
                mov     eax, [ebx+444h]
                cmp     byte ptr [eax+57h], 0
                jz      short loc_4822E4
                mov     eax, ebx        ; this
                call    _TFormPerforator000000_MenuExecMKClick
                jmp     short loc_4822EB
; ---------------------------------------------------------------------------

loc_4822E4:                             ; CODE XREF: _TFormPerforator000000_TabSheet1Enter+D↑j
                mov     eax, ebx        ; this
                call    _TFormPerforator000000_MenuEnterMKClick

loc_4822EB:                             ; CODE XREF: _TFormPerforator000000_TabSheet1Enter+16↑j
                mov     eax, ebx
                call    sub_47BBE0
                pop     ebx
                retn
```

## `MenuSwitchCSClick` — `TFormPerforator000000` @ `0x4822f4`

```asm
_TFormPerforator000000_MenuSwitchCSClick proc near ; DATA XREF: CODE:00478CC5↑o
                call    _TFormPerforator000000_SBSwitchClick
                retn
```

## `FormResize` — `TFormPerforator000000` @ `0x4822fc`

```asm
_TFormPerforator000000_FormResize proc near ; DATA XREF: CODE:00478CDD↑o
                push    ebx
                mov     ebx, eax
                push    2               ; nIndex
                call    GetSystemMetrics
                sub     eax, 10h
                xor     edx, edx
                call    sub_46EE54
                mov     edx, 5Fh ; '_'
                sub     edx, eax
                push    edx
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientWidth$qqrv ; Controls::TControl::GetClientWidth(void)
                mov     edx, eax
                pop     eax
                sub     edx, eax
                sub     edx, 3Ch ; '<'  ; int
                mov     eax, [ebx+5B0h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     eax, [ebx+444h]
                cmp     byte ptr [eax+57h], 0
                jz      short loc_482368
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 19Ch
                mov     eax, 14h
                call    sub_46EE54
                mov     edx, eax        ; int
                mov     cl, 2
                mov     eax, [ebx+5B0h] ; this
                call    sub_46F85C
                jmp     short loc_482384
; ---------------------------------------------------------------------------

loc_482368:                             ; CODE XREF: _TFormPerforator000000_FormResize+40↑j
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 82h        ; int
                mov     cl, 2
                mov     eax, [ebx+5B0h] ; this
                call    sub_46F85C

loc_482384:                             ; CODE XREF: _TFormPerforator000000_FormResize+6A↑j
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 41h ; 'A'  ; int
                mov     cl, 2
                mov     eax, [ebx+3CCh] ; this
                call    sub_46F85C
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 41h ; 'A'  ; int
                mov     cl, 2
                mov     eax, [ebx+3D0h] ; this
                call    sub_46F85C
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 41h ; 'A'  ; int
                mov     cl, 2
                mov     eax, [ebx+3D4h] ; this
                call    sub_46F85C
                mov     eax, [ebx+5B0h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+5D4h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+5D4h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+5B4h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+5B4h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+444h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                pop     ebx
                retn
```

## `MenuReportClick` — `TFormPerforator000000` @ `0x482418`

```asm
_TFormPerforator000000_MenuReportClick proc near ; DATA XREF: CODE:00478CEE↑o
                push    ebp
                mov     ebp, esp
                push    ebx
                mov     ebx, edx
                xor     eax, eax
                push    ebp
                push    offset loc_482446
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     edx, ebx
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_Action1Execute
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_48244D

loc_482445:                             ; CODE XREF: _TFormPerforator000000_MenuReportClick+33↓j
                retn
; ---------------------------------------------------------------------------

loc_482446:                             ; DATA XREF: _TFormPerforator000000_MenuReportClick+9↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_482445
; ---------------------------------------------------------------------------

loc_48244D:                             ; CODE XREF: _TFormPerforator000000_MenuReportClick:loc_482445↑j
                                        ; DATA XREF: _TFormPerforator000000_MenuReportClick+28↑o
                pop     ebx
                pop     ebp
                retn
```

## `PageControl1Change` — `TFormPerforator000000` @ `0x482450`

```asm
_TFormPerforator000000_PageControl1Change proc near
                                        ; CODE XREF: _TFormPerforator000000_MenuProgramResetClick+135↑p
                                        ; DATA XREF: CODE:00478D04↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                mov     eax, [ebx+398h]
                mov     eax, [eax+26Ch]
                cmp     eax, [ebx+438h]
                jnz     short loc_482473
                mov     edx, esi
                mov     eax, ebx        ; this
                call    _TFormPerforator000000_TabSheet1Enter

loc_482473:                             ; CODE XREF: _TFormPerforator000000_PageControl1Change+18↑j
                mov     eax, [ebx+398h]
                mov     eax, [eax+26Ch]
                cmp     eax, [ebx+39Ch]
                jnz     short loc_482490
                mov     edx, esi
                mov     eax, ebx
                call    _TFormPerforator000000_MenuEditRAMClick

loc_482490:                             ; CODE XREF: _TFormPerforator000000_PageControl1Change+35↑j
                pop     esi
                pop     ebx
                retn
```

## `PopupCutClick` — `TFormPerforator000000` @ `0x4825a8`

```asm
_TFormPerforator000000_PopupCutClick proc near ; DATA XREF: CODE:00478DA6↑o
                call    _TFormPerforator000000_MenuCutClick
                retn
```

## `PopupCopyClick` — `TFormPerforator000000` @ `0x4825b0`

```asm
_TFormPerforator000000_PopupCopyClick proc near ; DATA XREF: CODE:00478DBA↑o
                call    _TFormPerforator000000_MenuCopyClick
                retn
```

## `PopupPasteClick` — `TFormPerforator000000` @ `0x4825b8`

```asm
_TFormPerforator000000_PopupPasteClick proc near ; DATA XREF: CODE:00478DCF↑o
                call    _TFormPerforator000000_MenuPasteClick
                retn
```

## `PopupClearClick` — `TFormPerforator000000` @ `0x4825c0`

```asm
_TFormPerforator000000_PopupClearClick proc near ; DATA XREF: CODE:00478DE5↑o
                call    _TFormPerforator000000_MenuClearClick
                retn
```

## `Edit1Enter` — `TFormPerforator000000` @ `0x48266c`

```asm
_TFormPerforator000000_Edit1Enter proc near ; DATA XREF: CODE:00478D39↑o
                push    ebx
                mov     ebx, eax
                mov     eax, [ebx+5B0h]
                call    sub_47357C
                mov     [ebx+60Ch], eax
                mov     ax, [ebx+60Ch]
                mov     [ebx+0C20h], ax
                mov     eax, [ebx+60Ch]
                mov     [ebx+610h], eax
                mov     edx, [ebx+60Ch]
                mov     eax, [ebx+5B0h] ; this
                call    sub_473E3C
                mov     eax, ebx        ; this
                call    sub_4825C8
                xor     edx, edx        ; bool
                mov     eax, [ebx+368h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+36Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                pop     ebx
                retn
```

## `Edit1KeyUp` — `TFormPerforator000000` @ `0x4826d0`

_Функция схлопнута в листинге._

## `Edit1MouseDown` — `TFormPerforator000000` @ `0x4826dc`

```asm
_TFormPerforator000000_Edit1MouseDown proc near ; DATA XREF: CODE:00478D7E↑o
                push    ebp
                mov     ebp, esp
                call    sub_4825C8
                pop     ebp
                retn    0Ch
```

## `Edit1MouseUp` — `TFormPerforator000000` @ `0x4826e8`

```asm
_TFormPerforator000000_Edit1MouseUp proc near ; DATA XREF: CODE:00478D93↑o
                push    ebp
                mov     ebp, esp
                call    sub_4825C8
                pop     ebp
                retn    0Ch
```

## `Edit1KeyDown` — `TFormPerforator000000` @ `0x482840`

```asm
_TFormPerforator000000_Edit1KeyDown proc near ; DATA XREF: CODE:00478D4A↑o

var_1C          = dword ptr -1Ch
var_18          = dword ptr -18h
var_14          = dword ptr -14h
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4
arg_0           = byte ptr  8

                push    ebp
                mov     ebp, esp
                push    0
                push    0
                push    0
                push    0
                push    0
                push    0
                push    0
                push    ebx
                push    esi
                mov     [ebp+var_4], eax
                xor     eax, eax
                push    ebp
                push    offset loc_482B61
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                movzx   eax, word ptr [ecx]
                add     eax, 0FFFFFFDFh ; switch 8 cases
                cmp     eax, 7
                ja      def_482873      ; jumptable 00482873 default case, cases 37,39
                jmp     jpt_482873[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_482873      dd offset loc_482941    ; DATA XREF: _TFormPerforator000000_Edit1KeyDown+33↑r
                dd offset loc_4829E9    ; jump table for switch statement
                dd offset loc_482AF0
                dd offset loc_482AA2
                dd offset def_482873
                dd offset loc_48289A
                dd offset def_482873
                dd offset loc_4828E9
; ---------------------------------------------------------------------------

loc_48289A:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000000_Edit1KeyDown:jpt_482873↑o
                mov     word ptr [ecx], 0 ; jumptable 00482873 case 38
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+60Ch]
                test    ebx, ebx
                jle     def_482873      ; jumptable 00482873 default case, cases 37,39
                lea     edx, [ebp+var_8]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_8]
                mov     edx, ebx
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                call    sub_473ED0
                mov     eax, [ebp+var_4]
                dec     dword ptr [eax+60Ch]
                push    ebp
                call    sub_482798
                pop     ecx
                jmp     def_482873      ; jumptable 00482873 default case, cases 37,39
; ---------------------------------------------------------------------------

loc_4828E9:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000000_Edit1KeyDown:jpt_482873↑o
                mov     word ptr [ecx], 0 ; jumptable 00482873 case 40
                mov     eax, [ebp+var_4]
                mov     esi, [eax+60Ch]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+5B0h]
                mov     eax, [ebx+8ACh]
                dec     eax
                cmp     esi, eax
                jge     def_482873      ; jumptable 00482873 default case, cases 37,39
                lea     edx, [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_C]
                mov     edx, esi
                mov     eax, ebx
                call    sub_473ED0
                mov     eax, [ebp+var_4]
                inc     dword ptr [eax+60Ch]
                push    ebp
                call    sub_482798
                pop     ecx
                jmp     def_482873      ; jumptable 00482873 default case, cases 37,39
; ---------------------------------------------------------------------------

loc_482941:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000000_Edit1KeyDown:jpt_482873↑o
                mov     word ptr [ecx], 0 ; jumptable 00482873 case 33
                lea     edx, [ebp+var_10]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_10]
                mov     eax, [ebp+var_4]
                mov     edx, [eax+60Ch]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                call    sub_473ED0
                test    [ebp+arg_0], 4
                jz      short loc_482984
                mov     eax, [ebp+var_4]
                xor     edx, edx
                mov     [eax+60Ch], edx
                jmp     short loc_4829DD
; ---------------------------------------------------------------------------

loc_482984:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+135↑j
                mov     eax, [ebp+var_4]
                mov     edx, [eax+60Ch]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                movsx   eax, word ptr [eax+8B4h]
                sub     edx, eax
                xor     eax, eax
                call    sub_46EE54
                mov     edx, [ebp+var_4]
                mov     [edx+60Ch], eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                movsx   eax, word ptr [eax+8B4h]
                neg     eax
                push    eax             ; lParam
                push    0               ; wParam
                push    0B6h            ; Msg
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h] ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hWnd
                call    SendMessageA

loc_4829DD:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+142↑j
                push    ebp
                call    sub_482798
                pop     ecx
                jmp     def_482873      ; jumptable 00482873 default case, cases 37,39
; ---------------------------------------------------------------------------

loc_4829E9:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000000_Edit1KeyDown:jpt_482873↑o
                mov     word ptr [ecx], 0 ; jumptable 00482873 case 34
                lea     edx, [ebp+var_14]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_14]
                mov     eax, [ebp+var_4]
                mov     edx, [eax+60Ch]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                call    sub_473ED0
                test    [ebp+arg_0], 4
                jz      short loc_482A3A
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+8ACh]
                dec     eax
                mov     edx, [ebp+var_4]
                mov     [edx+60Ch], eax
                jmp     short loc_482A96
; ---------------------------------------------------------------------------

loc_482A3A:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+1DD↑j
                mov     eax, [ebp+var_4]
                mov     edx, [eax+60Ch]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+5B0h]
                movsx   eax, word ptr [ebx+8B4h]
                add     edx, eax
                mov     eax, [ebx+8ACh]
                dec     eax
                call    sub_46EE4C
                mov     edx, [ebp+var_4]
                mov     [edx+60Ch], eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                movsx   eax, word ptr [eax+8B4h]
                push    eax             ; lParam
                push    0               ; wParam
                push    0B6h            ; Msg
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h] ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hWnd
                call    SendMessageA

loc_482A96:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+1F8↑j
                push    ebp
                call    sub_482798
                pop     ecx
                jmp     def_482873      ; jumptable 00482873 default case, cases 37,39
; ---------------------------------------------------------------------------

loc_482AA2:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000000_Edit1KeyDown:jpt_482873↑o
                test    [ebp+arg_0], 4  ; jumptable 00482873 case 36
                jz      def_482873      ; jumptable 00482873 default case, cases 37,39
                mov     word ptr [ecx], 0
                lea     edx, [ebp+var_18]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_18]
                mov     eax, [ebp+var_4]
                mov     edx, [eax+60Ch]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                call    sub_473ED0
                mov     eax, [ebp+var_4]
                xor     edx, edx
                mov     [eax+60Ch], edx
                push    ebp
                call    sub_482798
                pop     ecx
                jmp     short def_482873 ; jumptable 00482873 default case, cases 37,39
; ---------------------------------------------------------------------------

loc_482AF0:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000000_Edit1KeyDown:jpt_482873↑o
                test    [ebp+arg_0], 4  ; jumptable 00482873 case 35
                jz      short def_482873 ; jumptable 00482873 default case, cases 37,39
                mov     word ptr [ecx], 0
                lea     edx, [ebp+var_1C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_1C]
                mov     eax, [ebp+var_4]
                mov     edx, [eax+60Ch]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                call    sub_473ED0
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+8ACh]
                dec     eax
                mov     edx, [ebp+var_4]
                mov     [edx+60Ch], eax
                push    ebp
                call    sub_482798
                pop     ecx

def_482873:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+2D↑j
                                        ; _TFormPerforator000000_Edit1KeyDown+33↑j ...
                xor     eax, eax        ; jumptable 00482873 default case, cases 37,39
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_482B68

loc_482B53:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+326↓j
                lea     eax, [ebp+var_1C]

; __fastcall Ibdatabaseinfo::TIBDatabaseInfo::GetWrites(void)
@Ibdatabaseinfo@TIBDatabaseInfo@GetWrites$qqrv:
                mov     edx, 6
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_482B61:                             ; DATA XREF: _TFormPerforator000000_Edit1KeyDown+19↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_482B53
; ---------------------------------------------------------------------------

loc_482B68:                             ; CODE XREF: _TFormPerforator000000_Edit1KeyDown+320↑j
                                        ; DATA XREF: _TFormPerforator000000_Edit1KeyDown+30E↑o
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn    4
```

## `Edit1Exit` — `TFormPerforator000000` @ `0x482b70`

```asm
_TFormPerforator000000_Edit1Exit proc near ; DATA XREF: CODE:00478D6E↑o

var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    0
                push    ebx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_482C0E
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_4]
                mov     eax, [ebx+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_4]
                mov     edx, [ebx+60Ch]
                mov     eax, [ebx+5B0h]
                call    sub_473ED0
                lea     ecx, [ebp+var_8]
                mov     edx, [ebx+610h]
                mov     eax, [ebx+5B0h]
                call    sub_473E78
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_482C1C
                mov     ax, [ebx+610h]
                mov     [ebx+0C20h], ax
                mov     dl, 1           ; bool
                mov     eax, [ebx+368h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+36Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_482C15

loc_482BFD:                             ; CODE XREF: _TFormPerforator000000_Edit1Exit+A3↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_482C0E:                             ; DATA XREF: _TFormPerforator000000_Edit1Exit+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_482BFD
; ---------------------------------------------------------------------------

loc_482C15:                             ; CODE XREF: _TFormPerforator000000_Edit1Exit+9D↑j
                                        ; DATA XREF: _TFormPerforator000000_Edit1Exit+88↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `HeaderControl2SectionClick` — `TFormPerforator000000` @ `0x482c6c`

```asm
_TFormPerforator000000_HeaderControl2SectionClick proc near
                                        ; DATA XREF: CODE:00478E17↑o

var_34          = dword ptr -34h
var_30          = dword ptr -30h
var_2C          = dword ptr -2Ch
var_28          = dword ptr -28h
var_24          = dword ptr -24h
var_20          = dword ptr -20h
var_1C          = dword ptr -1Ch
var_18          = dword ptr -18h
var_14          = dword ptr -14h
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_8           = byte ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    ecx
                mov     ecx, 6

loc_482C75:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+E↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_482C75
                xchg    ecx, [ebp+var_4]
                push    ebx
                push    esi
                push    edi
                mov     esi, ecx
                mov     [ebp+var_4], edx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_483760
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                xor     edx, edx        ; bool
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+5D8h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+5DCh] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; int
                mov     eax, [ebx+430h] ; this
                call    @Stdctrls@TCustomListBox@SetColumns$qqri ; Stdctrls::TCustomListBox::SetColumns(int)
                xor     edx, edx        ; bool
                mov     eax, [ebx+434h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     eax, [ebx+430h]
                mov     edx, [eax]
                call    dword ptr [edx+0D8h]
                mov     eax, [ebx+5E0h]
                mov     edx, [eax]
                call    dword ptr [edx+0D8h]
                mov     edi, [ebx+440h]
                mov     eax, [edi+0Ch]
                mov     [ebp+var_10], eax
                mov     esi, [esi+8]
                mov     eax, [edi+208h] ; this
                mov     edx, esi        ; int
                call    sub_43A3AC
                call    @Comctrls@THeaderSection@GetLeft$qqrv ; Comctrls::THeaderSection::GetLeft(void)
                add     eax, [edi+40h]
                push    eax
                mov     eax, [ebx+440h]
                mov     eax, [eax+208h] ; this
                mov     edx, esi        ; int
                call    sub_43A3AC
                pop     edx
                add     edx, [eax+10h]
                sub     edx, 5          ; int
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     eax, esi
                cmp     eax, 11h        ; switch 18 cases
                ja      def_482D49      ; jumptable 00482D49 default case, case 0
                jmp     jpt_482D49[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_482D49      dd offset def_482D49    ; DATA XREF: _TFormPerforator000000_HeaderControl2SectionClick+DD↑r
                dd offset loc_482D98    ; jump table for switch statement
                dd offset loc_482EB8
                dd offset loc_482FBA
                dd offset loc_483588
                dd offset loc_483588
                dd offset loc_4830C9
                dd offset loc_483177
                dd offset loc_483177
                dd offset loc_483177
                dd offset loc_483251
                dd offset loc_4832CF
                dd offset loc_483485
                dd offset loc_483485
                dd offset loc_483588
                dd offset loc_483588
                dd offset loc_483588
                dd offset loc_483588
; ---------------------------------------------------------------------------

loc_482D98:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+DD↑j
                                        ; DATA XREF: _TFormPerforator000000_HeaderControl2SectionClick:jpt_482D49↑o
                mov     [ebp+var_C], 1  ; jumptable 00482D49 case 1
                mov     dl, 1           ; bool
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5D8h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5DCh] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, offset _str_________________27.Text ; System::AnsiString
                mov     eax, [ebx+428h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_I8_6___________.Text ; System::AnsiString
                mov     eax, [ebx+42Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0_____________.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1_____________.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__2_____________.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__3_____________.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__4_____________.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__5_____________.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__6_____________.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__7_____________.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     edx, 1FBh       ; int
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                jmp     def_482D49      ; jumptable 00482D49 default case, case 0
; ---------------------------------------------------------------------------

loc_482EB8:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+DD↑j
                                        ; DATA XREF: _TFormPerforator000000_HeaderControl2SectionClick:jpt_482D49↑o
                mov     [ebp+var_C], 3  ; jumptable 00482D49 case 2
                mov     edx, offset _str____________.Text ; System::AnsiString
                mov     eax, [ebx+428h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     edx, edx        ; System::AnsiString
                mov     eax, [ebx+42Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     eax, eax
                mov     [ebp+var_14], eax

loc_482EE1:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+2EF↓j
                mov     eax, [ebp+var_14]
                mov     eax, [ebx+eax*4+7A0h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_482F54
                lea     edx, [ebp+var_1C]
                mov     eax, [ebp+var_14]
                mov     eax, [ebx+eax*4+7A0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_1C] ; System::AnsiString
                lea     edx, [ebp+var_18]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_18]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                lea     edx, [ebp+var_24]
                mov     eax, [ebp+var_14] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_24] ; void *
                lea     eax, [ebp+var_20] ; int
                mov     edx, offset _str___38.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_20]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+5E0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_482F54:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+286↑j
                inc     [ebp+var_14]
                cmp     [ebp+var_14], 10h
                jnz     short loc_482EE1
                mov     edx, 64h ; 'd'  ; int
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     eax, [ebx+430h]
                mov     edx, [eax]
                call    dword ptr [edx+0C8h]
                dec     eax
                jge     short loc_482F9B
                push    0               ; uType
                mov     ecx, offset dword_483BA0 ; lpCaption
                mov     edx, offset dword_483BAC ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     def_482D49      ; jumptable 00482D49 default case, case 0
; ---------------------------------------------------------------------------

loc_482F9B:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+310↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                jmp     def_482D49      ; jumptable 00482D49 default case, case 0
; ---------------------------------------------------------------------------

loc_482FBA:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+DD↑j
                                        ; DATA XREF: _TFormPerforator000000_HeaderControl2SectionClick:jpt_482D49↑o
                mov     dl, 1           ; jumptable 00482D49 case 3
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_C], 6
                mov     edx, offset _str____________.Text ; System::AnsiString
                mov     eax, [ebx+428h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     edx, edx        ; System::AnsiString
                mov     eax, [ebx+42Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     eax, eax
                mov     [ebp+var_14], eax

loc_482FF0:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+3FE↓j
                mov     eax, [ebp+var_14]
                mov     eax, [ebx+eax*4+7A0h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_483063
                lea     edx, [ebp+var_2C]
                mov     eax, [ebp+var_14]
                mov     eax, [ebx+eax*4+7A0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_2C] ; System::AnsiString
                lea     edx, [ebp+var_28]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_28]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                lea     edx, [ebp+var_34]
                mov     eax, [ebp+var_14] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_34] ; void *
                lea     eax, [ebp+var_30] ; int
                mov     edx, offset _str___38.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_30]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+5E0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_483063:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+395↑j
                inc     [ebp+var_14]
                cmp     [ebp+var_14], 10h
                jnz     short loc_482FF0
                mov     edx, 64h ; 'd'  ; int
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     eax, [ebx+430h]
                mov     edx, [eax]
                call    dword ptr [edx+0C8h]
                dec     eax
                jge     short loc_4830AA
                push    0               ; uType
                mov     ecx, offset dword_483BA0 ; lpCaption
                mov     edx, offset dword_483BAC ; lpText
                mov     eax, ds:off_48A430
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     def_482D49      ; jumptable 00482D49 default case, case 0
; ---------------------------------------------------------------------------

loc_4830AA:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+41F↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                jmp     def_482D49      ; jumptable 00482D49 default case, case 0
; ---------------------------------------------------------------------------

loc_4830C9:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+DD↑j
                                        ; DATA XREF: _TFormPerforator000000_HeaderControl2SectionClick:jpt_482D49↑o
                mov     dl, 1           ; jumptable 00482D49 case 6
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_C], 2
                mov     edx, offset _str_________________28.Text ; System::AnsiString
                mov     eax, [ebx+428h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_SC1_SC0________.Text ; System::AnsiString
                mov     eax, [ebx+42Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___0___0________.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___0___1________.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___0________.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___1________.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     edx, 0DCh       ; int
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                jmp     def_482D49      ; jumptable 00482D49 default case, case 0
; ---------------------------------------------------------------------------

loc_483177:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+DD↑j
                                        ; DATA XREF: _TFormPerforator000000_HeaderControl2SectionClick:jpt_482D49↑o
                mov     dl, 1           ; jumptable 00482D49 cases 7-9
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_C], 7
                mov     edx, offset _str_________________29.Text ; System::AnsiString
                mov     eax, [ebx+428h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str__CS_W_EA_______.Text ; System::AnsiString
                mov     eax, [ebx+42Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___0___0____1___.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___0___1____1___.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___0____0___.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___0____1___.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___1____0___.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___1____1___.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     edx, 0A0h       ; int
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                jmp     def_482D49      ; jumptable 00482D49 default case, case 0
; ---------------------------------------------------------------------------

loc_483251:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+DD↑j
                                        ; DATA XREF: _TFormPerforator000000_HeaderControl2SectionClick:jpt_482D49↑o
                mov     [ebp+var_C], 0Ah ; jumptable 00482D49 case 10
                mov     dl, 1           ; bool
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, offset _str____________3.Text ; System::AnsiString
                mov     eax, [ebx+428h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str__________.Text ; System::AnsiString
                mov     eax, [ebx+42Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+434h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1
                mov     eax, [ebx+434h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     eax, [ebx+434h]
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]
                xor     edx, edx        ; bool
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, 5Ah ; 'Z'  ; int
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                jmp     def_482D49      ; jumptable 00482D49 default case, case 0
; ---------------------------------------------------------------------------

loc_4832CF:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+DD↑j
                                        ; DATA XREF: _TFormPerforator000000_HeaderControl2SectionClick:jpt_482D49↑o
                mov     dl, 1           ; jumptable 00482D49 case 11
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_C], 0Bh
                mov     edx, offset _str_________________30.Text ; System::AnsiString
                mov     eax, [ebx+428h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_________________31.Text ; System::AnsiString
                mov     eax, [ebx+42Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0_____JZ______.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1_____CJS_____.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__2_____JMAP____.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__3_____CJP_____.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__4_____PUSH____.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__5_____JSRP____.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__6_____CJV_____.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__7_____JRP_____.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__8_____RFCT____.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__9_____RPCT____.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__A_____CRPN____.Text ; str__A_____CRPN__
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__B_____CJPP____.Text ; str__B_____CJPP__
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__C_____LDCT____.Text ; str__C_____LDCT__
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__D_____LOOP____.Text ; str__D_____LOOP__
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__E_____CONT____.Text ; str__E_____CONT__
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__F_____TWB_____.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     edx, 122h       ; int
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                jmp     def_482D49      ; jumptable 00482D49 default case, case 0
; ---------------------------------------------------------------------------

loc_483485:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+DD↑j
                                        ; DATA XREF: _TFormPerforator000000_HeaderControl2SectionClick:jpt_482D49↑o
                mov     dl, 1           ; jumptable 00482D49 cases 12,13
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_C], 0Ch
                mov     edx, offset _str_________________32.Text ; System::AnsiString
                mov     eax, [ebx+428h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___A1_A0___U____.Text ; System::AnsiString
                mov     eax, [ebx+42Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___0___0____0___.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___0___0____1____0.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___0___1____0___.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___0___1____1____0.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___0____0____0.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___0____1____0.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___1____0____0.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___1____1____0.Text
                mov     eax, [ebx+430h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     edx, 78h ; 'x'  ; int
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                jmp     short def_482D49 ; jumptable 00482D49 default case, case 0
; ---------------------------------------------------------------------------

loc_483588:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+DD↑j
                                        ; DATA XREF: _TFormPerforator000000_HeaderControl2SectionClick:jpt_482D49↑o
                xor     edx, edx        ; jumptable 00482D49 cases 4,5,14-17
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                cmp     [ebp+var_10], 0
                jnz     short loc_4835B1
                mov     [ebp+var_10], 1
                lea     eax, [ebp+var_8]
                mov     edx, offset _str_1_12.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short loc_4835C3
; ---------------------------------------------------------------------------

loc_4835B1:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+92D↑j
                xor     eax, eax
                mov     [ebp+var_10], eax
                lea     eax, [ebp+var_8]
                mov     edx, offset _str_0_12.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)

loc_4835C3:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+943↑j
                mov     [ebp+var_C], esi
                lea     edx, [ebp+var_8]
                mov     eax, ds:dword_48BC70
                mov     eax, [eax+5B0h] ; this
                mov     ecx, [ebp+var_C]
                call    sub_46FE70
                mov     eax, [ebx+440h]
                mov     edx, [ebp+var_10]
                mov     [eax+0Ch], edx

def_482D49:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+D7↑j
                                        ; _TFormPerforator000000_HeaderControl2SectionClick+DD↑j ...
                mov     eax, [ebx+430h] ; jumptable 00482D49 default case, case 0
                mov     edx, [ebp+var_C]
                mov     [eax+0Ch], edx
                xor     edx, edx
                mov     ecx, [eax]
                call    dword ptr [ecx+0D0h]
                xor     edx, edx
                mov     eax, [ebx+5D8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+0D0h]
                xor     edx, edx
                mov     eax, [ebx+5DCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+0D0h]
                mov     edi, [ebx+430h]
                cmp     dword ptr [edi+22Ch], 0
                jz      short loc_483645
                mov     eax, edi        ; this
                call    @Stdctrls@TCustomListBox@GetItemHeight$qqrv ; Stdctrls::TCustomListBox::GetItemHeight(void)
                mov     edx, eax
                shl     edx, 3
                add     edx, 5          ; int
                mov     eax, edi        ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                jmp     short loc_48366C
; ---------------------------------------------------------------------------

loc_483645:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+9BF↑j
                mov     eax, [ebx+430h]
                mov     eax, [eax+218h]
                mov     edx, [eax]
                call    dword ptr [edx+14h]
                push    eax
                mov     eax, edi        ; this
                call    @Stdctrls@TCustomListBox@GetItemHeight$qqrv ; Stdctrls::TCustomListBox::GetItemHeight(void)
                pop     edx
                imul    edx, eax
                add     edx, 5          ; int
                mov     eax, edi        ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)

loc_48366C:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+9D7↑j
                cmp     esi, 1
                jz      short loc_48368A
                mov     eax, [ebx+424h]
                mov     edx, [eax+48h]
                sub     edx, 5          ; int
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                jmp     short loc_48369A
; ---------------------------------------------------------------------------

loc_48368A:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+A03↑j
                mov     edx, 15Eh       ; int
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)

loc_48369A:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+A1C↑j
                mov     eax, [ebx+430h]
                mov     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+5D8h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                mov     eax, [ebx+430h]
                mov     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+5DCh] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                mov     eax, [ebx+430h]
                mov     edx, [eax+44h]  ; int
                mov     eax, [ebx+5D8h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+430h]
                mov     edx, [eax+44h]  ; int
                mov     eax, [ebx+5DCh] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                cmp     esi, 0Ah
                jnz     short loc_483701
                mov     edx, 3Ch ; '<'  ; int
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                jmp     short loc_483718
; ---------------------------------------------------------------------------

loc_483701:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+A81↑j
                mov     eax, [ebx+430h]
                mov     edx, [eax+4Ch]
                add     edx, 1Eh        ; int
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)

loc_483718:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+A93↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_483767

loc_483725:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+AF9↓j
                lea     eax, [ebp+var_34]
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_2C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_28]
                mov     edx, 3
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_1C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_18]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_483760:                             ; DATA XREF: _TFormPerforator000000_HeaderControl2SectionClick+20↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_483725
; ---------------------------------------------------------------------------

loc_483767:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2SectionClick+AF3↑j
                                        ; DATA XREF: _TFormPerforator000000_HeaderControl2SectionClick+AB4↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `ComboBox1DblClick` — `TFormPerforator000000` @ `0x484344`

```asm
_TFormPerforator000000_ComboBox1DblClick proc near
                                        ; CODE XREF: _TFormPerforator000000_ComboBox1KeyPress+A↓p
                                        ; _TFormPerforator000000_L1DblClick+1C↓p ...

var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    0
                push    0
                push    ebx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_4843DA
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     eax, [ebp+var_8]
                push    eax
                lea     edx, [ebp+var_C]
                mov     eax, [ebx+434h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C]
                mov     ecx, 2
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     ecx, [ebp+var_8] ; void *
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str_0_13.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                lea     edx, [ebp+var_4]
                mov     eax, ds:dword_48BC70
                mov     eax, [eax+5B0h] ; this
                mov     ecx, 0Ah
                call    sub_46FE70
                xor     edx, edx        ; bool
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_4843E1

loc_4843C4:                             ; CODE XREF: _TFormPerforator000000_ComboBox1DblClick+9B↓j
                lea     eax, [ebp+var_C]
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_4843DA:                             ; DATA XREF: _TFormPerforator000000_ComboBox1DblClick+F↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_4843C4
; ---------------------------------------------------------------------------

loc_4843E1:                             ; CODE XREF: _TFormPerforator000000_ComboBox1DblClick+95↑j
                                        ; DATA XREF: _TFormPerforator000000_ComboBox1DblClick+7B↑o
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `ComboBox1KeyPress` — `TFormPerforator000000` @ `0x4843f4`

```asm
_TFormPerforator000000_ComboBox1KeyPress proc near ; DATA XREF: CODE:00478E50↑o
                cmp     byte ptr [ecx], 0Dh
                jnz     short locret_484403
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_ComboBox1DblClick

locret_484403:                          ; CODE XREF: _TFormPerforator000000_ComboBox1KeyPress+3↑j
                retn
```

## `L1DblClick` — `TFormPerforator000000` @ `0x484404`

```asm
_TFormPerforator000000_L1DblClick proc near ; DATA XREF: CODE:00478E68↑o
                mov     eax, [eax+430h]
                cmp     byte ptr [eax+57h], 1
                jnz     short loc_48441B
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_ListBox1DblClick
                retn
; ---------------------------------------------------------------------------

loc_48441B:                             ; CODE XREF: _TFormPerforator000000_L1DblClick+A↑j
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_ComboBox1DblClick
                retn
```

## `L11DblClick` — `TFormPerforator000000` @ `0x484428`

```asm
_TFormPerforator000000_L11DblClick proc near ; DATA XREF: CODE:00478E79↑o
                mov     eax, [eax+430h]
                cmp     byte ptr [eax+57h], 1
                jnz     short loc_48443F
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_ListBox1DblClick
                retn
; ---------------------------------------------------------------------------

loc_48443F:                             ; CODE XREF: _TFormPerforator000000_L11DblClick+A↑j
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_ComboBox1DblClick
                retn
```

## `ListBox1DblClick` — `TFormPerforator000000` @ `0x48444c`

```asm
_TFormPerforator000000_ListBox1DblClick proc near
                                        ; CODE XREF: _TFormPerforator000000_L1DblClick+11↑p
                                        ; _TFormPerforator000000_L11DblClick+11↑p ...

var_44          = dword ptr -44h
var_40          = dword ptr -40h
var_3C          = dword ptr -3Ch
var_38          = dword ptr -38h
var_34          = dword ptr -34h
var_30          = dword ptr -30h
var_2C          = dword ptr -2Ch
var_28          = dword ptr -28h
var_24          = dword ptr -24h
var_20          = dword ptr -20h
var_1C          = dword ptr -1Ch
var_18          = dword ptr -18h
var_14          = dword ptr -14h
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = byte ptr -4

                push    ebp
                mov     ebp, esp
                mov     ecx, 8

loc_484454:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_484454
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_484821
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebx+430h]
                mov     esi, [eax+0Ch]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                mov     edi, eax
                mov     eax, [ebx+5D8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                mov     [ebp+var_8], eax
                mov     eax, [ebx+5DCh]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                mov     [ebp+var_C], eax
                cmp     esi, 3
                jz      short loc_4844B2
                cmp     esi, 6
                jnz     def_4844DD      ; jumptable 004844DD default case

loc_4844B2:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+5B↑j
                lea     ecx, [ebp+var_10]
                mov     eax, [ebx+5E0h]
                mov     eax, [eax+218h] ; this
                mov     edx, edi        ; int
                call    sub_41AF48
                mov     eax, [ebp+var_10] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                mov     edi, eax
                mov     eax, edi
                cmp     eax, 0Fh        ; switch 16 cases
                ja      def_4844DD      ; jumptable 004844DD default case
                jmp     jpt_4844DD[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_4844DD      dd offset loc_484524    ; DATA XREF: _TFormPerforator000000_ListBox1DblClick+91↑r
                dd offset loc_484536    ; jump table for switch statement
                dd offset loc_484548
                dd offset loc_48455A
                dd offset loc_48456C
                dd offset loc_48457E
                dd offset loc_484590
                dd offset loc_4845A2
                dd offset loc_4845B1
                dd offset loc_4845C0
                dd offset loc_4845CF
                dd offset loc_4845DE
                dd offset loc_4845ED
                dd offset loc_4845FC
                dd offset loc_48460B
                dd offset loc_48461A
; ---------------------------------------------------------------------------

loc_484524:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 0
                mov     edx, offset _str_0_14.Text ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_4844DD      ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_484536:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 1
                mov     edx, offset _str_1_13.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_4844DD      ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_484548:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 2
                mov     edx, offset _str_2.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_4844DD      ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_48455A:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 3
                mov     edx, offset _str_3.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_4844DD      ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_48456C:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 4
                mov     edx, offset _str_4.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_4844DD      ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_48457E:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 5
                mov     edx, offset _str_5.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_4844DD      ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_484590:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 6
                mov     edx, offset _str_6.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_4844DD      ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_4845A2:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 7
                mov     edx, offset _str_7_1.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_4844DD ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_4845B1:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 8
                mov     edx, offset _str_8.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_4844DD ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_4845C0:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 9
                mov     edx, offset _str_9.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_4844DD ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_4845CF:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 10
                mov     edx, offset _str_A_0.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_4844DD ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_4845DE:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 11
                mov     edx, offset _str_B.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_4844DD ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_4845ED:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 12
                mov     edx, offset _str_C.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_4844DD ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_4845FC:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 13
                mov     edx, offset _str_D.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_4844DD ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_48460B:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 14
                mov     edx, offset _str_E.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_4844DD ; jumptable 004844DD default case
; ---------------------------------------------------------------------------

loc_48461A:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+91↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_4844DD↑o
                lea     eax, [ebp+var_4] ; jumptable 004844DD case 15
                mov     edx, offset _str_F_0.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)

def_4844DD:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+60↑j
                                        ; _TFormPerforator000000_ListBox1DblClick+8B↑j ...
                mov     eax, esi        ; jumptable 004844DD default case
                cmp     eax, 0Ch        ; switch 13 cases
                ja      def_484638      ; jumptable 00484638 default case, cases 0,3-6,8-10
                mov     al, byte_48463F[eax]
                jmp     jpt_484638[eax*4] ; switch jump
; ---------------------------------------------------------------------------
byte_48463F     db      0,     1,     2,     0
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick+1E6↑r
                db      0,     0,     0,     3 ; indirect table for switch statement
                db      0,     0,     0,     4
                db      5
jpt_484638      dd offset def_484638    ; DATA XREF: _TFormPerforator000000_ListBox1DblClick+1EC↑r
                dd offset loc_484664    ; jump table for switch statement
                dd offset loc_484702
                dd offset loc_48473E
                dd offset loc_484777
                dd offset loc_4847A5
; ---------------------------------------------------------------------------

loc_484664:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+1EC↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_484638↑o
                lea     eax, [ebp+var_14] ; jumptable 00484638 case 1
                push    eax
                lea     ecx, [ebp+var_18]
                mov     eax, [ebx+430h]
                mov     eax, [eax+218h] ; this
                mov     edx, edi        ; int
                call    sub_41AF48
                mov     eax, [ebp+var_18]
                mov     ecx, 1
                xor     edx, edx
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                push    [ebp+var_14]
                lea     eax, [ebp+var_1C]
                push    eax
                lea     ecx, [ebp+var_20]
                mov     eax, [ebx+5D8h]
                mov     eax, [eax+218h] ; this
                mov     edx, [ebp+var_8] ; int
                call    sub_41AF48
                mov     eax, [ebp+var_20]
                mov     ecx, 1
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                push    [ebp+var_1C]
                lea     eax, [ebp+var_24]
                push    eax
                lea     ecx, [ebp+var_28]
                mov     eax, [ebx+5DCh]
                mov     eax, [eax+218h] ; this
                mov     edx, [ebp+var_C] ; int
                call    sub_41AF48
                mov     eax, [ebp+var_28]
                mov     ecx, 1
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                push    [ebp+var_24]
                lea     eax, [ebp+var_4]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                jmp     def_484638      ; jumptable 00484638 default case, cases 0,3-6,8-10
; ---------------------------------------------------------------------------

loc_484702:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+1EC↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_484638↑o
                lea     eax, [ebp+var_4] ; jumptable 00484638 case 2
                push    eax
                lea     ecx, [ebp+var_30]
                mov     eax, [ebx+430h]
                mov     eax, [eax+218h] ; this
                mov     edx, edi        ; int
                call    sub_41AF48
                mov     eax, [ebp+var_30]
                lea     edx, [ebp+var_2C]
                call    sub_479084
                mov     eax, [ebp+var_2C]
                mov     ecx, 2
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                jmp     def_484638      ; jumptable 00484638 default case, cases 0,3-6,8-10
; ---------------------------------------------------------------------------

loc_48473E:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+1EC↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_484638↑o
                lea     eax, [ebp+var_4] ; jumptable 00484638 case 7
                push    eax
                lea     ecx, [ebp+var_38]
                mov     eax, [ebx+430h]
                mov     eax, [eax+218h] ; this
                mov     edx, edi        ; int
                call    sub_41AF48
                mov     eax, [ebp+var_38]
                lea     edx, [ebp+var_34]
                call    sub_479084
                mov     eax, [ebp+var_34]
                mov     ecx, 3
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                jmp     short def_484638 ; jumptable 00484638 default case, cases 0,3-6,8-10
; ---------------------------------------------------------------------------

loc_484777:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+1EC↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_484638↑o
                lea     eax, [ebp+var_4] ; jumptable 00484638 case 11
                push    eax
                lea     ecx, [ebp+var_3C]
                mov     eax, [ebx+430h]
                mov     eax, [eax+218h] ; this
                mov     edx, edi        ; int
                call    sub_41AF48
                mov     eax, [ebp+var_3C]
                mov     ecx, 1
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                jmp     short def_484638 ; jumptable 00484638 default case, cases 0,3-6,8-10
; ---------------------------------------------------------------------------

loc_4847A5:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+1EC↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick:jpt_484638↑o
                lea     eax, [ebp+var_4] ; jumptable 00484638 case 12
                push    eax
                lea     ecx, [ebp+var_44]
                mov     eax, [ebx+430h]
                mov     eax, [eax+218h] ; this
                mov     edx, edi        ; int
                call    sub_41AF48
                mov     eax, [ebp+var_44]
                lea     edx, [ebp+var_40]
                call    sub_479084
                mov     eax, [ebp+var_40]
                mov     ecx, 3
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)

def_484638:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+1E0↑j
                                        ; _TFormPerforator000000_ListBox1DblClick+1EC↑j ...
                lea     edx, [ebp+var_4] ; jumptable 00484638 default case, cases 0,3-6,8-10
                mov     eax, ds:dword_48BC70
                mov     eax, [eax+5B0h] ; this
                mov     ecx, esi
                call    sub_46FE70
                xor     edx, edx        ; bool
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_484828

loc_48480B:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+3DA↓j
                lea     eax, [ebp+var_44]
                mov     edx, 0Eh
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_484821:                             ; DATA XREF: _TFormPerforator000000_ListBox1DblClick+18↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_48480B
; ---------------------------------------------------------------------------

loc_484828:                             ; CODE XREF: _TFormPerforator000000_ListBox1DblClick+3D4↑j
                                        ; DATA XREF: _TFormPerforator000000_ListBox1DblClick+3BA↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `Panel4DblClick` — `TFormPerforator000000` @ `0x4848f0`

```asm
_TFormPerforator000000_Panel4DblClick proc near ; DATA XREF: CODE:00478EA2↑o
                mov     eax, [eax+430h]
                cmp     byte ptr [eax+57h], 1
                jnz     short loc_484907
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_ListBox1DblClick
                retn
; ---------------------------------------------------------------------------

loc_484907:                             ; CODE XREF: _TFormPerforator000000_Panel4DblClick+A↑j
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_ComboBox1DblClick
                retn
```

## `ListBox1KeyPress` — `TFormPerforator000000` @ `0x484914`

```asm
_TFormPerforator000000_ListBox1KeyPress proc near ; DATA XREF: CODE:00478EB7↑o
                cmp     byte ptr [ecx], 0Dh
                jnz     short locret_484923
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_ListBox1DblClick

locret_484923:                          ; CODE XREF: _TFormPerforator000000_ListBox1KeyPress+3↑j
                retn
```

## `lRegName1Click` — `TFormPerforator000000` @ `0x484924`

```asm
_TFormPerforator000000_lRegName1Click proc near ; DATA XREF: CODE:00478F48↑o
                                        ; _TFormPerforator000000_FormCreate+B96↑o ...
                push    ebx
                push    esi
                push    edi
                mov     edi, edx
                mov     esi, eax
                xor     ebx, ebx

loc_48492D:                             ; CODE XREF: _TFormPerforator000000_lRegName1Click+55↓j
                cmp     edi, [esi+ebx*4+720h]
                jnz     short loc_484975
                mov     dl, 1
                mov     eax, [esi+ebx*4+7A0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [esi+ebx*4+670h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [esi+ebx*4+6B0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     eax, [esi+ebx*4+760h]
                mov     eax, [eax+68h]
                mov     edx, [esi+0C3Ch]
                call    unknown_libname_438 ; BDS 2005-2007 and Delphi6-7 Visual Component Library

loc_484975:                             ; CODE XREF: _TFormPerforator000000_lRegName1Click+10↑j
                inc     ebx
                cmp     ebx, 10h
                jnz     short loc_48492D
                pop     edi
                pop     esi
                pop     ebx
                retn
```

## `lRegED1Click` — `TFormPerforator000000` @ `0x484980`

```asm
_TFormPerforator000000_lRegED1Click proc near ; DATA XREF: CODE:00478F5D↑o
                                        ; _TFormPerforator000000_FormCreate+CB5↑o ...
                push    ebx
                push    esi
                push    edi
                push    ebp
                mov     ebp, edx
                mov     esi, eax
                xor     ebx, ebx

loc_48498A:                             ; CODE XREF: _TFormPerforator000000_lRegED1Click+53↓j
                mov     edi, [esi+ebx*4+7A0h]
                cmp     ebp, edi
                jnz     short loc_4849CF
                xor     edx, edx
                mov     eax, edi
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [esi+ebx*4+670h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [esi+ebx*4+6B0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     eax, [esi+ebx*4+760h]
                mov     eax, [eax+68h]
                mov     edx, [esi+0C38h]
                call    unknown_libname_438 ; BDS 2005-2007 and Delphi6-7 Visual Component Library

loc_4849CF:                             ; CODE XREF: _TFormPerforator000000_lRegED1Click+13↑j
                inc     ebx
                cmp     ebx, 10h
                jnz     short loc_48498A
                pop     ebp
                pop     edi
                pop     esi
                pop     ebx
                retn
```

## `HeaderControl2MouseMove` — `TFormPerforator000000` @ `0x4849dc`

```asm
_TFormPerforator000000_HeaderControl2MouseMove proc near
                                        ; DATA XREF: CODE:00478ECE↑o

var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4
arg_0           = dword ptr  8
arg_4           = dword ptr  0Ch

                push    ebp
                mov     ebp, esp
                add     esp, 0FFFFFFF4h
                push    ebx
                push    esi
                push    edi
                xor     ebx, ebx
                mov     [ebp+var_4], ebx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_484B1E
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     eax, [ebp+var_4]
                mov     edx, [ebx+608h]
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                mov     eax, [ebx+440h]
                mov     eax, [eax+208h]
                call    sub_419E18
                mov     edi, eax
                dec     edi
                test    edi, edi
                jl      loc_484ADD
                inc     edi
                xor     esi, esi

loc_484A27:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2MouseMove+FB↓j
                mov     eax, [ebx+440h]
                mov     eax, [eax+208h]
                call    sub_419E18
                mov     edx, eax
                dec     edx             ; int
                mov     eax, [ebx+440h]
                mov     eax, [eax+208h] ; this
                call    sub_43A3AC
                call    @Comctrls@THeaderSection@GetLeft$qqrv ; Comctrls::THeaderSection::GetLeft(void)
                cmp     eax, [ebp+arg_4]
                jge     short loc_484A79
                mov     eax, [ebx+440h]
                mov     eax, [eax+208h] ; this
                mov     edx, esi        ; int
                call    sub_43A3AC
                mov     edx, [eax+0Ch]
                lea     eax, [ebx+608h]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_484AD5
; ---------------------------------------------------------------------------

loc_484A79:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2MouseMove+78↑j
                mov     eax, [ebx+440h]
                mov     eax, [eax+208h] ; this
                mov     edx, esi        ; int
                call    sub_43A3AC
                call    @Comctrls@THeaderSection@GetLeft$qqrv ; Comctrls::THeaderSection::GetLeft(void)
                cmp     eax, [ebp+arg_4]
                jge     short loc_484AD5
                lea     edx, [esi+1]    ; int
                mov     eax, [ebx+440h]
                mov     eax, [eax+208h] ; this
                call    sub_43A3AC
                call    @Comctrls@THeaderSection@GetLeft$qqrv ; Comctrls::THeaderSection::GetLeft(void)
                cmp     eax, [ebp+arg_4]
                jle     short loc_484AD5
                mov     eax, [ebx+440h]
                mov     eax, [eax+208h] ; this
                mov     edx, esi        ; int
                call    sub_43A3AC
                mov     edx, [eax+0Ch]
                lea     eax, [ebx+608h]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)

loc_484AD5:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2MouseMove+9B↑j
                                        ; _TFormPerforator000000_HeaderControl2MouseMove+B8↑j ...
                inc     esi
                dec     edi
                jnz     loc_484A27

loc_484ADD:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2MouseMove+42↑j
                mov     eax, [ebp+arg_4]
                mov     [ebp+var_C], eax
                mov     eax, [ebp+arg_0]
                mov     [ebp+var_8], eax
                mov     eax, [ebp+var_4]
                mov     edx, [ebx+608h]
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_484B08
                mov     eax, ds:off_48A430
                mov     eax, [eax]
                lea     edx, [ebp+var_C]
                call    @Forms@TApplication@ActivateHint$qqrrx12Types@TPoint ; Forms::TApplication::ActivateHint(Types::TPoint &)

loc_484B08:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2MouseMove+11B↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_484B25

loc_484B15:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2MouseMove+147↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_484B1E:                             ; DATA XREF: _TFormPerforator000000_HeaderControl2MouseMove+13↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_484B15
; ---------------------------------------------------------------------------

loc_484B25:                             ; CODE XREF: _TFormPerforator000000_HeaderControl2MouseMove+141↑j
                                        ; DATA XREF: _TFormPerforator000000_HeaderControl2MouseMove+134↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn    8
```

## `ListBox2DblClick` — `TFormPerforator000000` @ `0x484b30`

```asm
_TFormPerforator000000_ListBox2DblClick proc near ; DATA XREF: CODE:00478EEC↑o
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_ListBox1DblClick
                retn
```

## `ListBox3DblClick` — `TFormPerforator000000` @ `0x484b3c`

```asm
_TFormPerforator000000_ListBox3DblClick proc near ; DATA XREF: CODE:00478F03↑o
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_ListBox1DblClick
                retn
```

## `ListBox2KeyPress` — `TFormPerforator000000` @ `0x484b48`

```asm
_TFormPerforator000000_ListBox2KeyPress proc near ; DATA XREF: CODE:00478F1A↑o
                cmp     byte ptr [ecx], 0Dh
                jnz     short locret_484B57
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_ListBox1DblClick

locret_484B57:                          ; CODE XREF: _TFormPerforator000000_ListBox2KeyPress+3↑j
                retn
```

## `ListBox3KeyPress` — `TFormPerforator000000` @ `0x484b58`

```asm
_TFormPerforator000000_ListBox3KeyPress proc near ; DATA XREF: CODE:00478F31↑o
                cmp     byte ptr [ecx], 0Dh
                jnz     short locret_484B67
                mov     eax, ds:dword_48BC70
                call    _TFormPerforator000000_ListBox1DblClick

locret_484B67:                          ; CODE XREF: _TFormPerforator000000_ListBox3KeyPress+3↑j
                retn
```

## `lRegED1Change` — `TFormPerforator000000` @ `0x484b68`

```asm
_TFormPerforator000000_lRegED1Change proc near ; DATA XREF: CODE:00478F70↑o
                                        ; _TFormPerforator000000_FormCreate+CC5↑o ...

var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    0
                push    0
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], edx
                mov     esi, eax
                xor     eax, eax
                push    ebp
                push    offset loc_484BEA
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                xor     ebx, ebx

loc_484B89:                             ; CODE XREF: _TFormPerforator000000_lRegED1Change+62↓j
                mov     edi, [esi+ebx*4+7A0h]
                cmp     edi, [ebp+var_4]
                jnz     short loc_484BC6
                lea     edx, [ebp+var_C]
                mov     eax, edi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C] ; System::AnsiString
                lea     edx, [ebp+var_8]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_8] ; int
                mov     edx, offset _str___5.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, [esi+ebx*4+760h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_484BC6:                             ; CODE XREF: _TFormPerforator000000_lRegED1Change+2B↑j
                inc     ebx
                cmp     ebx, 10h
                jnz     short loc_484B89
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_484BF1

loc_484BD9:                             ; CODE XREF: _TFormPerforator000000_lRegED1Change+87↓j
                lea     eax, [ebp+var_C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_484BEA:                             ; DATA XREF: _TFormPerforator000000_lRegED1Change+14↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_484BD9
; ---------------------------------------------------------------------------

loc_484BF1:                             ; CODE XREF: _TFormPerforator000000_lRegED1Change+81↑j
                                        ; DATA XREF: _TFormPerforator000000_lRegED1Change+6C↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `N17Click` — `TFormPerforator000000` @ `0x484c04`

```asm
_TFormPerforator000000_N17Click proc near ; DATA XREF: CODE:00478F84↑o
                mov     eax, ds:off_48A410
                mov     eax, [eax]      ; this
                call    @Forms@TCustomForm@Show$qqrv ; Forms::TCustomForm::Show(void)
                retn
```

## `SpeedButton1Click` — `TFormPerforator000000` @ `0x484c14`

```asm
_TFormPerforator000000_SpeedButton1Click proc near ; DATA XREF: CODE:00478F93↑o
                call    _TFormPerforator000000_MenuResetClick
                retn
```

## `Action1Execute` — `TFormPerforator000000` @ `0x484c1c`

```asm
_TFormPerforator000000_Action1Execute proc near
                                        ; CODE XREF: _TFormPerforator000000_MenuReportClick+1B↑p
                                        ; DATA XREF: CODE:00478FAB↑o

var_1094        = dword ptr -1094h
var_1090        = dword ptr -1090h
var_108C        = dword ptr -108Ch
var_1088        = dword ptr -1088h
var_1084        = dword ptr -1084h
var_1080        = dword ptr -1080h
var_107C        = dword ptr -107Ch
var_1078        = dword ptr -1078h
var_1074        = dword ptr -1074h
var_1070        = dword ptr -1070h
var_106C        = dword ptr -106Ch
var_1068        = dword ptr -1068h
var_1064        = dword ptr -1064h
var_1060        = dword ptr -1060h
var_105C        = dword ptr -105Ch
var_1058        = dword ptr -1058h
var_1054        = dword ptr -1054h
var_1050        = dword ptr -1050h
var_104C        = dword ptr -104Ch
var_1048        = dword ptr -1048h
var_1044        = dword ptr -1044h
var_1040        = dword ptr -1040h
var_103C        = dword ptr -103Ch
var_1038        = dword ptr -1038h
var_1034        = dword ptr -1034h
var_1030        = dword ptr -1030h
var_102C        = dword ptr -102Ch
var_1028        = dword ptr -1028h
var_1024        = dword ptr -1024h
var_1020        = dword ptr -1020h
var_101C        = dword ptr -101Ch
var_1018        = dword ptr -1018h
var_1014        = dword ptr -1014h
var_1010        = dword ptr -1010h
var_100C        = dword ptr -100Ch
var_1008        = dword ptr -1008h
var_1004        = dword ptr -1004h
var_1000        = dword ptr -1000h
var_FFC         = dword ptr -0FFCh
var_FF8         = dword ptr -0FF8h
var_FF4         = dword ptr -0FF4h
var_FF0         = dword ptr -0FF0h
var_FEC         = dword ptr -0FECh
var_FE8         = dword ptr -0FE8h
var_FE4         = dword ptr -0FE4h
var_FE0         = dword ptr -0FE0h
var_FDC         = dword ptr -0FDCh
var_FD8         = dword ptr -0FD8h
var_FD4         = dword ptr -0FD4h
var_FD0         = dword ptr -0FD0h
var_FCC         = dword ptr -0FCCh
var_FC8         = dword ptr -0FC8h
var_FC4         = byte ptr -0FC4h
pvarg           = VARIANTARG ptr -20h
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                mov     ecx, 212h

loc_484C24:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_484C24
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], eax
                xor     eax, eax
                push    ebp
                push    offset loc_48713E
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]      ; this
                call    @Forms@TCustomForm@Show$qqrv ; Forms::TCustomForm::Show(void)
                lea     edx, [ebp+var_FC8]
                mov     eax, offset _str_Word_Basic.Text ; System::AnsiString
                call    @Comobj@CreateOleObject$qqrx17System@AnsiString ; Comobj::CreateOleObject(System::AnsiString)
                mov     edx, [ebp+var_FC8]
                lea     eax, [ebp+pvarg] ; pvarg
                call    @Variants@@VarFromDisp$qqrr8TVarDatax36System@_DelphiInterface$t9IDispatch_ ; Variants::__linkproc__ VarFromDisp(TVarData &,System::DelphiInterface<IDispatch>)
                push    offset dword_487160
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_48A5A0
                mov     eax, [eax]      ; this
                mov     dx, 0FFF5h
                call    @Forms@TScreen@SetCursor$qqr16Controls@TCursor ; Forms::TScreen::SetCursor(Controls::TCursor)
                push    offset dword_487174
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Eh
                push    offset dword_48718C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_________________33.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset nullsub_3
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487220
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487250
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_48727C
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4872B4
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4872E8
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_4872F8
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487318
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_48732C
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487318
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487360
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487318
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________________34.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487318
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_______________.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487318
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str__230101__220100.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487318
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Dh
                push    offset dword_48718C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4873F8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str________________.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________________35.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str________________.Text ; str__._._________
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________________0.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________________36.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_______________.Text ; str__._.________
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Eh
                push    offset dword_48718C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487174
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_______1.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_2006.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_487504
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487518
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, ds:off_48A410
                mov     eax, [eax]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                inc     eax             ; int
                lea     edx, [ebp+var_FCC]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     eax, [ebp+var_FCC]
                push    eax
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_48752C
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_48A410
                mov     eax, [eax]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 0Eh        ; switch 15 cases
                ja      def_4853F8      ; jumptable 004853F8 default case
                jmp     jpt_4853F8[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_4853F8      dd offset loc_48543B    ; DATA XREF: _TFormPerforator000000_Action1Execute+7DC↑r
                dd offset loc_485458    ; jump table for switch statement
                dd offset loc_485475
                dd offset loc_485492
                dd offset loc_4854AF
                dd offset loc_4854CC
                dd offset loc_4854E9
                dd offset loc_485506
                dd offset loc_485523
                dd offset loc_485540
                dd offset loc_48555D
                dd offset loc_485577
                dd offset loc_485591
                dd offset loc_4855AB
                dd offset loc_4855C5
; ---------------------------------------------------------------------------

loc_48543B:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset dword_487540 ; jumptable 004853F8 case 0
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_4853F8      ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_485458:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset dword_48759C ; jumptable 004853F8 case 1
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_4853F8      ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_485475:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset dword_487608 ; jumptable 004853F8 case 2
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_4853F8      ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_485492:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset _str_________________37.Text ; jumptable 004853F8 case 3
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_4853F8      ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_4854AF:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset _str_________________38.Text ; jumptable 004853F8 case 4
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_4853F8      ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_4854CC:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset _str_________________39.Text ; jumptable 004853F8 case 5
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_4853F8      ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_4854E9:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset _str_________________40.Text ; jumptable 004853F8 case 6
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_4853F8      ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_485506:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset _str_________________41.Text ; jumptable 004853F8 case 7
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_4853F8      ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_485523:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset _str_________________42.Text ; jumptable 004853F8 case 8
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_4853F8      ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_485540:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset _str_________________43.Text ; jumptable 004853F8 case 9
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_4853F8      ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_48555D:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset _str_________________44.Text ; jumptable 004853F8 case 10
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     short def_4853F8 ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_485577:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset _str_________________45.Text ; jumptable 004853F8 case 11
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     short def_4853F8 ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_485591:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset _str_________________46.Text ; jumptable 004853F8 case 12
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     short def_4853F8 ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_4855AB:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset _str_________________47.Text ; jumptable 004853F8 case 13
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     short def_4853F8 ; jumptable 004853F8 default case
; ---------------------------------------------------------------------------

loc_4855C5:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7DC↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute:jpt_4853F8↑o
                push    offset _str_________________48.Text ; jumptable 004853F8 case 14
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h

def_4853F8:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+7D6↑j
                                        ; _TFormPerforator000000_Action1Execute+837↑j ...
                push    offset _str___10.Text ; jumptable 004853F8 default case
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_____.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_M____________a_.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    12h
                push    2
                push    offset dword_487CD4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 14h
                push    offset dword_487CEC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487174
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    9
                push    offset dword_48718C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset byte_487D08
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D1C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset aI80     ; "I8-0"
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_A_1.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_B_0.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_C0_0.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str__OE_0.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_SC.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str__CS.Text ; str(void)
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str__W.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str__EA.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_D11_0.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_I3_0.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_A_1.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_U.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str__CCE_0.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_C0_0.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str__RLD_0.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str__0E_0.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+8ACh]
                dec     eax
                cmp     eax, 0
                jl      short loc_485B30
                mov     [ebp+var_10], eax
                mov     eax, [ebp+var_10]
                lea     ebx, [ebp+eax*4+var_FC4]

loc_485AE0:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+F12↓j
                lea     ecx, [ebp+var_FD0]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     edx, [ebp+var_FD0]
                mov     eax, offset _str___10.Text ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                call    unknown_libname_86 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                test    eax, eax
                jle     short loc_485B17
                xor     eax, eax
                mov     [ebx], eax
                jmp     short loc_485B24
; ---------------------------------------------------------------------------

loc_485B17:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+EF3↑j
                mov     dword ptr [ebx], 1
                mov     dword ptr [ebx+4], 1

loc_485B24:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+EF9↑j
                dec     [ebp+var_10]
                sub     ebx, 4
                cmp     [ebp+var_10], 0FFFFFFFFh
                jnz     short loc_485AE0

loc_485B30:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+EB5↑j
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+8ACh]
                dec     eax
                mov     [ebp+var_C], eax
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_485BC6
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_485B58:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+FA8↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_485BBD
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_FD4]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_FD4]
                mov     ecx, 3
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_485BBD:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+F3F↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_485B58

loc_485BC6:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+F2C↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_485C70
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_485C02:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1052↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_485C67
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_FD8]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_FD8]
                mov     ecx, 3
                mov     edx, 5
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_485C67:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+FE9↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_485C02

loc_485C70:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+FD6↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_485D1A
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_485CAC:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+10FC↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_485D11
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_FDC]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_FDC]
                mov     ecx, 1
                mov     edx, 9
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_485D11:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1093↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_485CAC

loc_485D1A:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1080↑j
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_485DB2
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_485D44:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1194↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_485DA9
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_FE0]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_FE0]
                mov     ecx, 1
                mov     edx, 0Bh
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_485DA9:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+112B↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_485D44

loc_485DB2:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1118↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_485E5C
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_485DEE:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+123E↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_485E53
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_FE4]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_FE4]
                mov     ecx, 1
                mov     edx, 0Eh
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_485E53:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+11D5↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_485DEE

loc_485E5C:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+11C2↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_485F06
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_485E98:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+12E8↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_485EFD
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_FE8]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_FE8]
                mov     ecx, 1
                mov     edx, 12h
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_485EFD:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+127F↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_485E98

loc_485F06:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+126C↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_485FB0
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_485F42:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1392↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_485FA7
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_FEC]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_FEC]
                mov     ecx, 2
                mov     edx, 15h
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_485FA7:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1329↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_485F42

loc_485FB0:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1316↑j
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_486048
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_485FDA:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+142A↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_48603F
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_FF0]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_FF0]
                mov     ecx, 1
                mov     edx, 19h
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_48603F:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+13C1↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_485FDA

loc_486048:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+13AE↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_4860F2
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_486084:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+14D4↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_4860E9
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_FF4]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_FF4]
                mov     ecx, 1
                mov     edx, 1Dh
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_4860E9:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+146B↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_486084

loc_4860F2:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1458↑j
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_48618A
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_48611C:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+156C↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_486181
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_FF8]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_FF8]
                mov     ecx, 1
                mov     edx, 21h ; '!'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_486181:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1503↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_48611C

loc_48618A:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+14F0↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_486234
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_4861C6:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1616↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_48622B
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_FFC]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_FFC]
                mov     ecx, 3
                mov     edx, 25h ; '%'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_48622B:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+15AD↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_4861C6

loc_486234:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+159A↑j
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_4862CC
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_48625E:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+16AE↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_4862C3
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_1000]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_1000]
                mov     ecx, 1
                mov     edx, 2Ah ; '*'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_4862C3:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1645↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_48625E

loc_4862CC:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1632↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_486376
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_486308:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1758↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_48636D
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_1004]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_1004]
                mov     ecx, 2
                mov     edx, 2Dh ; '-'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_48636D:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+16EF↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_486308

loc_486376:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+16DC↑j
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_48640E
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_4863A0:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+17F0↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_486405
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_1008]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_1008]
                mov     ecx, 1
                mov     edx, 30h ; '0'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_486405:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1787↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_4863A0

loc_48640E:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1774↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_4864B8
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_48644A:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+189A↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_4864AF
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_100C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_100C]
                mov     ecx, 1
                mov     edx, 34h ; '4'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_4864AF:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1831↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_48644A

loc_4864B8:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+181E↑j
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_486550
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_4864E2:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1932↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_486547
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_1010]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_1010]
                mov     ecx, 1
                mov     edx, 38h ; '8'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_486547:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+18C9↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_4864E2

loc_486550:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+18B6↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_4865FA
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_48658C:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+19DC↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_4865F1
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_1014]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_1014]
                mov     ecx, 1
                mov     edx, 3Ch ; '<'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_4865F1:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1973↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_48658C

loc_4865FA:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1960↑j
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_486692
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_486624:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1A74↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_486689
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_1018]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+5B0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_1018]
                mov     ecx, 1
                mov     edx, 40h ; '@'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_486689:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1A0B↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_486624

loc_486692:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+19F8↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_487E08
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487E1C
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    2
                push    2
                push    offset dword_487CD4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 14h
                push    offset dword_487CEC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    1
                push    64h ; 'd'
                push    offset dword_487E24
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 14h
                push    9
                push    offset dword_48718C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487E44
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487E50
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3CCh]
                mov     eax, [eax+8ACh]
                dec     eax
                cmp     eax, 0
                jl      loc_48694B
                mov     [ebp+var_10], eax
                mov     eax, [ebp+var_10]
                lea     ebx, [ebp+eax*4+var_FC4]

loc_486817:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1D29↓j
                lea     eax, [ebp+var_1020]
                push    eax
                lea     ecx, [ebp+var_1024]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3CCh]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     eax, [ebp+var_1024]
                mov     ecx, 12h
                mov     edx, 4
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_1020] ; System::AnsiString
                lea     edx, [ebp+var_101C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_101C]
                mov     edx, offset a0000 ; "0000"
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      loc_48692F
                lea     eax, [ebp+var_102C]
                push    eax
                lea     ecx, [ebp+var_1030]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3CCh]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     eax, [ebp+var_1030]
                mov     ecx, 12h
                mov     edx, 4
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_102C] ; System::AnsiString
                lea     edx, [ebp+var_1028]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_1028]
                mov     edx, offset _str_000000.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_48692F
                lea     eax, [ebp+var_1038]
                push    eax
                lea     ecx, [ebp+var_103C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3CCh]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     eax, [ebp+var_103C]
                mov     ecx, 12h
                mov     edx, 4
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_1038] ; System::AnsiString
                lea     edx, [ebp+var_1034]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_1034]
                mov     edx, offset _str_000000000000000_0.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_486935

loc_48692F:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1C55↑j
                                        ; _TFormPerforator000000_Action1Execute+1CB5↑j
                xor     eax, eax
                mov     [ebx], eax
                jmp     short loc_48693B
; ---------------------------------------------------------------------------

loc_486935:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1D11↑j
                mov     dword ptr [ebx], 1

loc_48693B:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1D17↑j
                dec     [ebp+var_10]
                sub     ebx, 4
                cmp     [ebp+var_10], 0FFFFFFFFh
                jnz     loc_486817

loc_48694B:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1BE8↑j
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3CCh]
                mov     eax, [eax+8ACh]
                dec     eax
                mov     [ebp+var_C], eax
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_4869E1
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_486973:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1DC3↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_4869D8
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_1040]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3CCh]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_1040]
                mov     ecx, 15h
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_4869D8:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1D5A↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_486973

loc_4869E1:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1D47↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      loc_486AC5
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_486A21:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1EA3↓j
                cmp     dword ptr [ebx], 1
                jnz     loc_486AB8
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_1044]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3CCh]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_1044]
                mov     ecx, 14h
                mov     edx, 17h
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                jmp     short loc_486A7D
; ---------------------------------------------------------------------------

loc_486A62:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1E70↓j
                mov     edx, [ebp+var_8]
                mov     eax, offset _str___10.Text ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                call    unknown_libname_86 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_8]
                mov     ecx, 1
                xchg    eax, edx
                call    @System@@LStrDelete$qqrv ; System::__linkproc__ LStrDelete(void)

loc_486A7D:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1E44↑j
                mov     edx, [ebp+var_8]
                mov     eax, offset _str___10.Text ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                call    unknown_libname_86 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                test    eax, eax
                jg      short loc_486A62
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_486AB8:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1E08↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     loc_486A21

loc_486AC5:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+1DF1↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_487E08
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str___________0.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    2
                push    2
                push    offset dword_487CD4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 14h
                push    offset dword_487CEC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    1
                push    64h ; 'd'
                push    offset dword_487E24
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 14h
                push    9
                push    offset dword_48718C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_____5.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str____8.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3D0h]
                mov     eax, [eax+8ACh]
                dec     eax
                cmp     eax, 0
                jl      loc_486D7E
                mov     [ebp+var_10], eax
                mov     eax, [ebp+var_10]
                lea     ebx, [ebp+eax*4+var_FC4]

loc_486C4A:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+215C↓j
                lea     eax, [ebp+var_104C]
                push    eax
                lea     ecx, [ebp+var_1050]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3D0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     eax, [ebp+var_1050]
                mov     ecx, 8
                mov     edx, 5
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_104C] ; System::AnsiString
                lea     edx, [ebp+var_1048]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_1048]
                mov     edx, offset _str_00.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      loc_486D62
                lea     eax, [ebp+var_1058]
                push    eax
                lea     ecx, [ebp+var_105C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3D0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     eax, [ebp+var_105C]
                mov     ecx, 8
                mov     edx, 5
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_1058] ; System::AnsiString
                lea     edx, [ebp+var_1054]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_1054]
                mov     edx, offset _str_000.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_486D62
                lea     eax, [ebp+var_1064]
                push    eax
                lea     ecx, [ebp+var_1068]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3D0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     eax, [ebp+var_1068]
                mov     ecx, 8
                mov     edx, 5
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_1064] ; System::AnsiString
                lea     edx, [ebp+var_1060]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_1060]
                mov     edx, offset _str_00000000_0.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_486D68

loc_486D62:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+2088↑j
                                        ; _TFormPerforator000000_Action1Execute+20E8↑j
                xor     eax, eax
                mov     [ebx], eax
                jmp     short loc_486D6E
; ---------------------------------------------------------------------------

loc_486D68:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+2144↑j
                mov     dword ptr [ebx], 1

loc_486D6E:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+214A↑j
                dec     [ebp+var_10]
                sub     ebx, 4
                cmp     [ebp+var_10], 0FFFFFFFFh
                jnz     loc_486C4A

loc_486D7E:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+201B↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3D0h]
                mov     eax, [eax+8ACh]
                dec     eax
                mov     [ebp+var_C], eax
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_486E26
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_486DB8:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+2208↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_486E1D
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_106C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3D0h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_106C]
                mov     ecx, 15h
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_486E1D:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+219F↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_486DB8

loc_486E26:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+218C↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_487D0C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3D4h]
                mov     eax, [eax+8ACh]
                dec     eax
                cmp     eax, 0
                jl      loc_486FA7
                mov     [ebp+var_10], eax
                mov     eax, [ebp+var_10]
                lea     ebx, [ebp+eax*4+var_FC4]

loc_486E73:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+2385↓j
                lea     eax, [ebp+var_1074]
                push    eax
                lea     ecx, [ebp+var_1078]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3D4h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     eax, [ebp+var_1078]
                mov     ecx, 8
                mov     edx, 5
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_1074] ; System::AnsiString
                lea     edx, [ebp+var_1070]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_1070]
                mov     edx, offset _str_00.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      loc_486F8B
                lea     eax, [ebp+var_1080]
                push    eax
                lea     ecx, [ebp+var_1084]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3D4h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     eax, [ebp+var_1084]
                mov     ecx, 8
                mov     edx, 5
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_1080] ; System::AnsiString
                lea     edx, [ebp+var_107C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_107C]
                mov     edx, offset _str_000.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_486F8B
                lea     eax, [ebp+var_108C]
                push    eax
                lea     ecx, [ebp+var_1090]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3D4h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     eax, [ebp+var_1090]
                mov     ecx, 8
                mov     edx, 5
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_108C] ; System::AnsiString
                lea     edx, [ebp+var_1088]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_1088]
                mov     edx, offset _str_00000000_0.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_486F91

loc_486F8B:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+22B1↑j
                                        ; _TFormPerforator000000_Action1Execute+2311↑j
                xor     eax, eax
                mov     [ebx], eax
                jmp     short loc_486F97
; ---------------------------------------------------------------------------

loc_486F91:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+236D↑j
                mov     dword ptr [ebx], 1

loc_486F97:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+2373↑j
                dec     [ebp+var_10]
                sub     ebx, 4
                cmp     [ebp+var_10], 0FFFFFFFFh
                jnz     loc_486E73

loc_486FA7:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+2244↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3D4h]
                mov     eax, [eax+8ACh]
                dec     eax
                mov     [ebp+var_C], eax
                mov     esi, [ebp+var_C]
                test    esi, esi
                jl      short loc_48704F
                inc     esi
                mov     [ebp+var_10], 0
                lea     ebx, [ebp+var_FC4]

loc_486FE1:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+2431↓j
                cmp     dword ptr [ebx], 1
                jnz     short loc_487046
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_1094]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3D4h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_1094]
                mov     ecx, 15h
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487DFC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch

loc_487046:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+23C8↑j
                inc     [ebp+var_10]
                add     ebx, 4
                dec     esi
                jnz     short loc_486FE1

loc_48704F:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+23B5↑j
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_487E08
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4871D4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str________.Text
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487184
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_487F00
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_48A4A8
                mov     eax, [eax]      ; this
                call    @Forms@TCustomForm@Close$qqrv ; Forms::TCustomForm::Close(void)
                mov     eax, ds:off_48A5A0
                mov     eax, [eax]      ; this
                xor     edx, edx
                call    @Forms@TScreen@SetCursor$qqr16Controls@TCursor ; Forms::TScreen::SetCursor(Controls::TCursor)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_487145

loc_487112:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+2527↓j
                lea     eax, [ebp+var_1094]
                mov     edx, 33h ; '3'
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_FC8]
                call    @System@@IntfClear$qqrr45System@_DelphiInterface$t17System@IInterface_ ; System::__linkproc__ IntfClear(System::DelphiInterface<System::IInterface> &)
                lea     eax, [ebp+pvarg]
                call    sub_40F944
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_48713E:                             ; DATA XREF: _TFormPerforator000000_Action1Execute+19↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_487112
; ---------------------------------------------------------------------------

loc_487145:                             ; CODE XREF: _TFormPerforator000000_Action1Execute+2521↑j
                                        ; DATA XREF: _TFormPerforator000000_Action1Execute+24F1↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `N16Click` — `TFormPerforator000000` @ `0x487f0c`

```asm
_TFormPerforator000000_N16Click proc near ; DATA XREF: CODE:00478FC0↑o
                push    1               ; nShowCmd
                push    0               ; lpDirectory
                push    0               ; lpParameters
                push    offset File     ; "help.chm"
                push    0               ; lpOperation
                mov     eax, ds:off_48A430
                mov     eax, [eax]
                mov     eax, [eax+44h]  ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hwnd
                call    ShellExecuteA
                retn
```
