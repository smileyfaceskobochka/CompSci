# `muu.exe` — ассемблер UI-обработчиков

Фрагменты полного листинга `muu.exe.asm` (см. `muu.exe.asm.gz`) для каждого обработчика. Адреса и имена — как в IDA.

## `ComboBox1Change` — `Tprovform` @ `0x4749ec`

```asm
_Tprovform_ComboBox1Change proc near    ; DATA XREF: CODE:00474947↑o
                push    ebx
                mov     ebx, eax
                mov     eax, [ebx+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 0Eh        ; switch 15 cases
                ja      def_474A06      ; jumptable 00474A06 default case
                jmp     jpt_474A06[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_474A06      dd offset loc_474A49    ; DATA XREF: _Tprovform_ComboBox1Change+1A↑r
                dd offset loc_474ABF    ; jump table for switch statement
                dd offset loc_474B0B
                dd offset loc_474B71
                dd offset loc_474BE7
                dd offset loc_474C4D
                dd offset loc_474CB3
                dd offset loc_474D19
                dd offset loc_474D8F
                dd offset loc_474E05
                dd offset loc_474E7B
                dd offset loc_474EF1
                dd offset loc_474F57
                dd offset loc_474FBD
                dd offset loc_475033
; ---------------------------------------------------------------------------

loc_474A49:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str________________.Text ; jumptable 00474A06 case 0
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

loc_474ABF:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str____________Y___.Text ; jumptable 00474A06 case 1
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

loc_474B0B:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________0.Text ; jumptable 00474A06 case 2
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

loc_474B71:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________1.Text ; jumptable 00474A06 case 3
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

loc_474BE7:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________2.Text ; jumptable 00474A06 case 4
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

loc_474C4D:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________3.Text ; jumptable 00474A06 case 5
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

loc_474CB3:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________4.Text ; jumptable 00474A06 case 6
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

loc_474D19:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________5.Text ; jumptable 00474A06 case 7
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

loc_474D8F:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________6.Text ; jumptable 00474A06 case 8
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

loc_474E05:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________7.Text ; jumptable 00474A06 case 9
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

loc_474E7B:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________8.Text ; jumptable 00474A06 case 10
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

loc_474EF1:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________9.Text ; jumptable 00474A06 case 11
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

loc_474F57:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________10.Text ; jumptable 00474A06 case 12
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

loc_474FBD:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________11.Text ; jumptable 00474A06 case 13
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

loc_475033:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_474A06↑o
                mov     edx, offset _str_________________12.Text ; jumptable 00474A06 case 14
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

def_474A06:                             ; CODE XREF: _Tprovform_ComboBox1Change+14↑j
                pop     ebx             ; jumptable 00474A06 default case
                retn
```

## `Button1Click` — `Tprovform` @ `0x475844`

```asm
_Tprovform_Button1Click proc near       ; DATA XREF: CODE:0047495D↑o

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

loc_47584C:                             ; CODE XREF: _Tprovform_Button1Click+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_47584C
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     esi, eax
                xor     eax, eax
                push    ebp
                push    offset loc_475DAA
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                cmp     ds:dword_483C60, 2
                jnz     short loc_4758A3
                lea     edx, [ebp+var_8]
                mov     eax, [esi+304h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                lea     edx, [ebp+var_C]
                mov     eax, [esi+308h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8]
                call    sub_46E20C
                mov     [ebp+var_4], eax
                mov     eax, [ebp+var_C]
                call    sub_46E20C
                mov     ebx, eax
                jmp     short loc_4758F4
; ---------------------------------------------------------------------------

loc_4758A3:                             ; CODE XREF: _Tprovform_Button1Click+2A↑j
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
                call    sub_46E350
                lea     ecx, [ebp+var_C]
                mov     edx, 8
                mov     eax, ebx
                call    sub_46E350

loc_4758F4:                             ; CODE XREF: _Tprovform_Button1Click+5D↑j
                mov     eax, [esi+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 0Eh        ; switch 15 cases
                ja      def_47590B      ; jumptable 0047590B default case
                jmp     jpt_47590B[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_47590B      dd offset loc_47594E    ; DATA XREF: _Tprovform_Button1Click+C7↑r
                dd offset loc_47596A    ; jump table for switch statement
                dd offset loc_475992
                dd offset loc_4759DF
                dd offset loc_4759F9
                dd offset loc_475A47
                dd offset loc_475ACB
                dd offset loc_475B19
                dd offset loc_475B6E
                dd offset loc_475B88
                dd offset loc_475BE9
                dd offset loc_475C40
                dd offset loc_475C90
                dd offset loc_475CDB
                dd offset loc_475D2F
; ---------------------------------------------------------------------------

loc_47594E:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                mov     eax, [ebp+var_4] ; jumptable 0047590B case 0
                cdq
                idiv    ebx
                mov     edi, edx
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46E350
                jmp     def_47590B      ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_47596A:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                xor     edi, edi        ; jumptable 0047590B case 1
                mov     eax, [ebp+var_4]
                test    eax, eax
                jle     short loc_47597E
                mov     ebx, 1

loc_475978:                             ; CODE XREF: _Tprovform_Button1Click+138↓j
                add     edi, ebx
                inc     ebx
                dec     eax
                jnz     short loc_475978

loc_47597E:                             ; CODE XREF: _Tprovform_Button1Click+12D↑j
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46E350
                jmp     def_47590B      ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_475992:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                xor     ebx, ebx        ; jumptable 0047590B case 2

loc_475994:                             ; CODE XREF: _Tprovform_Button1Click+17B↓j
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
                jz      short loc_4759C1
                inc     ebx
                cmp     ebx, 8
                jnz     short loc_475994

loc_4759C1:                             ; CODE XREF: _Tprovform_Button1Click+175↑j
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, ebx
                call    sub_46E350
                mov     eax, [ebp+var_10]
                call    sub_46E20C
                mov     edi, eax
                jmp     def_47590B      ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_4759DF:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                mov     edi, [ebp+var_4] ; jumptable 0047590B case 3
                imul    edi, ebx
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46E350
                jmp     def_47590B      ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_4759F9:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                xor     edi, edi        ; jumptable 0047590B case 4
                mov     ebx, 1

loc_475A00:                             ; CODE XREF: _Tprovform_Button1Click+1E3↓j
                lea     eax, [ebp+var_24]
                push    eax
                mov     ecx, 2
                mov     edx, ebx
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_24]
                mov     edx, offset _str_01.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_475A23
                inc     edi

loc_475A23:                             ; CODE XREF: _Tprovform_Button1Click+1DC↑j
                inc     ebx
                cmp     ebx, 9
                jnz     short loc_475A00
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46E350
                mov     eax, [ebp+var_10]
                call    sub_46E20C
                mov     edi, eax
                jmp     def_47590B      ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_475A47:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                lea     eax, [ebp+var_2C] ; jumptable 0047590B case 5
                push    eax
                mov     ecx, 4
                mov     edx, 5
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_2C]
                call    sub_46E20C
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
                call    sub_46E20C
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
                call    sub_46E350
                mov     eax, [ebp+var_10]
                call    sub_46E20C
                mov     edi, eax
                jmp     def_47590B      ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_475ACB:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                xor     edi, edi        ; jumptable 0047590B case 6
                mov     ebx, 1

loc_475AD2:                             ; CODE XREF: _Tprovform_Button1Click+2B5↓j
                lea     eax, [ebp+var_38]
                push    eax
                mov     ecx, 1
                mov     edx, ebx
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_38]
                mov     edx, offset _str_1_3.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_475AF5
                inc     edi

loc_475AF5:                             ; CODE XREF: _Tprovform_Button1Click+2AE↑j
                inc     ebx
                cmp     ebx, 9
                jnz     short loc_475AD2
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46E350
                mov     eax, [ebp+var_10]
                call    sub_46E20C
                mov     edi, eax
                jmp     def_47590B      ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_475B19:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                lea     eax, [ebp+var_14] ; jumptable 0047590B case 7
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
                call    sub_46E20C
                mov     edi, eax
                jmp     def_47590B      ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_475B6E:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                mov     edi, [ebp+var_4] ; jumptable 0047590B case 8
                imul    edi, ebx
                lea     ecx, [ebp+var_10]
                mov     edx, 10h
                mov     eax, edi
                call    sub_46E350
                jmp     def_47590B      ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_475B88:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                xor     edi, edi        ; jumptable 0047590B case 9
                mov     ebx, 1

loc_475B8F:                             ; CODE XREF: _Tprovform_Button1Click+385↓j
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
                jnz     short loc_475BC5
                inc     edi

loc_475BC5:                             ; CODE XREF: _Tprovform_Button1Click+37E↑j
                inc     ebx
                cmp     ebx, 9
                jnz     short loc_475B8F
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46E350
                mov     eax, [ebp+var_10]
                call    sub_46E20C
                mov     edi, eax
                jmp     def_47590B      ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_475BE9:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                lea     eax, [ebp+var_14] ; jumptable 0047590B case 10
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
                call    sub_46E20C
                mov     edi, eax
                jmp     def_47590B      ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_475C40:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                mov     ebx, 7          ; jumptable 0047590B case 11

loc_475C45:                             ; CODE XREF: _Tprovform_Button1Click+42C↓j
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
                jz      short loc_475C72
                dec     ebx
                cmp     ebx, 0FFFFFFFFh
                jnz     short loc_475C45

loc_475C72:                             ; CODE XREF: _Tprovform_Button1Click+426↑j
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, ebx
                call    sub_46E350
                mov     eax, [ebp+var_10]
                call    sub_46E20C
                mov     edi, eax
                jmp     def_47590B      ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_475C90:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                xor     edi, edi        ; jumptable 0047590B case 12
                mov     ebx, 1

loc_475C97:                             ; CODE XREF: _Tprovform_Button1Click+47A↓j
                lea     eax, [ebp+var_58]
                push    eax
                mov     ecx, 2
                mov     edx, ebx
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_58]
                mov     edx, offset _str_11.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_475CBA
                inc     edi

loc_475CBA:                             ; CODE XREF: _Tprovform_Button1Click+473↑j
                inc     ebx
                cmp     ebx, 9
                jnz     short loc_475C97
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46E350
                mov     eax, [ebp+var_10]
                call    sub_46E20C
                mov     edi, eax
                jmp     short def_47590B ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_475CDB:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                lea     eax, [ebp+var_14] ; jumptable 0047590B case 13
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
                call    sub_46E20C
                mov     edi, eax
                jmp     short def_47590B ; jumptable 0047590B default case
; ---------------------------------------------------------------------------

loc_475D2F:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47590B↑o
                mov     edi, [ebp+var_4] ; jumptable 0047590B case 14
                imul    edi, ebx
                lea     ecx, [ebp+var_10]
                mov     edx, 10h
                mov     eax, edi
                call    sub_46E350

def_47590B:                             ; CODE XREF: _Tprovform_Button1Click+C1↑j
                                        ; _Tprovform_Button1Click+121↑j ...
                cmp     ds:dword_483C60, 2 ; jumptable 0047590B default case
                jnz     short loc_475D5D
                mov     edx, [ebp+var_10] ; System::AnsiString
                mov     eax, [esi+314h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     short loc_475D75
; ---------------------------------------------------------------------------

loc_475D5D:                             ; CODE XREF: _Tprovform_Button1Click+507↑j
                lea     edx, [ebp+var_64]
                mov     eax, edi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_64] ; System::AnsiString
                mov     eax, [esi+314h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_475D75:                             ; CODE XREF: _Tprovform_Button1Click+517↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_475DB1

loc_475D82:                             ; CODE XREF: _Tprovform_Button1Click+56B↓j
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

loc_475DAA:                             ; DATA XREF: _Tprovform_Button1Click+18↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_475D82
; ---------------------------------------------------------------------------

loc_475DB1:                             ; CODE XREF: _Tprovform_Button1Click+565↑j
                                        ; DATA XREF: _Tprovform_Button1Click+539↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `Button2Click` — `Tprovform` @ `0x475dfc`

```asm
_Tprovform_Button2Click proc near       ; DATA XREF: CODE:00474970↑o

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

loc_475E04:                             ; CODE XREF: _Tprovform_Button2Click+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_475E04
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], eax
                xor     eax, eax
                push    ebp
                push    offset loc_47602C
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                xor     eax, eax
                push    ebp
                push    offset loc_475F7B
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                cmp     ds:dword_483C60, 2
                jnz     loc_475ED1
                mov     ds:dword_483C60, 0Ah
                lea     edx, [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+308h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C]
                call    sub_46E20C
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
                call    sub_46E20C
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
                call    sub_46E20C
                lea     edx, [ebp+var_18]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_18] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     loc_475F71
; ---------------------------------------------------------------------------

loc_475ED1:                             ; CODE XREF: _Tprovform_Button2Click+39↑j
                mov     ds:dword_483C60, 2
                lea     edx, [ebp+var_24]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+308h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_24] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                lea     ecx, [ebp+var_20]
                mov     edx, 8
                call    sub_46E350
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
                call    sub_46E350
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
                call    sub_46E350
                mov     edx, [ebp+var_30] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_475F71:                             ; CODE XREF: _Tprovform_Button2Click+D0↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                jmp     short loc_475FBE
; ---------------------------------------------------------------------------

loc_475F7B:                             ; DATA XREF: _Tprovform_Button2Click+27↑o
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

loc_475FBE:                             ; CODE XREF: _Tprovform_Button2Click+17D↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_476033

loc_475FCB:                             ; CODE XREF: _Tprovform_Button2Click+235↓j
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

loc_47602C:                             ; DATA XREF: _Tprovform_Button2Click+19↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_475FCB
; ---------------------------------------------------------------------------

loc_476033:                             ; CODE XREF: _Tprovform_Button2Click+22F↑j
                                        ; DATA XREF: _Tprovform_Button2Click+1CA↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `FormCreate` — `Tprovform` @ `0x476058`

```asm
_Tprovform_FormCreate proc near         ; DATA XREF: CODE:00474983↑o
                mov     ds:dword_483C60, 0Ah
                retn
```

## `SpeedButton1Click` — `Tprovform` @ `0x476064`

```asm
_Tprovform_SpeedButton1Click proc near  ; DATA XREF: CODE:00474994↑o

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

loc_47606C:                             ; CODE XREF: _Tprovform_SpeedButton1Click+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_47606C
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], eax
                xor     eax, eax
                push    ebp
                push    offset loc_4762C9
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 8
                jz      short loc_4760B4
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 0Eh
                jnz     short loc_4760BB

loc_4760B4:                             ; CODE XREF: _Tprovform_SpeedButton1Click+38↑j
                mov     ebx, 10h
                jmp     short loc_4760C0
; ---------------------------------------------------------------------------

loc_4760BB:                             ; CODE XREF: _Tprovform_SpeedButton1Click+4E↑j
                mov     ebx, 8

loc_4760C0:                             ; CODE XREF: _Tprovform_SpeedButton1Click+55↑j
                xor     eax, eax
                push    ebp
                push    offset loc_476218
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                cmp     ds:dword_483C60, 2
                jnz     loc_476171
                mov     ds:dword_483C60, 0Ah
                lea     edx, [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+308h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C]
                call    sub_46E20C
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
                call    sub_46E20C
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
                call    sub_46E20C
                lea     edx, [ebp+var_18]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_18] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     loc_47620E
; ---------------------------------------------------------------------------

loc_476171:                             ; CODE XREF: _Tprovform_SpeedButton1Click+71↑j
                mov     ds:dword_483C60, 2
                lea     edx, [ebp+var_24]
                mov     eax, [ebp+var_4]
                mov     esi, [eax+308h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_24] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                lea     ecx, [ebp+var_20]
                mov     edx, 8
                call    sub_46E350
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
                call    sub_46E350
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
                call    sub_46E350
                mov     edx, [ebp+var_30] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_47620E:                             ; CODE XREF: _Tprovform_SpeedButton1Click+108↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                jmp     short loc_47625B
; ---------------------------------------------------------------------------

loc_476218:                             ; DATA XREF: _Tprovform_SpeedButton1Click+5F↑o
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

loc_47625B:                             ; CODE XREF: _Tprovform_SpeedButton1Click+1B2↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_4762D0

loc_476268:                             ; CODE XREF: _Tprovform_SpeedButton1Click+26A↓j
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

loc_4762C9:                             ; DATA XREF: _Tprovform_SpeedButton1Click+19↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_476268
; ---------------------------------------------------------------------------

loc_4762D0:                             ; CODE XREF: _Tprovform_SpeedButton1Click+264↑j
                                        ; DATA XREF: _Tprovform_SpeedButton1Click+1FF↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `FormCreate` — `TVopros` @ `0x476720`

```asm
_TVopros_FormCreate proc near           ; DATA XREF: CODE:00476693↑o
                push    ebx
                push    esi
                push    edi
                push    ebp
                mov     edi, eax
                mov     ebx, offset dword_483C74
                mov     esi, offset dword_483DB8
                mov     ebp, offset dword_483DB4
                mov     dword ptr [ebp+0], 2
                mov     dword ptr [esi], 1

loc_476742:                             ; CODE XREF: _TVopros_FormCreate+3F↓j
                mov     eax, [ebp+0]
                lea     eax, [eax+eax*4]
                lea     eax, dword_483D14[eax*8]
                mov     edx, [esi]
                lea     eax, [eax+edx*4-2Ch]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                inc     dword ptr [esi]
                cmp     dword ptr [esi], 0Ah
                jnz     short loc_476742
                mov     eax, ebx
                mov     edx, offset _str_1______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+4]
                mov     edx, offset _str_2______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+8]
                mov     edx, offset _str_3______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+0Ch]
                mov     edx, offset _str_4______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+10h]
                mov     edx, offset _str_5______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+14h]
                mov     edx, offset _str_6______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+18h]
                mov     edx, offset _str_7______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+1Ch]
                mov     edx, offset _str_8______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+20h]
                mov     edx, offset _str_9______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+28h]
                mov     edx, offset _str_1_______________0.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+2Ch]
                mov     edx, offset _str_2_______________0.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+30h]
                mov     edx, offset _str_3_______________0.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+34h]
                mov     edx, offset _str_4_______________0.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+38h]
                mov     edx, offset _str_5_______________0.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+3Ch]
                mov     edx, offset _str_6_______________0.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+40h]
                mov     edx, offset _str_7_______________0.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+44h]
                mov     edx, offset _str_8_______________0.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+48h]
                mov     edx, offset _str_9_______________0.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+78h]
                mov     edx, offset _str_1_______________1.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+7Ch]
                mov     edx, offset _str_2_______________1.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+80h]
                mov     edx, offset _str_3_______________1.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+84h]
                mov     edx, offset _str_4_______________1.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                lea     eax, [ebx+88h]
                mov     edx, offset _str_5_______________1.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                mov     dword ptr [esi], 1
                mov     eax, [edi+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0E0h]
                mov     eax, [edi+2FCh]
                mov     edx, [eax]
                call    dword ptr [edx+0E0h]
                mov     eax, [ebp+0]
                lea     eax, [eax+eax*4]
                lea     eax, [ebx+eax*8]
                mov     edx, [esi]
                mov     edx, [eax+edx*4-2Ch]
                mov     eax, [edi+2FCh]
                mov     eax, [eax+220h]
                mov     ecx, [eax]
                call    dword ptr [ecx+2Ch]
                pop     ebp
                pop     edi
                pop     esi
                pop     ebx
                retn
```

## `Button1Click` — `TVopros` @ `0x4770f8`

```asm
_TVopros_Button1Click proc near         ; DATA XREF: CODE:004766A4↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                push    esi
                mov     ebx, eax
                mov     esi, offset dword_483DB4
                xor     eax, eax
                push    ebp
                push    offset loc_47725D
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebx+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]
                lea     edx, [ebp+var_4]
                mov     eax, [ebx+2F8h]
                mov     eax, [eax+220h]
                mov     ecx, [eax]
                call    dword ptr [ecx+1Ch]
                mov     edx, [ebp+var_4]
                mov     eax, [esi]
                lea     eax, [eax+eax*4]
                lea     eax, dword_483D14[eax*8]
                mov     ecx, ds:dword_483DB8
                lea     eax, [eax+ecx*4-2Ch]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                mov     dl, 1           ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                cmp     dword ptr [esi], 1
                jz      short loc_47716B
                cmp     dword ptr [esi], 2
                jnz     short loc_47717C

loc_47716B:                             ; CODE XREF: _TVopros_Button1Click+6C↑j
                cmp     ds:dword_483DB8, 9
                jz      short loc_47718B
                inc     ds:dword_483DB8
                jmp     short loc_47718B
; ---------------------------------------------------------------------------

loc_47717C:                             ; CODE XREF: _TVopros_Button1Click+71↑j
                cmp     ds:dword_483DB8, 5
                jz      short loc_47718B
                inc     ds:dword_483DB8

loc_47718B:                             ; CODE XREF: _TVopros_Button1Click+7A↑j
                                        ; _TVopros_Button1Click+82↑j ...
                cmp     dword ptr [esi], 1
                jz      short loc_477195
                cmp     dword ptr [esi], 2
                jnz     short loc_4771BA

loc_477195:                             ; CODE XREF: _TVopros_Button1Click+96↑j
                cmp     ds:dword_483DB8, 9
                jnz     short loc_4771DD
                xor     edx, edx        ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                jmp     short loc_4771DD
; ---------------------------------------------------------------------------

loc_4771BA:                             ; CODE XREF: _TVopros_Button1Click+9B↑j
                cmp     ds:dword_483DB8, 5
                jnz     short loc_4771DD
                xor     edx, edx        ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)

loc_4771DD:                             ; CODE XREF: _TVopros_Button1Click+A4↑j
                                        ; _TVopros_Button1Click+C0↑j ...
                mov     eax, [ebx+2FCh]
                mov     edx, [eax]
                call    dword ptr [edx+0E0h]
                mov     eax, [esi]
                lea     eax, [eax+eax*4]
                lea     eax, dword_483C74[eax*8]
                mov     edx, ds:dword_483DB8
                mov     edx, [eax+edx*4-2Ch]
                mov     eax, [ebx+2FCh]
                mov     eax, [eax+220h]
                mov     ecx, [eax]
                call    dword ptr [ecx+2Ch]
                mov     eax, [ebx+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0E0h]
                mov     eax, [esi]
                lea     eax, [eax+eax*4]
                lea     eax, dword_483D14[eax*8]
                mov     edx, ds:dword_483DB8
                mov     edx, [eax+edx*4-2Ch]
                mov     eax, [ebx+2F8h]
                mov     eax, [eax+220h]
                mov     ecx, [eax]
                call    dword ptr [ecx+2Ch]
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_477264

loc_477254:                             ; CODE XREF: _TVopros_Button1Click+16A↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47725D:                             ; DATA XREF: _TVopros_Button1Click+11↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_477254
; ---------------------------------------------------------------------------

loc_477264:                             ; CODE XREF: _TVopros_Button1Click+164↑j
                                        ; DATA XREF: _TVopros_Button1Click+157↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `Button2Click` — `TVopros` @ `0x47726c`

```asm
_TVopros_Button2Click proc near         ; DATA XREF: CODE:004766B7↑o
                push    ebx
                mov     ebx, eax
                mov     eax, [ebx+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                cmp     ds:dword_483DB8, 1
                jle     short loc_4772A6
                dec     ds:dword_483DB8

loc_4772A6:                             ; CODE XREF: _TVopros_Button2Click+32↑j
                cmp     ds:dword_483DB8, 1
                jnz     short loc_4772BC
                xor     edx, edx        ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)

loc_4772BC:                             ; CODE XREF: _TVopros_Button2Click+41↑j
                mov     eax, [ebx+2FCh]
                mov     edx, [eax]
                call    dword ptr [edx+0E0h]
                mov     eax, ds:dword_483DB4
                lea     eax, [eax+eax*4]
                lea     eax, dword_483C74[eax*8]
                mov     edx, ds:dword_483DB8
                mov     edx, [eax+edx*4-2Ch]
                mov     eax, [ebx+2FCh]
                mov     eax, [eax+220h]
                mov     ecx, [eax]
                call    dword ptr [ecx+2Ch]
                mov     eax, [ebx+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0E0h]
                mov     eax, ds:dword_483DB4
                lea     eax, [eax+eax*4]
                lea     eax, dword_483D14[eax*8]
                mov     edx, ds:dword_483DB8
                mov     edx, [eax+edx*4-2Ch]
                mov     eax, [ebx+2F8h]
                mov     eax, [eax+220h]
                mov     ecx, [eax]
                call    dword ptr [ecx+2Ch]
                pop     ebx
                retn
```

## `Button3Click` — `TVopros` @ `0x477330`

```asm
_TVopros_Button3Click proc near         ; DATA XREF: CODE:004766CA↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47739B
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_4]
                mov     eax, [ebx+2F8h]
                mov     eax, [eax+220h]
                mov     ecx, [eax]
                call    dword ptr [ecx+1Ch]
                mov     edx, [ebp+var_4]
                mov     eax, ds:dword_483DB4
                lea     eax, [eax+eax*4]
                lea     eax, dword_483D14[eax*8]
                mov     ecx, ds:dword_483DB8
                lea     eax, [eax+ecx*4-2Ch]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                mov     eax, ds:dword_483C70 ; this
                call    @Forms@TCustomForm@Close$qqrv ; Forms::TCustomForm::Close(void)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_4773A2

loc_477392:                             ; CODE XREF: _TVopros_Button3Click+70↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47739B:                             ; DATA XREF: _TVopros_Button3Click+B↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_477392
; ---------------------------------------------------------------------------

loc_4773A2:                             ; CODE XREF: _TVopros_Button3Click+6A↑j
                                        ; DATA XREF: _TVopros_Button3Click+5D↑o
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `FormShow` — `TVopros` @ `0x4773a8`

```asm
_TVopros_FormShow proc near             ; DATA XREF: CODE:004766DD↑o
                mov     eax, [eax+2F8h]

unknown_libname_1118:                   ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]
                retn
```

## `FormCreate` — `TFormPerforator000002` @ `0x478368`

```asm
_TFormPerforator000002_FormCreate proc near ; DATA XREF: CODE:00477C81↑o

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
                mov     ecx, 0Ah

loc_478370:                             ; CODE XREF: _TFormPerforator000002_FormCreate+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_478370
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], edx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_478BC6
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___21.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___22.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___23.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___24.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___25.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___27.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___28.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___28.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___29.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___30.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___31.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___32.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___31.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___33.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___34.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___31.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___35.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___36.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___21.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+574h] ; int
                mov     edx, offset _str___36.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     eax, [ebx+574h]
                call    unknown_libname_83 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     edi, eax
                test    edi, edi
                jle     short loc_478574
                mov     esi, 1

loc_478554:                             ; CODE XREF: _TFormPerforator000002_FormCreate+20A↓j
                lea     eax, [ebx+574h]
                call    j_unknown_libname_84_0
                mov     edx, [ebx+574h]
                mov     dl, [edx+esi-1]
                add     dl, 41h ; 'A'
                mov     [eax+esi-1], dl
                inc     esi
                dec     edi
                jnz     short loc_478554

loc_478574:                             ; CODE XREF: _TFormPerforator000002_FormCreate+1E5↑j
                lea     eax, [ebx+4ECh]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     edx, [ebp+var_8]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_8]
                lea     eax, [ebx+4F0h]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                mov     byte ptr [ebx+4F5h], 1
                lea     edx, [ebp+var_C]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                lea     eax, [ebp+var_C] ; int
                mov     edx, offset _str_____________.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     eax, eax
                mov     [ebx+564h], eax
                lea     eax, [ebx+568h]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebx+56Ch]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                mov     eax, ds:dword_483DC0
                push    eax             ; char
                push    1               ; Controls::TWinControl *
                mov     ecx, 40h ; '@'  ; int
                mov     edx, offset _str_NN____7777_____.Text ; int
                mov     eax, [ebx+2F8h] ; this
                call    sub_46EB3C
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                sub     eax, 186h
                push    eax
                push    3               ; nIndex
                call    GetSystemMetrics
                add     eax, 14h
                pop     edx
                call    sub_46E204
                mov     edx, eax        ; int
                mov     cl, 3
                mov     eax, [ebx+2F8h] ; this
                call    sub_46EA3C
                push    offset sub_46E3E0 ; int
                mov     cx, 2           ; int
                mov     dx, 1           ; int
                mov     eax, [ebx+2F8h] ; this
                call    sub_4721C4
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+4ACh] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+4ACh]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+494h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+494h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+370h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, off_43BDBC
                mov     [ebx+4F8h], eax
                mov     esi, 1

loc_478693:                             ; CODE XREF: _TFormPerforator000002_FormCreate+45F↓j
                mov     ecx, [ebx+3E8h]
                mov     dl, 1
                mov     eax, [ebx+4F8h]
                call    dword ptr [eax+2Ch]
                mov     edi, eax
                mov     [ebx+esi*4+508h], edi
                mov     edx, [ebx+3E8h]
                mov     eax, edi
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 3          ; int
                mov     eax, [ebx+esi*4+508h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, esi
                shl     edx, 4
                sub     edx, 0Eh        ; int
                mov     eax, [ebx+esi*4+508h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                lea     edx, [ebp+var_14]
                mov     eax, esi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_14] ; void *
                lea     eax, [ebp+var_10] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_10]
                mov     eax, [ebx+esi*4+508h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+esi*4+508h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     dl, 1           ; bool
                mov     eax, [ebx+esi*4+508h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     ecx, [ebx+428h]
                mov     dl, 1
                mov     eax, [ebx+4F8h]
                call    dword ptr [eax+2Ch]
                mov     edi, eax
                mov     [ebx+esi*4+51Ch], edi
                mov     edx, [ebx+428h]
                mov     eax, edi
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 3          ; int
                mov     eax, [ebx+esi*4+51Ch] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, esi
                shl     edx, 4
                sub     edx, 0Eh        ; int
                mov     eax, [ebx+esi*4+51Ch] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                lea     edx, [ebp+var_1C]
                mov     eax, esi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_1C] ; void *
                lea     eax, [ebp+var_18] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_18]
                mov     eax, [ebx+esi*4+51Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+esi*4+51Ch]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     dl, 1           ; bool
                mov     eax, [ebx+esi*4+51Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                inc     esi
                cmp     esi, 6
                jnz     loc_478693
                xor     esi, esi

loc_4787CF:                             ; CODE XREF: _TFormPerforator000002_FormCreate+647↓j
                mov     ecx, [ebx+370h]
                mov     dl, 1
                mov     eax, [ebx+4F8h]
                call    dword ptr [eax+2Ch]
                mov     edi, eax
                mov     [ebx+esi*4+534h], edi
                mov     edx, [ebx+370h]
                mov     eax, edi
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 28h ; '('  ; int
                mov     eax, [ebx+esi*4+534h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, 25h ; '%'  ; int
                mov     eax, [ebx+esi*4+534h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     edx, 0Dh        ; int
                mov     eax, [ebx+esi*4+534h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                mov     edx, esi
                shl     edx, 4
                add     edx, 0C8h       ; int
                mov     eax, [ebx+esi*4+534h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1
                mov     eax, [ebx+esi*4+534h]
                call    @Stdctrls@TCustomLabel@SetAlignment$qqr18Classes@TAlignment ; Stdctrls::TCustomLabel::SetAlignment(Classes::TAlignment)
                xor     edx, edx
                mov     eax, [ebx+esi*4+534h]
                mov     ecx, [eax]
                call    dword ptr [ecx+5Ch]
                lea     edx, [ebp+var_20]
                mov     eax, esi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                lea     eax, [ebp+var_20] ; int
                mov     edx, offset _str___0.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_20] ; System::AnsiString
                mov     eax, [ebx+esi*4+534h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_28]
                lea     eax, [esi+3E8h] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_28] ; void *
                lea     eax, [ebp+var_24] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_24]
                mov     eax, [ebx+esi*4+534h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+esi*4+534h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     ecx, [ebx+370h]
                mov     dl, 1
                mov     eax, [ebx+4F8h]
                call    dword ptr [eax+2Ch]
                mov     edi, eax
                mov     [ebx+esi*4+54Ch], edi
                mov     edx, [ebx+370h]
                mov     eax, edi
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 168h       ; int
                mov     eax, [ebx+esi*4+54Ch] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, 25h ; '%'  ; int
                mov     eax, [ebx+esi*4+54Ch] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     edx, 0Dh        ; int
                mov     eax, [ebx+esi*4+54Ch] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                mov     edx, esi
                shl     edx, 4
                add     edx, 0C8h       ; int
                mov     eax, [ebx+esi*4+54Ch] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1
                mov     eax, [ebx+esi*4+54Ch]
                call    @Stdctrls@TCustomLabel@SetAlignment$qqr18Classes@TAlignment ; Stdctrls::TCustomLabel::SetAlignment(Classes::TAlignment)
                xor     edx, edx
                mov     eax, [ebx+esi*4+54Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+5Ch]
                lea     edx, [ebp+var_2C]
                mov     eax, esi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                lea     eax, [ebp+var_2C] ; int
                mov     edx, offset _str___0.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_2C] ; System::AnsiString
                mov     eax, [ebx+esi*4+54Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_34]
                lea     eax, [esi+44Ch] ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_34] ; void *
                lea     eax, [ebp+var_30] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_30]
                mov     eax, [ebx+esi*4+54Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+esi*4+54Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                inc     esi
                cmp     esi, 6
                jnz     loc_4787CF
                lea     edx, [ebp+var_38]
                mov     eax, [ebx+2F8h]
                mov     eax, [eax+68h]  ; this
                call    @Graphics@TFont@GetName$qqrv ; Graphics::TFont::GetName(void)
                mov     eax, [ebp+var_38]
                mov     edx, offset _str_Fixedsys_0.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_4789F9
                mov     eax, ds:dword_483DC0
                mov     eax, [eax+68h]  ; this
                mov     edx, offset _str_Arial_Cyr.Text ; System::AnsiString
                call    @Graphics@TFont@SetName$qqrx17System@AnsiString ; Graphics::TFont::SetName(System::AnsiString)
                mov     eax, ds:dword_483DC0
                mov     eax, [eax+68h]  ; this
                mov     edx, 0FFFFFFF5h ; int
                call    @Graphics@TFont@SetHeight$qqri ; Graphics::TFont::SetHeight(int)

loc_4789F9:                             ; CODE XREF: _TFormPerforator000002_FormCreate+66B↑j
                mov     edx, [ebp+var_4]
                mov     eax, ebx
                call    _TFormPerforator000002_MenuResetClick
                mov     eax, [ebx+35Ch]
                mov     eax, [eax+208h] ; this
                mov     edx, 1          ; int
                call    sub_4386CC
                mov     edx, offset _str_________________13.Text
                call    unknown_libname_617 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+35Ch]
                mov     eax, [eax+208h] ; this
                mov     edx, 2          ; int
                call    sub_4386CC
                mov     edx, offset _str__________2.Text
                call    unknown_libname_617 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, ds:off_482434
                mov     eax, [eax]
                mov     [eax+0FCh], ebx
                mov     dword ptr [eax+0F8h], offset _TFormPerforator000002_ShowHint
                mov     eax, ds:off_482434
                mov     eax, [eax]
                mov     [eax+134h], ebx
                mov     dword ptr [eax+130h], offset _TFormPerforator000002_DoShowHint
                call    @System@ParamCount$qqrv ; System::ParamCount(void)
                test    eax, eax
                jle     loc_478B89
                lea     edx, [ebp+var_3C]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                mov     eax, [ebp+var_3C] ; System::AnsiString
                call    @Sysutils@FileExists$qqrx17System@AnsiString ; Sysutils::FileExists(System::AnsiString)
                test    al, al
                jz      loc_478B3E
                lea     edx, [ebp+var_40]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                mov     edx, [ebp+var_40]
                mov     eax, ebx
                call    _TFormPerforator000002_LoadAll
                test    al, al
                jz      short loc_478AF3
                lea     edx, [ebx+4ECh]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                push    dword ptr [ebx+4F0h]
                push    offset _str____.Text
                push    dword ptr [ebx+4ECh]
                lea     eax, [ebp+var_44]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_44] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     loc_478B82
; ---------------------------------------------------------------------------

loc_478AF3:                             ; CODE XREF: _TFormPerforator000002_FormCreate+74C↑j
                push    10h             ; uType
                push    offset _str_________________14.Text
                lea     edx, [ebp+var_4C]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                push    [ebp+var_4C]
                push    offset _str_________________15.Text
                push    offset _str_________________16.Text
                lea     eax, [ebp+var_48]
                mov     edx, 4
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_48]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_478DDC ; lpCaption
                mov     eax, ds:off_482434
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_478B82
; ---------------------------------------------------------------------------

loc_478B3E:                             ; CODE XREF: _TFormPerforator000002_FormCreate+72D↑j
                push    10h             ; uType
                push    offset dword_478DEC
                lea     edx, [ebp+var_54]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                push    [ebp+var_54]
                push    offset dword_478E0C
                lea     eax, [ebp+var_50]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_50]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_478DDC ; lpCaption
                mov     eax, ds:off_482434
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)

loc_478B82:                             ; CODE XREF: _TFormPerforator000002_FormCreate+786↑j
                                        ; _TFormPerforator000002_FormCreate+7D4↑j
                mov     eax, ebx
                call    sub_479934

loc_478B89:                             ; CODE XREF: _TFormPerforator000002_FormCreate+710↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_478BCD

loc_478B96:                             ; CODE XREF: _TFormPerforator000002_FormCreate+863↓j
                lea     eax, [ebp+var_54]
                mov     edx, 7
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_38]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_34]
                mov     edx, 0Ah
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_C]

; __fastcall Dbxmetadatareader::TDBXDataTypeDescription::IsBestMatch(void)
@Dbxmetadatareader@TDBXDataTypeDescription@IsBestMatch$qqrv:
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_478BC6:                             ; DATA XREF: _TFormPerforator000002_FormCreate+1B↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_478B96
; ---------------------------------------------------------------------------

loc_478BCD:                             ; CODE XREF: _TFormPerforator000002_FormCreate+85D↑j
                                        ; DATA XREF: _TFormPerforator000002_FormCreate+829↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `ShowHint` — `TFormPerforator000002` @ `0x478e10`

```asm
_TFormPerforator000002_ShowHint proc near ; DATA XREF: CODE:00477C92↑o
                                        ; _TFormPerforator000002_FormCreate+6E8↑o
                push    ebx
                mov     ebx, eax
                mov     eax, [ebx+35Ch]
                mov     eax, [eax+208h] ; this
                xor     edx, edx        ; int
                call    sub_4386CC
                mov     edx, ds:off_482434
                mov     edx, [edx]
                mov     edx, [edx+54h]
                call    unknown_libname_617 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     ebx
                retn
```

## `DoShowHint` — `TFormPerforator000002` @ `0x478e38`

```asm
_TFormPerforator000002_DoShowHint proc near ; DATA XREF: CODE:00477CA1↑o
                                        ; _TFormPerforator000002_FormCreate+6FF↑o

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
                push    offset loc_478F55
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebp+arg_0]
                mov     eax, [eax]
                mov     esi, [ebx+368h]
                cmp     eax, esi
                jnz     loc_478F3F
                mov     eax, [ebx+500h]
                mov     edx, offset _str__RLD.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_478E89
                lea     eax, [esi+80h]
                mov     edx, offset _str_1______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_478F00
; ---------------------------------------------------------------------------

loc_478E89:                             ; CODE XREF: _TFormPerforator000002_DoShowHint+3D↑j
                mov     eax, [ebx+500h]
                mov     edx, offset _str__CCE.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_478EAD
                lea     eax, [esi+80h]
                mov     edx, offset _str_1_______________0.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_478F00
; ---------------------------------------------------------------------------

loc_478EAD:                             ; CODE XREF: _TFormPerforator000002_DoShowHint+61↑j
                mov     eax, [ebx+500h]
                mov     edx, offset _str_C0.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_478ED1
                lea     eax, [esi+80h]
                mov     edx, offset _str_1_______________1.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_478F00
; ---------------------------------------------------------------------------

loc_478ED1:                             ; CODE XREF: _TFormPerforator000002_DoShowHint+85↑j
                mov     eax, [ebx+500h]
                mov     edx, offset _str__OE.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_478EF5
                lea     eax, [esi+80h]
                mov     edx, offset _str_1_______________2.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_478F00
; ---------------------------------------------------------------------------

loc_478EF5:                             ; CODE XREF: _TFormPerforator000002_DoShowHint+A9↑j
                lea     eax, [esi+80h]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)

loc_478F00:                             ; CODE XREF: _TFormPerforator000002_DoShowHint+4F↑j
                                        ; _TFormPerforator000002_DoShowHint+73↑j ...
                mov     eax, [ebx+368h]
                mov     edx, [eax+80h]
                mov     eax, offset _str___37.Text
                call    unknown_libname_85 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     esi, eax
                lea     eax, [ebp+var_4]
                push    eax
                mov     ecx, esi
                dec     ecx
                mov     eax, [ebx+368h]
                mov     eax, [eax+80h]
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, edi
                mov     edx, [ebp+var_4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)

loc_478F3F:                             ; CODE XREF: _TFormPerforator000002_DoShowHint+27↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_478F5C

loc_478F4C:                             ; CODE XREF: _TFormPerforator000002_DoShowHint+122↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_478F55:                             ; DATA XREF: _TFormPerforator000002_DoShowHint+F↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_478F4C
; ---------------------------------------------------------------------------

loc_478F5C:                             ; CODE XREF: _TFormPerforator000002_DoShowHint+11C↑j
                                        ; DATA XREF: _TFormPerforator000002_DoShowHint+10F↑o
                pop     edi
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn    4
```

## `MenuEnterMKClick` — `TFormPerforator000002` @ `0x479adc`

```asm
_TFormPerforator000002_MenuEnterMKClick proc near
                                        ; CODE XREF: _TFormPerforator000002_MKMemo1DblClick+18↓p
                                        ; DATA XREF: CODE:00477CB2↑o
                push    ebx
                push    esi
                mov     ebx, eax
                mov     eax, [ebx+370h] ; this
                cmp     byte ptr [eax+57h], 0
                jz      short loc_479B3D
                xor     edx, edx        ; bool
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 82h        ; int
                mov     cl, 2
                mov     eax, [ebx+2F8h] ; this
                call    sub_46EA3C
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+4ACh] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+4ACh]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+494h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)

loc_479B3D:                             ; CODE XREF: _TFormPerforator000002_MenuEnterMKClick+E↑j
                xor     edx, edx        ; bool
                mov     eax, [ebx+334h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+380h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+388h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx
                mov     eax, [ebx+3CCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+47Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+4E4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+4E0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+328h] ; this
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     eax, [ebx+35Ch]
                mov     eax, [eax+208h] ; this
                mov     edx, 1          ; int
                call    sub_4386CC
                mov     edx, offset _str_________________17.Text
                call    unknown_libname_617 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46E054
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_479BE3
                mov     eax, esi
                call    sub_472520

loc_479BE3:                             ; CODE XREF: _TFormPerforator000002_MenuEnterMKClick+FE↑j
                pop     esi
                pop     ebx
                retn
```

## `MenuExecMKClick` — `TFormPerforator000002` @ `0x479c04`

```asm
_TFormPerforator000002_MenuExecMKClick proc near
                                        ; CODE XREF: _TFormPerforator000002_MKMemo1DblClick:loc_47CCE7↓p
                                        ; DATA XREF: CODE:00477CC9↑o
                push    ebx
                push    esi
                mov     ebx, eax
                mov     eax, [ebx+370h]
                cmp     byte ptr [eax+57h], 0
                jnz     short loc_479C8E
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 19Ch
                mov     eax, 14h
                call    sub_46E204
                mov     edx, eax        ; int
                mov     cl, 2
                mov     eax, [ebx+2F8h] ; this
                call    sub_46EA3C
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+4ACh] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+4ACh]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+494h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+494h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+370h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+370h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)

loc_479C8E:                             ; CODE XREF: _TFormPerforator000002_MenuExecMKClick+E↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+334h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+380h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+388h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1
                mov     eax, [ebx+3CCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+47Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+4E4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+4E0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46E054
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_479D07
                mov     eax, esi
                call    sub_472520

loc_479D07:                             ; CODE XREF: _TFormPerforator000002_MenuExecMKClick+FA↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+32Ch] ; this
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     eax, [ebx+35Ch]
                mov     eax, [eax+208h] ; this
                mov     edx, 1          ; int
                call    sub_4386CC
                mov     edx, offset _str_________________18.Text
                call    unknown_libname_617 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, ebx
                call    sub_479934
                pop     esi
                pop     ebx
                retn
```

## `MenuExitClick` — `TFormPerforator000002` @ `0x479d60`

```asm
_TFormPerforator000002_MenuExitClick proc near ; DATA XREF: CODE:00477CDF↑o
                call    @Forms@TCustomForm@Close$qqrv ; Forms::TCustomForm::Close(void)
                retn
```

## `LoadAll` — `TFormPerforator000002` @ `0x479d68`

```asm
_TFormPerforator000002_LoadAll proc near
                                        ; CODE XREF: _TFormPerforator000002_FormCreate+745↑p
                                        ; _TFormPerforator000002_MenuOpenClick+B2↓p
                                        ; DATA XREF: ...

var_1D8         = dword ptr -1D8h
var_1D4         = byte ptr -1D4h
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                add     esp, 0FFFFFE28h
                push    ebx
                push    esi
                xor     ecx, ecx
                mov     [ebp+var_1D8], ecx
                mov     [ebp+var_8], ecx
                mov     [ebp+var_4], edx
                mov     esi, eax
                mov     eax, [ebp+var_4]
                call    @System@@LStrAddRef$qqrpv ; System::__linkproc__ LStrAddRef(void *)
                xor     eax, eax
                push    ebp
                push    offset loc_479E69
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     edx, [ebp+var_4]
                lea     eax, [ebp+var_1D4]
                call    @System@@Assign$qqrr15System@TTextRecx17System@AnsiString ; System::__linkproc__ Assign(System::TTextRec &,System::AnsiString)
                lea     eax, [ebp+var_1D4]
                call    @System@@ResetText$qqrr15System@TTextRec ; System::__linkproc__ ResetText(System::TTextRec &)
                mov     bl, 1
                test    bl, bl
                jz      short loc_479DCA
                lea     edx, [ebp+var_8]
                lea     eax, [ebp+var_1D4]
                call    sub_46E8F4
                test    al, al
                jnz     short loc_479DCE

loc_479DCA:                             ; CODE XREF: _TFormPerforator000002_LoadAll+4E↑j
                xor     eax, eax
                jmp     short loc_479DD0
; ---------------------------------------------------------------------------

loc_479DCE:                             ; CODE XREF: _TFormPerforator000002_LoadAll+60↑j
                mov     al, 1

loc_479DD0:                             ; CODE XREF: _TFormPerforator000002_LoadAll+64↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_479DEB
                lea     edx, [ebp+var_1D4]
                mov     eax, [esi+2F8h] ; this
                call    sub_46F1D4
                test    al, al
                jnz     short loc_479DEF

loc_479DEB:                             ; CODE XREF: _TFormPerforator000002_LoadAll+6C↑j
                xor     eax, eax
                jmp     short loc_479DF1
; ---------------------------------------------------------------------------

loc_479DEF:                             ; CODE XREF: _TFormPerforator000002_LoadAll+81↑j
                mov     al, 1

loc_479DF1:                             ; CODE XREF: _TFormPerforator000002_LoadAll+85↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_479E0C
                lea     edx, [ebp+var_1D4]
                mov     eax, [esi+2F8h]
                call    sub_4727B0
                test    al, al
                jnz     short loc_479E10

loc_479E0C:                             ; CODE XREF: _TFormPerforator000002_LoadAll+8D↑j
                xor     eax, eax
                jmp     short loc_479E12
; ---------------------------------------------------------------------------

loc_479E10:                             ; CODE XREF: _TFormPerforator000002_LoadAll+A2↑j
                mov     al, 1

loc_479E12:                             ; CODE XREF: _TFormPerforator000002_LoadAll+A6↑j
                mov     ebx, eax
                lea     eax, [ebp+var_1D4]
                call    @System@@Close$qqrr15System@TTextRec ; System::__linkproc__ Close(System::TTextRec &)
                lea     ecx, [ebp+var_1D8]
                mov     edx, [esi+564h]
                mov     eax, [esi+2F8h]
                call    sub_472664
                mov     edx, [ebp+var_1D8] ; System::AnsiString
                mov     eax, esi        ; int
                call    sub_47D550
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_479E70

loc_479E50:                             ; CODE XREF: _TFormPerforator000002_LoadAll+106↓j
                lea     eax, [ebp+var_1D8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_8]
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_479E69:                             ; DATA XREF: _TFormPerforator000002_LoadAll+26↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_479E50
; ---------------------------------------------------------------------------

loc_479E70:                             ; CODE XREF: _TFormPerforator000002_LoadAll+100↑j
                                        ; DATA XREF: _TFormPerforator000002_LoadAll+E3↑o
                mov     eax, ebx
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuOpenClick` — `TFormPerforator000002` @ `0x479e78`

```asm
_TFormPerforator000002_MenuOpenClick proc near
                                        ; CODE XREF: _TFormPerforator000002_SBOpenClick↓p
                                        ; DATA XREF: CODE:00477CF3↑o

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
                push    offset loc_47A06B
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebx+2F8h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jnz     short loc_479EB7
                mov     eax, [ebx+4ACh] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jz      short loc_479EE6

loc_479EB7:                             ; CODE XREF: _TFormPerforator000002_MenuOpenClick+2E↑j
                push    23h ; '#'       ; uType
                mov     ecx, offset dword_47A078 ; lpCaption
                mov     edx, offset dword_47A094 ; lpText
                mov     eax, ds:off_482434
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                sub     eax, 2
                jz      loc_47A02B
                sub     eax, 4
                jnz     short loc_479EE6
                mov     edx, esi
                mov     eax, ebx        ; this
                call    _TFormPerforator000002_MenuSaveClick

loc_479EE6:                             ; CODE XREF: _TFormPerforator000002_MenuOpenClick+3D↑j
                                        ; _TFormPerforator000002_MenuOpenClick+63↑j
                mov     eax, [ebx+38Ch]
                mov     edx, [eax]
                call    dword ptr [edx+3Ch]
                test    al, al
                jz      loc_47A016
                lea     edx, [ebp+var_4]
                mov     eax, [ebx+38Ch] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     eax, [ebp+var_4] ; System::AnsiString
                call    @Sysutils@FileExists$qqrx17System@AnsiString ; Sysutils::FileExists(System::AnsiString)
                test    al, al
                jz      loc_479FD1
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+38Ch] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     edx, [ebp+var_8]
                mov     eax, ebx
                call    _TFormPerforator000002_LoadAll
                test    al, al
                jz      short loc_479F85
                lea     edx, [ebp+var_C]
                mov     eax, [ebx+38Ch] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     edx, [ebp+var_C]
                lea     eax, [ebx+4ECh]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                push    dword ptr [ebx+4F0h]
                push    offset dword_47A0D0
                push    dword ptr [ebx+4ECh]
                lea     eax, [ebp+var_10]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_10] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, esi
                mov     eax, ebx
                call    _TFormPerforator000002_MenuResetClick
                jmp     loc_47A016
; ---------------------------------------------------------------------------

loc_479F85:                             ; CODE XREF: _TFormPerforator000002_MenuOpenClick+B9↑j
                push    10h             ; uType
                push    offset dword_47A0DC
                lea     edx, [ebp+var_18]
                mov     eax, [ebx+38Ch] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                push    [ebp+var_18]
                push    offset dword_47A0F8
                push    offset _str_________________19.Text
                lea     eax, [ebp+var_14]
                mov     edx, 4
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_14]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47A13C ; lpCaption
                mov     eax, ds:off_482434
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_47A016
; ---------------------------------------------------------------------------

loc_479FD1:                             ; CODE XREF: _TFormPerforator000002_MenuOpenClick+99↑j
                push    10h             ; uType
                push    offset dword_47A14C
                lea     edx, [ebp+var_20]
                mov     eax, [ebx+38Ch] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                push    [ebp+var_20]
                push    offset dword_47A16C
                lea     eax, [ebp+var_1C]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_1C]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47A13C ; lpCaption
                mov     eax, ds:off_482434
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)

loc_47A016:                             ; CODE XREF: _TFormPerforator000002_MenuOpenClick+7B↑j
                                        ; _TFormPerforator000002_MenuOpenClick+108↑j ...
                mov     eax, [ebx+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]
                mov     eax, ebx
                call    sub_479934

loc_47A02B:                             ; CODE XREF: _TFormPerforator000002_MenuOpenClick+5A↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47A072

loc_47A038:                             ; CODE XREF: _TFormPerforator000002_MenuOpenClick+1F8↓j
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

loc_47A06B:                             ; DATA XREF: _TFormPerforator000002_MenuOpenClick+16↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47A038
; ---------------------------------------------------------------------------

loc_47A072:                             ; CODE XREF: _TFormPerforator000002_MenuOpenClick+1F2↑j
                                        ; DATA XREF: _TFormPerforator000002_MenuOpenClick+1BB↑o
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `SaveAll` — `TFormPerforator000002` @ `0x47a170`

```asm
_TFormPerforator000002_SaveAll proc near
                                        ; CODE XREF: _TFormPerforator000002_MenuSaveAsClick+C6↓p
                                        ; _TFormPerforator000002_MenuSaveClick+17↓p
                                        ; DATA XREF: ...

var_1D4         = dword ptr -1D4h
var_1D0         = byte ptr -1D0h
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                add     esp, 0FFFFFE2Ch
                push    ebx
                push    esi
                xor     ecx, ecx
                mov     [ebp+var_1D4], ecx
                mov     [ebp+var_4], edx
                mov     esi, eax
                mov     eax, [ebp+var_4]
                call    @System@@LStrAddRef$qqrpv ; System::__linkproc__ LStrAddRef(void *)
                xor     eax, eax
                push    ebp
                push    offset loc_47A26E
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     edx, [ebp+var_4]
                lea     eax, [ebp+var_1D0]
                call    @System@@Assign$qqrr15System@TTextRecx17System@AnsiString ; System::__linkproc__ Assign(System::TTextRec &,System::AnsiString)
                lea     eax, [ebp+var_1D0]
                call    @System@@RewritText$qqrr15System@TTextRec ; System::__linkproc__ RewritText(System::TTextRec &)
                mov     bl, 1
                test    bl, bl
                jz      short loc_47A1D1
                lea     eax, [ebp+var_1D0]
                mov     edx, offset _str_______D11_D0__I.Text
                call    sub_46E8CC
                test    al, al
                jnz     short loc_47A1D5

loc_47A1D1:                             ; CODE XREF: _TFormPerforator000002_SaveAll+4B↑j
                xor     eax, eax
                jmp     short loc_47A1D7
; ---------------------------------------------------------------------------

loc_47A1D5:                             ; CODE XREF: _TFormPerforator000002_SaveAll+5F↑j
                mov     al, 1

loc_47A1D7:                             ; CODE XREF: _TFormPerforator000002_SaveAll+63↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47A1F2
                lea     edx, [ebp+var_1D0]
                mov     eax, [esi+2F8h] ; this
                call    sub_46F130
                test    al, al
                jnz     short loc_47A1F6

loc_47A1F2:                             ; CODE XREF: _TFormPerforator000002_SaveAll+6B↑j
                xor     eax, eax
                jmp     short loc_47A1F8
; ---------------------------------------------------------------------------

loc_47A1F6:                             ; CODE XREF: _TFormPerforator000002_SaveAll+80↑j
                mov     al, 1

loc_47A1F8:                             ; CODE XREF: _TFormPerforator000002_SaveAll+84↑j
                mov     ebx, eax
                lea     edx, [ebp+var_1D4]
                mov     eax, [esi+4ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_1D4]
                mov     edx, [esi+564h]
                mov     eax, [esi+2F8h]
                call    sub_4726BC
                lea     edx, [ebp+var_1D0]
                mov     eax, [esi+2F8h]
                call    sub_47270C
                lea     eax, [ebp+var_1D0]
                call    @System@@Close$qqrr15System@TTextRec ; System::__linkproc__ Close(System::TTextRec &)
                test    bl, bl
                jnz     short loc_47A24D
                lea     eax, [ebp+var_1D0]
                call    @System@@Erase$qqrr15System@TFileRec ; System::__linkproc__ Erase(System::TFileRec &)

loc_47A24D:                             ; CODE XREF: _TFormPerforator000002_SaveAll+D0↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47A275

loc_47A25A:                             ; CODE XREF: _TFormPerforator000002_SaveAll+103↓j
                lea     eax, [ebp+var_1D4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47A26E:                             ; DATA XREF: _TFormPerforator000002_SaveAll+23↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47A25A
; ---------------------------------------------------------------------------

loc_47A275:                             ; CODE XREF: _TFormPerforator000002_SaveAll+FD↑j
                                        ; DATA XREF: _TFormPerforator000002_SaveAll+E5↑o
                mov     eax, ebx
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuSaveAsClick` — `TFormPerforator000002` @ `0x47a2c4`

```asm
_TFormPerforator000002_MenuSaveAsClick proc near
                                        ; CODE XREF: _TFormPerforator000002_MenuSaveClick+4E↓p
                                        ; DATA XREF: CODE:00477D07↑o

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
                push    offset loc_47A431
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     bx, 7
                jmp     short loc_47A34E
; ---------------------------------------------------------------------------

loc_47A2E7:                             ; CODE XREF: _TFormPerforator000002_MenuSaveAsClick+A3↓j
                lea     edx, [ebp+var_4]
                mov     eax, [esi+390h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     eax, [ebp+var_4] ; System::AnsiString
                call    @Sysutils@FileExists$qqrx17System@AnsiString ; Sysutils::FileExists(System::AnsiString)
                test    al, al
                jz      short loc_47A34A
                push    23h ; '#'       ; uType
                push    offset _str________0.Text
                lea     edx, [ebp+var_C]
                mov     eax, [esi+390h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                push    [ebp+var_C]
                push    offset _str_________________20.Text
                lea     eax, [ebp+var_8]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_8]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47A474 ; lpCaption
                mov     eax, ds:off_482434
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                mov     ebx, eax
                jmp     short loc_47A34E
; ---------------------------------------------------------------------------

loc_47A34A:                             ; CODE XREF: _TFormPerforator000002_MenuSaveAsClick+3B↑j
                mov     bx, 6

loc_47A34E:                             ; CODE XREF: _TFormPerforator000002_MenuSaveAsClick+21↑j
                                        ; _TFormPerforator000002_MenuSaveAsClick+84↑j
                cmp     bx, 6
                jz      short loc_47A36D
                cmp     bx, 2
                jz      short loc_47A36D
                mov     eax, [esi+390h]
                mov     edx, [eax]
                call    dword ptr [edx+3Ch]
                test    al, al
                jnz     loc_47A2E7

loc_47A36D:                             ; CODE XREF: _TFormPerforator000002_MenuSaveAsClick+8E↑j
                                        ; _TFormPerforator000002_MenuSaveAsClick+94↑j
                cmp     bx, 6
                jnz     loc_47A3FE
                lea     edx, [ebp+var_10]
                mov     eax, [esi+390h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     edx, [ebp+var_10]
                mov     eax, esi
                call    _TFormPerforator000002_SaveAll
                test    al, al
                jnz     short loc_47A3AD
                push    10h             ; uType
                mov     ecx, offset dword_47A480 ; lpCaption
                mov     edx, offset dword_47A488 ; lpText
                mov     eax, ds:off_482434
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_47A3FE
; ---------------------------------------------------------------------------

loc_47A3AD:                             ; CODE XREF: _TFormPerforator000002_MenuSaveAsClick+CD↑j
                lea     edx, [ebp+var_14]
                mov     eax, [esi+390h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     edx, [ebp+var_14]
                lea     eax, [esi+4ECh]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                push    dword ptr [esi+4F0h]
                push    offset dword_47A4F8
                push    dword ptr [esi+4ECh]
                lea     eax, [ebp+var_18]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_18] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     edx, edx        ; bool
                mov     eax, [esi+4ACh] ; this
                call    @Stdctrls@TCustomEdit@SetModified$qqro ; Stdctrls::TCustomEdit::SetModified(bool)

loc_47A3FE:                             ; CODE XREF: _TFormPerforator000002_MenuSaveAsClick+AD↑j
                                        ; _TFormPerforator000002_MenuSaveAsClick+E7↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47A438

loc_47A40B:                             ; CODE XREF: _TFormPerforator000002_MenuSaveAsClick+172↓j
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

loc_47A431:                             ; DATA XREF: _TFormPerforator000002_MenuSaveAsClick+12↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47A40B
; ---------------------------------------------------------------------------

loc_47A438:                             ; CODE XREF: _TFormPerforator000002_MenuSaveAsClick+16C↑j
                                        ; DATA XREF: _TFormPerforator000002_MenuSaveAsClick+142↑o
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuSaveClick` — `TFormPerforator000002` @ `0x47a4fc`

```asm
_TFormPerforator000002_MenuSaveClick proc near
                                        ; CODE XREF: _TFormPerforator000002_MenuOpenClick+69↑p
                                        ; _TFormPerforator000002_FormClose+52↓p ...
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                cmp     dword ptr [ebx+4ECh], 0
                jz      short loc_47A546
                mov     edx, [ebx+4ECh]
                mov     eax, ebx
                call    _TFormPerforator000002_SaveAll
                test    al, al
                jnz     short loc_47A536
                push    10h             ; uType
                mov     ecx, offset dword_47A554 ; lpCaption
                mov     edx, offset dword_47A55C ; lpText
                mov     eax, ds:off_482434
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_47A54F
; ---------------------------------------------------------------------------

loc_47A536:                             ; CODE XREF: _TFormPerforator000002_MenuSaveClick+1E↑j
                xor     edx, edx        ; bool
                mov     eax, [ebx+4ACh] ; this
                call    @Stdctrls@TCustomEdit@SetModified$qqro ; Stdctrls::TCustomEdit::SetModified(bool)
                pop     esi
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_47A546:                             ; CODE XREF: _TFormPerforator000002_MenuSaveClick+D↑j
                mov     edx, esi
                mov     eax, ebx        ; this
                call    _TFormPerforator000002_MenuSaveAsClick

loc_47A54F:                             ; CODE XREF: _TFormPerforator000002_MenuSaveClick+38↑j
                pop     esi
                pop     ebx
                retn
```

## `MenuAboutClick` — `TFormPerforator000002` @ `0x47a5c4`

```asm
_TFormPerforator000002_MenuAboutClick proc near ; DATA XREF: CODE:00477D31↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47A620
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                push    0               ; uType
                lea     eax, [ebp+var_4] ; int
                mov     ecx, [ebx+574h] ; void *
                mov     edx, offset _str_________________21.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     eax, [ebp+var_4]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47A664 ; lpCaption
                mov     eax, ds:off_482434
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47A627

loc_47A617:                             ; CODE XREF: _TFormPerforator000002_MenuAboutClick+61↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47A620:                             ; DATA XREF: _TFormPerforator000002_MenuAboutClick+B↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47A617
; ---------------------------------------------------------------------------

loc_47A627:                             ; CODE XREF: _TFormPerforator000002_MenuAboutClick+5B↑j
                                        ; DATA XREF: _TFormPerforator000002_MenuAboutClick+4E↑o
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuResetClick` — `TFormPerforator000002` @ `0x47a670`

```asm
_TFormPerforator000002_MenuResetClick proc near
                                        ; CODE XREF: _TFormPerforator000002_FormCreate+696↑p
                                        ; _TFormPerforator000002_MenuOpenClick+103↑p ...

var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    0
                push    ebx
                push    esi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47AB1C
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                xor     esi, esi

loc_47A68B:                             ; CODE XREF: _TFormPerforator000002_MenuResetClick+45↓j
                lea     edx, [ebp+var_4]
                mov     eax, esi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str___1.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+esi*4+534h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                inc     esi
                cmp     esi, 6
                jnz     short loc_47A68B
                lea     edx, [ebp+var_8]
                movzx   esi, byte ptr [ebx+4FCh]
                mov     eax, esi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                lea     eax, [ebp+var_8] ; int
                mov     edx, offset _str___1.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, [ebx+esi*4+54Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___0_.Text ; System::AnsiString
                mov     eax, [ebx+534h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___0_.Text ; System::AnsiString
                mov     eax, [ebx+54Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     byte ptr [ebx+4FCh], 0
                mov     esi, 1

loc_47A710:                             ; CODE XREF: _TFormPerforator000002_MenuResetClick+E8↓j
                mov     edx, offset _str________________.Text ; System::AnsiString
                mov     eax, [ebx+esi*4+508h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+esi*4+508h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, offset _str________________.Text ; System::AnsiString
                mov     eax, [ebx+esi*4+51Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+esi*4+51Ch]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                inc     esi
                cmp     esi, 6
                jnz     short loc_47A710
                mov     edx, offset _str________________.Text ; System::AnsiString
                mov     eax, [ebx+46Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str________________.Text ; System::AnsiString
                mov     eax, [ebx+464h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+3ECh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+3F0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+3F4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+3F8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str________________.Text ; System::AnsiString
                mov     eax, [ebx+3E0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str________________.Text ; System::AnsiString
                mov     eax, [ebx+3E4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str________________.Text ; System::AnsiString
                mov     eax, [ebx+470h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str________________.Text ; System::AnsiString
                mov     eax, [ebx+460h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+42Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+434h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+438h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str________________.Text ; System::AnsiString
                mov     eax, [ebx+420h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str________________.Text ; System::AnsiString
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+46Ch]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+464h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+3ECh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+3F0h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+3F4h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+3F8h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+3E0h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+3E4h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+470h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+460h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+42Ch]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+430h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+434h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+438h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+420h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+424h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+46Ch]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+464h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+3ECh]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+3F0h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+3F4h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+3F8h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+3E0h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+3E4h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+470h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+460h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+42Ch]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+430h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+434h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+438h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+420h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+424h]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+3DCh]
                call    unknown_libname_826 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                call    sub_4724FC
                xor     edx, edx        ; System::AnsiString
                mov     eax, [ebx+3DCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, ebx
                call    sub_479934
                mov     byte ptr [ebx+4F4h], 1
                mov     byte ptr [ebx+4F5h], 1
                mov     eax, [ebx+220h]
                cmp     eax, [ebx+4ACh]
                jnz     short loc_47AB01
                mov     edx, [ebx+504h]
                mov     eax, [ebx+2F8h] ; this
                call    sub_472628
                mov     eax, ebx        ; this
                call    _TFormPerforator000002_CheckEdit1

loc_47AB01:                             ; CODE XREF: _TFormPerforator000002_MenuResetClick+477↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47AB23

loc_47AB0E:                             ; CODE XREF: _TFormPerforator000002_MenuResetClick+4B1↓j
                lea     eax, [ebp+var_8]
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_47AB1C:                             ; DATA XREF: _TFormPerforator000002_MenuResetClick+E↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47AB0E
; ---------------------------------------------------------------------------

loc_47AB23:                             ; CODE XREF: _TFormPerforator000002_MenuResetClick+4AB↑j
                                        ; DATA XREF: _TFormPerforator000002_MenuResetClick+499↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `FormClose` — `TFormPerforator000002` @ `0x47ab70`

```asm
_TFormPerforator000002_FormClose proc near ; DATA XREF: CODE:00477D77↑o
                push    ebx
                push    esi
                push    edi
                mov     esi, ecx
                mov     edi, edx
                mov     ebx, eax
                mov     eax, [ebx+2F8h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jnz     short loc_47AB97
                mov     eax, [ebx+4ACh] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jz      short loc_47ABD4

loc_47AB97:                             ; CODE XREF: _TFormPerforator000002_FormClose+16↑j
                push    23h ; '#'       ; uType
                mov     ecx, offset dword_47ABD8 ; lpCaption
                mov     edx, offset dword_47ABF4 ; lpText
                mov     eax, ds:off_482434
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                sub     eax, 2
                jz      short loc_47ABD1
                sub     eax, 4
                jz      short loc_47ABBE
                dec     eax
                jz      short loc_47ABCC
                jmp     short loc_47ABD4
; ---------------------------------------------------------------------------

loc_47ABBE:                             ; CODE XREF: _TFormPerforator000002_FormClose+47↑j
                mov     edx, edi
                mov     eax, ebx        ; this
                call    _TFormPerforator000002_MenuSaveClick
                mov     byte ptr [esi], 2
                jmp     short loc_47ABD4
; ---------------------------------------------------------------------------

loc_47ABCC:                             ; CODE XREF: _TFormPerforator000002_FormClose+4A↑j
                mov     byte ptr [esi], 2
                jmp     short loc_47ABD4
; ---------------------------------------------------------------------------

loc_47ABD1:                             ; CODE XREF: _TFormPerforator000002_FormClose+42↑j
                mov     byte ptr [esi], 0

loc_47ABD4:                             ; CODE XREF: _TFormPerforator000002_FormClose+25↑j
                                        ; _TFormPerforator000002_FormClose+4C↑j ...
                pop     edi
                pop     esi
                pop     ebx
                retn
```

## `MenuExecMKAndStepClick` — `TFormPerforator000002` @ `0x47ac28`

```asm
_TFormPerforator000002_MenuExecMKAndStepClick proc near
                                        ; CODE XREF: _TFormPerforator000002_Timer1Timer+13↓p
                                        ; _TFormPerforator000002_SBStepClick↓p
                                        ; DATA XREF: ...
                call    _TFormPerforator000002_Model
                retn
```

## `Model` — `TFormPerforator000002` @ `0x47b674`

```asm
_TFormPerforator000002_Model proc near  ; CODE XREF: _TFormPerforator000002_MenuExecMKAndStepClick↑p
                                        ; _TFormPerforator000002_SBStopClick↓p
                                        ; DATA XREF: ...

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
var_16          = byte ptr -16h
var_15          = byte ptr -15h
var_14          = byte ptr -14h
var_13          = byte ptr -13h
var_12          = byte ptr -12h
var_11          = byte ptr -11h
var_10          = byte ptr -10h
var_F           = byte ptr -0Fh
var_E           = byte ptr -0Eh
var_D           = byte ptr -0Dh
var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                mov     ecx, 18h

loc_47B67C:                             ; CODE XREF: _TFormPerforator000002_Model+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_47B67C
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_8], edx
                mov     [ebp+var_4], eax
                xor     eax, eax
                push    ebp
                push    offset loc_47C374
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebp+var_4]
                mov     byte ptr [eax+4F5h], 0
                lea     eax, [ebp+var_1C]
                push    eax
                lea     edx, [ebp+var_20]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+460h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_20]
                mov     ecx, 0Ch
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_1C]
                call    sub_46E20C
                mov     esi, eax
                lea     eax, [ebp+var_24]
                push    eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     ecx, 2
                mov     edx, esi
                call    sub_472074
                mov     eax, [ebp+var_24]
                call    sub_46E2A4
                mov     [ebp+var_C], eax
                lea     eax, [ebp+var_28]
                push    eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     ecx, 3
                mov     edx, esi
                call    sub_472074
                mov     eax, [ebp+var_28]
                call    sub_46E20C
                mov     [ebp+var_D], al
                lea     eax, [ebp+var_2C]
                push    eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     ecx, 4
                mov     edx, esi
                call    sub_472074
                mov     eax, [ebp+var_2C]
                call    sub_46E20C
                mov     [ebp+var_11], al
                lea     eax, [ebp+var_30]
                push    eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     ecx, 5
                mov     edx, esi
                call    sub_472074
                mov     eax, [ebp+var_30]
                call    sub_46E20C
                mov     [ebp+var_12], al
                lea     eax, [ebp+var_34]
                push    eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     ecx, 6
                mov     edx, esi
                call    sub_472074
                mov     eax, [ebp+var_34]
                call    sub_46E20C
                mov     ebx, eax
                lea     eax, [ebp+var_38]
                push    eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     ecx, 7
                mov     edx, esi
                call    sub_472074
                mov     eax, [ebp+var_38]
                call    sub_46E20C
                mov     [ebp+var_13], al
                lea     eax, [ebp+var_3C]
                push    eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     ecx, 8
                mov     edx, esi
                call    sub_472074
                mov     eax, [ebp+var_3C]
                call    sub_46E20C
                mov     [ebp+var_14], al
                lea     eax, [ebp+var_40]
                push    eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     ecx, 9
                mov     edx, esi
                call    sub_472074
                mov     eax, [ebp+var_40]
                call    sub_46E20C
                mov     [ebp+var_15], al
                lea     eax, [ebp+var_44]
                push    eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     ecx, 0Ah
                mov     edx, esi
                call    sub_472074
                mov     eax, [ebp+var_44]
                call    sub_46E20C
                mov     [ebp+var_E], al
                lea     eax, [ebp+var_48]
                push    eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     ecx, 0Bh
                mov     edx, esi
                call    sub_472074
                mov     eax, [ebp+var_48]
                call    sub_46E20C
                mov     [ebp+var_F], al
                lea     eax, [ebp+var_4C]
                push    eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     ecx, 0Ch
                mov     edx, esi
                call    sub_472074
                mov     eax, [ebp+var_4C]
                call    sub_46E20C
                mov     [ebp+var_10], al
                lea     eax, [ebp+var_50]
                push    eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     ecx, 0Dh
                mov     edx, esi
                call    sub_472074
                mov     eax, [ebp+var_50]
                call    sub_46E20C
                cmp     bl, 1
                jnz     short loc_47B88C
                mov     [ebp+var_16], 1
                jmp     short loc_47B8D1
; ---------------------------------------------------------------------------

loc_47B88C:                             ; CODE XREF: _TFormPerforator000002_Model+210↑j
                mov     dl, [ebp+var_11]
                sub     dl, 1
                jb      short loc_47B8A0
                jz      short loc_47B8A8
                dec     dl
                jz      short loc_47B8B0
                dec     dl
                jz      short loc_47B8B8
                jmp     short loc_47B8BB
; ---------------------------------------------------------------------------

loc_47B8A0:                             ; CODE XREF: _TFormPerforator000002_Model+21E↑j
                mov     al, [ebp+var_E]
                mov     [ebp+var_16], al
                jmp     short loc_47B8BB
; ---------------------------------------------------------------------------

loc_47B8A8:                             ; CODE XREF: _TFormPerforator000002_Model+220↑j
                mov     al, [ebp+var_F]
                mov     [ebp+var_16], al
                jmp     short loc_47B8BB
; ---------------------------------------------------------------------------

loc_47B8B0:                             ; CODE XREF: _TFormPerforator000002_Model+224↑j
                mov     al, [ebp+var_10]
                mov     [ebp+var_16], al
                jmp     short loc_47B8BB
; ---------------------------------------------------------------------------

loc_47B8B8:                             ; CODE XREF: _TFormPerforator000002_Model+228↑j
                mov     [ebp+var_16], al

loc_47B8BB:                             ; CODE XREF: _TFormPerforator000002_Model+22A↑j
                                        ; _TFormPerforator000002_Model+232↑j ...
                cmp     [ebp+var_12], 0
                jnz     short loc_47B8D1
                cmp     [ebp+var_16], 0
                jnz     short loc_47B8CD
                mov     [ebp+var_16], 1
                jmp     short loc_47B8D1
; ---------------------------------------------------------------------------

loc_47B8CD:                             ; CODE XREF: _TFormPerforator000002_Model+251↑j
                mov     [ebp+var_16], 0

loc_47B8D1:                             ; CODE XREF: _TFormPerforator000002_Model+216↑j
                                        ; _TFormPerforator000002_Model+24B↑j ...
                cmp     [ebp+var_14], 0
                jnz     short loc_47B8DC
                mov     edi, [ebp+var_C]
                jmp     short loc_47B90D
; ---------------------------------------------------------------------------

loc_47B8DC:                             ; CODE XREF: _TFormPerforator000002_Model+261↑j
                lea     eax, [ebp+var_54]
                push    eax
                lea     edx, [ebp+var_58]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+424h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_58]
                mov     ecx, 0Ch
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_54]
                call    sub_46E20C
                mov     edi, eax

loc_47B90D:                             ; CODE XREF: _TFormPerforator000002_Model+266↑j
                cmp     [ebp+var_15], 1
                jnz     short loc_47B93B
                mov     edx, [ebp+var_8]
                mov     eax, [ebp+var_4]
                call    _TFormPerforator000002_MenuProgramResetClick
                push    10h             ; uType
                mov     ecx, offset dword_47C384 ; lpCaption
                mov     edx, offset dword_47C394 ; lpText
                mov     eax, ds:off_482434
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     loc_47C31F
; ---------------------------------------------------------------------------

loc_47B93B:                             ; CODE XREF: _TFormPerforator000002_Model+29D↑j
                cmp     [ebp+var_D], 8
                jnz     short loc_47B945
                test    edi, edi
                jnz     short loc_47B96D

loc_47B945:                             ; CODE XREF: _TFormPerforator000002_Model+2CB↑j
                cmp     [ebp+var_D], 0Ah
                jnz     short loc_47B951
                cmp     [ebp+var_16], 1
                jz      short loc_47B96D

loc_47B951:                             ; CODE XREF: _TFormPerforator000002_Model+2D5↑j
                cmp     [ebp+var_D], 0Dh
                jnz     short loc_47B95D
                cmp     [ebp+var_16], 0
                jz      short loc_47B96D

loc_47B95D:                             ; CODE XREF: _TFormPerforator000002_Model+2E1↑j
                cmp     [ebp+var_D], 0Fh
                jnz     short loc_47B985
                cmp     [ebp+var_16], 0
                jnz     short loc_47B985
                test    edi, edi
                jz      short loc_47B985

loc_47B96D:                             ; CODE XREF: _TFormPerforator000002_Model+2CF↑j
                                        ; _TFormPerforator000002_Model+2DB↑j ...
                mov     eax, [ebp+var_4]
                cmp     byte ptr [eax+4FCh], 0
                jnz     short loc_47B985
                push    ebp
                call    sub_47B498
                pop     ecx
                jmp     loc_47C31F
; ---------------------------------------------------------------------------

loc_47B985:                             ; CODE XREF: _TFormPerforator000002_Model+2ED↑j
                                        ; _TFormPerforator000002_Model+2F3↑j ...
                lea     eax, [ebp+var_5C]
                push    eax
                lea     edx, [ebp+var_60]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+420h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_60]
                mov     ecx, 0Ch
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_5C]
                call    sub_46E20C
                mov     ebx, eax
                xor     eax, eax
                mov     al, [ebp+var_D]
                cmp     eax, 0Fh        ; switch 16 cases
                ja      def_47B9C4      ; jumptable 0047B9C4 default case
                jmp     jpt_47B9C4[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_47B9C4      dd offset loc_47BA0B    ; DATA XREF: _TFormPerforator000002_Model+350↑r
                dd offset loc_47BA2F    ; jump table for switch statement
                dd offset loc_47BA89
                dd offset loc_47BABD
                dd offset loc_47BB0C
                dd offset loc_47BB65
                dd offset loc_47BBDD
                dd offset loc_47BC2C
                dd offset loc_47BC8E
                dd offset loc_47BCF4
                dd offset loc_47BD55
                dd offset loc_47BD9B
                dd offset loc_47BDF1
                dd offset loc_47BE39
                dd offset loc_47BE8D
                dd offset loc_47BEAC
; ---------------------------------------------------------------------------

loc_47BA0B:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                mov     eax, [ebp+var_4] ; jumptable 0047B9C4 case 0
                call    sub_47AC30
                push    ebp
                call    sub_47B594
                pop     ecx
                push    ebp
                call    sub_47AEF0
                pop     ecx
                xor     ebx, ebx
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BA2F:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                cmp     [ebp+var_16], 1 ; jumptable 0047B9C4 case 1
                jnz     short loc_47BA6A
                push    ebp
                mov     eax, [ebp+var_C]
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47AFE4
                pop     ecx
                mov     bl, byte ptr [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+470h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47BA7D
; ---------------------------------------------------------------------------

loc_47BA6A:                             ; CODE XREF: _TFormPerforator000002_Model+3BF↑j
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F

loc_47BA7D:                             ; CODE XREF: _TFormPerforator000002_Model+3F4↑j
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BA89:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                push    ebp             ; jumptable 0047B9C4 case 2
                mov     eax, [ebp+var_C]
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                mov     bl, byte ptr [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+470h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                push    ebp
                call    sub_47B3D8
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BABD:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                cmp     [ebp+var_16], 1 ; jumptable 0047B9C4 case 3
                jnz     short loc_47BAED
                push    ebp
                mov     eax, [ebp+var_C]
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                mov     bl, byte ptr [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+470h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47BB00
; ---------------------------------------------------------------------------

loc_47BAED:                             ; CODE XREF: _TFormPerforator000002_Model+44D↑j
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F

loc_47BB00:                             ; CODE XREF: _TFormPerforator000002_Model+477↑j
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BB0C:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                push    ebp             ; jumptable 0047B9C4 case 4
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                cmp     [ebp+var_16], 1
                jnz     short loc_47BB4E
                mov     edi, [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+424h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     eax, [ebp+var_4]
                mov     eax, [eax+470h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_47BB4E:                             ; CODE XREF: _TFormPerforator000002_Model+4AF↑j
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47AFE4
                pop     ecx
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BB65:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                cmp     [ebp+var_16], 1 ; jumptable 0047B9C4 case 5
                jnz     short loc_47BBA0
                push    ebp
                mov     eax, [ebp+var_C]
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47AFE4
                pop     ecx
                mov     bl, byte ptr [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+470h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47BBD1
; ---------------------------------------------------------------------------

loc_47BBA0:                             ; CODE XREF: _TFormPerforator000002_Model+4F5↑j
                push    ebp
                mov     eax, edi
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47AFE4
                pop     ecx
                mov     ebx, edi
                mov     eax, [ebp+var_4]
                mov     eax, [eax+424h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_47BBD1:                             ; CODE XREF: _TFormPerforator000002_Model+52A↑j
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BBDD:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                cmp     [ebp+var_16], 1 ; jumptable 0047B9C4 case 6
                jnz     short loc_47BC0D
                push    ebp
                mov     eax, [ebp+var_C]
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                mov     bl, byte ptr [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+470h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47BC20
; ---------------------------------------------------------------------------

loc_47BC0D:                             ; CODE XREF: _TFormPerforator000002_Model+56D↑j
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F

loc_47BC20:                             ; CODE XREF: _TFormPerforator000002_Model+597↑j
                push    ebp
                call    sub_47B438
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BC2C:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                cmp     [ebp+var_16], 1 ; jumptable 0047B9C4 case 7
                jnz     short loc_47BC5C
                push    ebp
                mov     eax, [ebp+var_C]
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                mov     bl, byte ptr [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+470h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47BC82
; ---------------------------------------------------------------------------

loc_47BC5C:                             ; CODE XREF: _TFormPerforator000002_Model+5BC↑j
                push    ebp
                mov     eax, edi
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                mov     ebx, edi
                mov     eax, [ebp+var_4]
                mov     eax, [eax+424h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_47BC82:                             ; CODE XREF: _TFormPerforator000002_Model+5E6↑j
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BC8E:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                test    edi, edi        ; jumptable 0047B9C4 case 8
                jz      short loc_47BCCE
                push    ebp
                push    ebp
                call    sub_47B18C
                pop     ecx
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                push    ebp
                call    sub_47B18C
                pop     ecx
                mov     ebx, eax
                push    ebp
                call    sub_47B34C
                pop     ecx
                dec     edi
                mov     eax, [ebp+var_4]
                mov     eax, [eax+424h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47BCE8
; ---------------------------------------------------------------------------

loc_47BCCE:                             ; CODE XREF: _TFormPerforator000002_Model+61C↑j
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                push    ebp
                call    sub_47B210
                pop     ecx

loc_47BCE8:                             ; CODE XREF: _TFormPerforator000002_Model+658↑j
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BCF4:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                test    edi, edi        ; jumptable 0047B9C4 case 9
                jz      short loc_47BD36
                push    ebp
                mov     eax, [ebp+var_C]
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                mov     bl, byte ptr [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+470h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                dec     edi
                mov     eax, [ebp+var_4]
                mov     eax, [eax+424h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47BD49
; ---------------------------------------------------------------------------

loc_47BD36:                             ; CODE XREF: _TFormPerforator000002_Model+682↑j
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F

loc_47BD49:                             ; CODE XREF: _TFormPerforator000002_Model+6C0↑j
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BD55:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                cmp     [ebp+var_16], 1 ; jumptable 0047B9C4 case 10
                jnz     short loc_47BD7C
                push    ebp
                push    ebp
                call    sub_47B18C
                pop     ecx
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                push    ebp
                call    sub_47B210
                pop     ecx
                mov     ebx, eax
                jmp     short loc_47BD8F
; ---------------------------------------------------------------------------

loc_47BD7C:                             ; CODE XREF: _TFormPerforator000002_Model+6E5↑j
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F

loc_47BD8F:                             ; CODE XREF: _TFormPerforator000002_Model+706↑j
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BD9B:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                cmp     [ebp+var_16], 1 ; jumptable 0047B9C4 case 11
                jnz     short loc_47BDD2
                push    ebp
                mov     eax, [ebp+var_C]
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                mov     bl, byte ptr [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+470h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                push    ebp
                call    sub_47B210
                pop     ecx
                jmp     short loc_47BDE5
; ---------------------------------------------------------------------------

loc_47BDD2:                             ; CODE XREF: _TFormPerforator000002_Model+72B↑j
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F

loc_47BDE5:                             ; CODE XREF: _TFormPerforator000002_Model+75C↑j
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BDF1:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                push    ebp             ; jumptable 0047B9C4 case 12
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                mov     edi, [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+470h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     eax, [ebp+var_4]
                mov     eax, [eax+424h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BE39:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                cmp     [ebp+var_16], 1 ; jumptable 0047B9C4 case 13
                jnz     short loc_47BE5B
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                push    ebp
                call    sub_47B210
                pop     ecx
                jmp     short loc_47BE81
; ---------------------------------------------------------------------------

loc_47BE5B:                             ; CODE XREF: _TFormPerforator000002_Model+7C9↑j
                push    ebp
                push    ebp
                call    sub_47B18C
                pop     ecx
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                push    ebp
                call    sub_47B18C
                pop     ecx
                mov     ebx, eax
                push    ebp
                call    sub_47B34C
                pop     ecx

loc_47BE81:                             ; CODE XREF: _TFormPerforator000002_Model+7E5↑j
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BE8D:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                push    ebp             ; jumptable 0047B9C4 case 14
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                push    ebp
                call    sub_47B378
                pop     ecx
                jmp     def_47B9C4      ; jumptable 0047B9C4 default case
; ---------------------------------------------------------------------------

loc_47BEAC:                             ; CODE XREF: _TFormPerforator000002_Model+350↑j
                                        ; DATA XREF: _TFormPerforator000002_Model:jpt_47B9C4↑o
                test    edi, edi        ; jumptable 0047B9C4 case 15
                jz      short loc_47BF0E
                cmp     [ebp+var_16], 1
                jnz     short loc_47BED2
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                push    ebp
                call    sub_47B210
                pop     ecx
                jmp     short loc_47BEF8
; ---------------------------------------------------------------------------

loc_47BED2:                             ; CODE XREF: _TFormPerforator000002_Model+840↑j
                push    ebp
                push    ebp
                call    sub_47B18C
                pop     ecx
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                push    ebp
                call    sub_47B18C
                pop     ecx
                mov     ebx, eax
                push    ebp
                call    sub_47B34C
                pop     ecx

loc_47BEF8:                             ; CODE XREF: _TFormPerforator000002_Model+85C↑j
                dec     edi
                mov     eax, [ebp+var_4]
                mov     eax, [eax+424h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47BF58
; ---------------------------------------------------------------------------

loc_47BF0E:                             ; CODE XREF: _TFormPerforator000002_Model+83A↑j
                cmp     [ebp+var_16], 1
                jnz     short loc_47BF29
                push    ebp
                xor     eax, eax
                mov     al, bl
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                jmp     short loc_47BF51
; ---------------------------------------------------------------------------

loc_47BF29:                             ; CODE XREF: _TFormPerforator000002_Model+89E↑j
                push    ebp
                mov     eax, [ebp+var_C]
                call    sub_47B644
                pop     ecx
                test    al, al
                jnz     loc_47C31F
                mov     bl, byte ptr [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+470h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_47BF51:                             ; CODE XREF: _TFormPerforator000002_Model+8B3↑j
                push    ebp
                call    sub_47B210
                pop     ecx

loc_47BF58:                             ; CODE XREF: _TFormPerforator000002_Model+898↑j
                push    ebp
                call    sub_47B378
                pop     ecx

def_47B9C4:                             ; CODE XREF: _TFormPerforator000002_Model+34A↑j
                                        ; _TFormPerforator000002_Model+3B6↑j ...
                cmp     [ebp+var_14], 0 ; jumptable 0047B9C4 default case
                jnz     short loc_47BFC5
                lea     ecx, [ebp+var_68]
                mov     edx, 0Ch
                mov     di, word ptr [ebp+var_C]
                mov     eax, edi
                call    sub_46E350
                push    [ebp+var_68]
                push    offset _str____9.Text
                lea     ecx, [ebp+var_6C]
                mov     edx, 4
                mov     eax, edi
                call    sub_46E3E0
                push    [ebp+var_6C]
                lea     eax, [ebp+var_64]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_64] ; System::AnsiString
                mov     eax, [ebp+var_4]
                mov     eax, [eax+424h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebp+var_4]
                mov     eax, [eax+424h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47C00C
; ---------------------------------------------------------------------------

loc_47BFC5:                             ; CODE XREF: _TFormPerforator000002_Model+8EF↑j
                lea     ecx, [ebp+var_74]
                mov     edx, 0Ch
                mov     eax, edi
                call    sub_46E350
                push    [ebp+var_74]
                push    offset _str____9.Text
                lea     ecx, [ebp+var_78]
                mov     edx, 4
                mov     eax, edi
                call    sub_46E3E0
                push    [ebp+var_78]
                lea     eax, [ebp+var_70]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_70] ; System::AnsiString
                mov     eax, [ebp+var_4]
                mov     eax, [eax+424h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_47C00C:                             ; CODE XREF: _TFormPerforator000002_Model+94F↑j
                lea     ecx, [ebp+var_80]
                mov     edi, ebx
                and     edi, 0FFh
                mov     eax, edi
                mov     edx, 0Ch
                call    sub_46E350
                push    [ebp+var_80]
                push    offset _str____9.Text
                lea     ecx, [ebp+var_84]
                mov     eax, edi
                mov     edx, 4
                call    sub_46E3E0
                push    [ebp+var_84]
                lea     eax, [ebp+var_7C]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_7C] ; System::AnsiString
                mov     eax, [ebp+var_4]
                mov     eax, [eax+460h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, edi
                xor     edx, edx
                mov     dl, [ebp+var_13]
                add     ax, dx
                lea     ecx, [ebp+var_8C]
                mov     edx, 0Ch
                call    sub_46E350
                push    [ebp+var_8C]
                push    offset _str____9.Text
                xor     eax, eax
                mov     al, bl
                xor     edx, edx
                mov     dl, [ebp+var_13]
                add     ax, dx
                lea     ecx, [ebp+var_90]
                mov     edx, 4
                call    sub_46E3E0
                push    [ebp+var_90]
                lea     eax, [ebp+var_88]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_88] ; System::AnsiString
                mov     eax, [ebp+var_4]
                mov     eax, [eax+420h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     ecx, [ebp+var_94]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edx, esi
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     edx, [ebp+var_94] ; System::AnsiString
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3DCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     ecx, [ebp+var_9C]
                mov     edx, 0Ch
                mov     si, word ptr [ebp+var_C]
                mov     eax, esi
                call    sub_46E350
                push    [ebp+var_9C]
                push    offset _str____9.Text
                lea     ecx, [ebp+var_A0]
                mov     edx, 4
                mov     eax, esi
                call    sub_46E3E0
                push    [ebp+var_A0]
                lea     eax, [ebp+var_98]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_98] ; System::AnsiString
                mov     eax, [ebp+var_4]
                mov     eax, [eax+470h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_A4]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+42Ch] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_A4]
                push    eax
                lea     edx, [ebp+var_A8]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3ECh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_A8]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_47C1AB
                mov     eax, [ebp+var_4]
                mov     eax, [eax+42Ch]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47C1BE
; ---------------------------------------------------------------------------

loc_47C1AB:                             ; CODE XREF: _TFormPerforator000002_Model+B20↑j
                mov     eax, [ebp+var_4]
                mov     eax, [eax+42Ch]
                mov     edx, 0FF00000Fh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_47C1BE:                             ; CODE XREF: _TFormPerforator000002_Model+B35↑j
                lea     edx, [ebp+var_AC]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+430h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_AC]
                push    eax
                lea     edx, [ebp+var_B0]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3F0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_B0]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_47C210
                mov     eax, [ebp+var_4]
                mov     eax, [eax+430h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47C223
; ---------------------------------------------------------------------------

loc_47C210:                             ; CODE XREF: _TFormPerforator000002_Model+B85↑j
                mov     eax, [ebp+var_4]
                mov     eax, [eax+430h]
                mov     edx, 0FF00000Fh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_47C223:                             ; CODE XREF: _TFormPerforator000002_Model+B9A↑j
                lea     edx, [ebp+var_B4]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+434h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_B4]
                push    eax
                lea     edx, [ebp+var_B8]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3F4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_B8]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_47C275
                mov     eax, [ebp+var_4]
                mov     eax, [eax+434h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47C288
; ---------------------------------------------------------------------------

loc_47C275:                             ; CODE XREF: _TFormPerforator000002_Model+BEA↑j
                mov     eax, [ebp+var_4]
                mov     eax, [eax+434h]
                mov     edx, 0FF00000Fh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_47C288:                             ; CODE XREF: _TFormPerforator000002_Model+BFF↑j
                lea     edx, [ebp+var_BC]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+438h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_BC]
                push    eax
                lea     edx, [ebp+var_C0]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+3F8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_C0]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_47C2DA
                mov     eax, [ebp+var_4]
                mov     eax, [eax+438h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_47C2ED
; ---------------------------------------------------------------------------

loc_47C2DA:                             ; CODE XREF: _TFormPerforator000002_Model+C4F↑j
                mov     eax, [ebp+var_4]
                mov     eax, [eax+438h]
                mov     edx, 0FF00000Fh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_47C2ED:                             ; CODE XREF: _TFormPerforator000002_Model+C64↑j
                mov     esi, ebx
                and     esi, 0FFh
                mov     edx, esi
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h] ; this
                call    sub_472138
                mov     edx, esi
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h] ; this
                call    sub_472484
                mov     eax, [ebp+var_4]
                mov     byte ptr [eax+4F5h], 1

loc_47C31F:                             ; CODE XREF: _TFormPerforator000002_Model+2C2↑j
                                        ; _TFormPerforator000002_Model+30C↑j ...
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47C37B

loc_47C32C:                             ; CODE XREF: _TFormPerforator000002_Model+D05↓j
                lea     eax, [ebp+var_C0]
                mov     edx, 8
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_A0]
                mov     edx, 10h
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_60]
                mov     edx, 4
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_50]
                mov     edx, 0Ch
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_20]

; __fastcall Dbxmetadatareader::TDBXDataTypeDescription::IsBestMatch(void)
@Dbxmetadatareader@TDBXDataTypeDescription@IsBestMatch$qqrv_0:
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_47C374:                             ; DATA XREF: _TFormPerforator000002_Model+1B↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47C32C
; ---------------------------------------------------------------------------

loc_47C37B:                             ; CODE XREF: _TFormPerforator000002_Model+CFF↑j
                                        ; DATA XREF: _TFormPerforator000002_Model+CB3↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuCutClick` — `TFormPerforator000002` @ `0x47c440`

```asm
_TFormPerforator000002_MenuCutClick proc near
                                        ; CODE XREF: _TFormPerforator000002_SBCutClick↓p
                                        ; _TFormPerforator000002_PopupCutClick↓p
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
                push    offset loc_47C4CE
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46E054
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47C493
                mov     eax, esi        ; this
                call    sub_4711DC
                lea     ecx, [ebp+var_4]
                mov     edx, [ebx+564h]
                mov     eax, [ebx+2F8h]
                call    sub_472664
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_47D550

loc_47C493:                             ; CODE XREF: _TFormPerforator000002_MenuCutClick+2C↑j
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_43C658
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47C4B8
                mov     eax, esi        ; this
                call    @Stdctrls@TCustomEdit@CutToClipboard$qqrv ; Stdctrls::TCustomEdit::CutToClipboard(void)
                mov     eax, ebx        ; this
                call    _TFormPerforator000002_CheckEdit1

loc_47C4B8:                             ; CODE XREF: _TFormPerforator000002_MenuCutClick+68↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47C4D5

loc_47C4C5:                             ; CODE XREF: _TFormPerforator000002_MenuCutClick+93↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47C4CE:                             ; DATA XREF: _TFormPerforator000002_MenuCutClick+C↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47C4C5
; ---------------------------------------------------------------------------

loc_47C4D5:                             ; CODE XREF: _TFormPerforator000002_MenuCutClick+8D↑j
                                        ; DATA XREF: _TFormPerforator000002_MenuCutClick+80↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuCopyClick` — `TFormPerforator000002` @ `0x47c4dc`

```asm
_TFormPerforator000002_MenuCopyClick proc near
                                        ; CODE XREF: _TFormPerforator000002_SBCopyClick↓p
                                        ; _TFormPerforator000002_PopupCopyClick↓p
                                        ; DATA XREF: ...
                push    ebx
                push    esi
                mov     ebx, eax
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46E054
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47C4FE
                mov     eax, esi
                call    sub_470F78

loc_47C4FE:                             ; CODE XREF: _TFormPerforator000002_MenuCopyClick+19↑j
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_43C658
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47C523
                mov     eax, esi        ; this
                call    @Stdctrls@TCustomEdit@CopyToClipboard$qqrv ; Stdctrls::TCustomEdit::CopyToClipboard(void)
                mov     eax, ebx        ; this
                call    _TFormPerforator000002_CheckEdit1

loc_47C523:                             ; CODE XREF: _TFormPerforator000002_MenuCopyClick+37↑j
                pop     esi
                pop     ebx
                retn
```

## `MenuPasteClick` — `TFormPerforator000002` @ `0x47c528`

```asm
_TFormPerforator000002_MenuPasteClick proc near
                                        ; CODE XREF: _TFormPerforator000002_SBPasteClick↓p
                                        ; _TFormPerforator000002_PopupPasteClick↓p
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
                push    offset loc_47C5C5
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46E054
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47C58A
                mov     eax, esi        ; this
                call    sub_4711F0
                mov     eax, [ebx+2F8h]
                call    sub_47212C
                mov     esi, eax
                mov     [ebx+564h], esi
                lea     ecx, [ebp+var_4]
                mov     edx, esi
                mov     eax, [ebx+2F8h]
                call    sub_472664
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_47D550

loc_47C58A:                             ; CODE XREF: _TFormPerforator000002_MenuPasteClick+2C↑j
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_43C658
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47C5AF
                mov     eax, esi        ; this
                call    @Stdctrls@TCustomEdit@PasteFromClipboard$qqrv ; Stdctrls::TCustomEdit::PasteFromClipboard(void)
                mov     eax, ebx        ; this
                call    _TFormPerforator000002_CheckEdit1

loc_47C5AF:                             ; CODE XREF: _TFormPerforator000002_MenuPasteClick+77↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47C5CC

loc_47C5BC:                             ; CODE XREF: _TFormPerforator000002_MenuPasteClick+A2↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47C5C5:                             ; DATA XREF: _TFormPerforator000002_MenuPasteClick+C↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47C5BC
; ---------------------------------------------------------------------------

loc_47C5CC:                             ; CODE XREF: _TFormPerforator000002_MenuPasteClick+9C↑j
                                        ; DATA XREF: _TFormPerforator000002_MenuPasteClick+8F↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuClearClick` — `TFormPerforator000002` @ `0x47c5d4`

```asm
_TFormPerforator000002_MenuClearClick proc near
                                        ; CODE XREF: _TFormPerforator000002_SBClearClick↓p
                                        ; _TFormPerforator000002_PopupClearClick↓p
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
                push    offset loc_47C689
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46E054
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47C627
                mov     eax, esi        ; this
                call    sub_470AF4
                lea     ecx, [ebp+var_4]
                mov     edx, [ebx+564h]
                mov     eax, [ebx+2F8h]
                call    sub_472664
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_47D550

loc_47C627:                             ; CODE XREF: _TFormPerforator000002_MenuClearClick+2C↑j
                mov     eax, [ebx+220h]
                mov     edx, off_43C658
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47C673
                mov     eax, [ebx+4ACh]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                test    eax, eax
                jnz     short loc_47C661
                mov     edx, 1
                mov     eax, [ebx+4ACh]
                mov     ecx, [eax]
                call    dword ptr [ecx+0D8h]

loc_47C661:                             ; CODE XREF: _TFormPerforator000002_MenuClearClick+78↑j
                mov     eax, [ebx+220h] ; this
                call    @Stdctrls@TCustomEdit@ClearSelection$qqrv ; Stdctrls::TCustomEdit::ClearSelection(void)
                mov     eax, ebx        ; this
                call    _TFormPerforator000002_CheckEdit1

loc_47C673:                             ; CODE XREF: _TFormPerforator000002_MenuClearClick+66↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47C690

loc_47C680:                             ; CODE XREF: _TFormPerforator000002_MenuClearClick+BA↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47C689:                             ; DATA XREF: _TFormPerforator000002_MenuClearClick+C↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47C680
; ---------------------------------------------------------------------------

loc_47C690:                             ; CODE XREF: _TFormPerforator000002_MenuClearClick+B4↑j
                                        ; DATA XREF: _TFormPerforator000002_MenuClearClick+A7↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuDelLineClick` — `TFormPerforator000002` @ `0x47c698`

```asm
_TFormPerforator000002_MenuDelLineClick proc near ; DATA XREF: CODE:00477E01↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                push    esi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47C701
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46E054
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47C6EB
                mov     eax, esi        ; this
                call    sub_4714D8
                lea     ecx, [ebp+var_4]
                mov     edx, [ebx+564h]
                mov     eax, [ebx+2F8h]
                call    sub_472664
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_47D550

loc_47C6EB:                             ; CODE XREF: _TFormPerforator000002_MenuDelLineClick+2C↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47C708

loc_47C6F8:                             ; CODE XREF: _TFormPerforator000002_MenuDelLineClick+6E↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47C701:                             ; DATA XREF: _TFormPerforator000002_MenuDelLineClick+C↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47C6F8
; ---------------------------------------------------------------------------

loc_47C708:                             ; CODE XREF: _TFormPerforator000002_MenuDelLineClick+68↑j
                                        ; DATA XREF: _TFormPerforator000002_MenuDelLineClick+5B↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuInsLineClick` — `TFormPerforator000002` @ `0x47c710`

```asm
_TFormPerforator000002_MenuInsLineClick proc near ; DATA XREF: CODE:00477E18↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                push    esi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47C779
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46E054
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47C763
                mov     eax, esi        ; this
                call    sub_471748
                lea     ecx, [ebp+var_4]
                mov     edx, [ebx+564h]
                mov     eax, [ebx+2F8h]
                call    sub_472664
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_47D550

loc_47C763:                             ; CODE XREF: _TFormPerforator000002_MenuInsLineClick+2C↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47C780

loc_47C770:                             ; CODE XREF: _TFormPerforator000002_MenuInsLineClick+6E↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47C779:                             ; DATA XREF: _TFormPerforator000002_MenuInsLineClick+C↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47C770
; ---------------------------------------------------------------------------

loc_47C780:                             ; CODE XREF: _TFormPerforator000002_MenuInsLineClick+68↑j
                                        ; DATA XREF: _TFormPerforator000002_MenuInsLineClick+5B↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuSetBreakpointClick` — `TFormPerforator000002` @ `0x47c788`

```asm
_TFormPerforator000002_MenuSetBreakpointClick proc near
                                        ; CODE XREF: _TFormPerforator000002_SBBreakPointClick↓p
                                        ; DATA XREF: CODE:00477E2F↑o
                mov     eax, [eax+2F8h] ; this
                call    sub_47230C
                retn
```

## `MenuExecMPClick` — `TFormPerforator000002` @ `0x47c794`

```asm
_TFormPerforator000002_MenuExecMPClick proc near
                                        ; CODE XREF: _TFormPerforator000002_SBPlayClick↓p
                                        ; DATA XREF: CODE:00477E4C↑o
                push    ebx
                mov     ebx, eax
                mov     eax, [ebx+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]
                xor     edx, edx        ; bool
                mov     eax, [ebx+304h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+308h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+490h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+334h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+380h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+3ACh] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+388h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+318h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+324h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+338h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+3B4h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1
                mov     eax, [ebx+3D0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+350h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+354h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+358h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+360h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+36Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3C8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3CCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+47Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+4E4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+4E0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+478h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     eax, [ebx+35Ch]
                mov     eax, [eax+208h] ; this
                mov     edx, 1          ; int
                call    sub_4386CC
                mov     edx, offset _str_________________22.Text
                call    unknown_libname_617 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                xor     edx, edx        ; bool
                mov     eax, [ebx+4B4h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+4B8h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+4BCh] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+4C0h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     byte ptr [ebx+4F5h], 1
                mov     dl, 1
                mov     eax, [ebx+3B0h]
                call    unknown_libname_546 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     ebx
                retn
```

## `Timer1Timer` — `TFormPerforator000002` @ `0x47c96c`

```asm
_TFormPerforator000002_Timer1Timer proc near ; DATA XREF: CODE:00477E62↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                cmp     byte ptr [ebx+4F5h], 0
                jz      short loc_47C9AE
                mov     edx, esi
                mov     eax, ebx
                call    _TFormPerforator000002_MenuExecMKAndStepClick
                mov     eax, [ebx+2F8h]
                call    sub_472518
                mov     edx, [ebx+2F8h]
                cmp     eax, 0FFh
                ja      short loc_47C9A3
                bt      [edx+88Ch], eax

loc_47C9A3:                             ; CODE XREF: _TFormPerforator000002_Timer1Timer+2E↑j
                jnb     short loc_47C9AE
                mov     edx, esi
                mov     eax, ebx
                call    _TFormPerforator000002_MenuProgramResetClick

loc_47C9AE:                             ; CODE XREF: _TFormPerforator000002_Timer1Timer+D↑j
                                        ; _TFormPerforator000002_Timer1Timer:loc_47C9A3↑j
                pop     esi
                pop     ebx
                retn
```

## `MenuProgramResetClick` — `TFormPerforator000002` @ `0x47c9b4`

```asm
_TFormPerforator000002_MenuProgramResetClick proc near ; CODE XREF: sub_47B498+F↑p
                                        ; _TFormPerforator000002_Model+2A5↑p ...
                push    ebx
                push    esi
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+3B0h]
                call    unknown_libname_546 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+308h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+490h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+334h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+380h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+3ACh] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+388h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+318h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+4C0h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+324h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+338h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+3B4h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx
                mov     eax, [ebx+3D0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+350h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+358h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+3C8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+3CCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+47Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+4E4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+4E0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+478h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46E054
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47CB01
                mov     eax, esi
                call    sub_472520

loc_47CB01:                             ; CODE XREF: _TFormPerforator000002_MenuProgramResetClick+144↑j
                mov     byte ptr [ebx+4F5h], 1
                mov     eax, [ebx+35Ch]
                mov     eax, [eax+208h] ; this
                mov     edx, 1          ; int
                call    sub_4386CC
                mov     edx, offset _str_________________23.Text
                call    unknown_libname_617 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     esi
                pop     ebx
                retn
```

## `MenuHiSpeedClick` — `TFormPerforator000002` @ `0x47cb4c`

```asm
_TFormPerforator000002_MenuHiSpeedClick proc near ; DATA XREF: CODE:00477E90↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                mov     eax, esi
                mov     edx, off_45B994
                call    @System@@AsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ AsClass(System::TObject *,System::TMetaClass *)
                mov     dl, 1           ; bool
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     eax, [ebx+35Ch]
                mov     eax, [eax+208h] ; this
                mov     edx, 2          ; int
                call    sub_4386CC
                mov     edx, offset _str__________1.Text
                call    unknown_libname_617 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     edx, 64h ; 'd'
                mov     eax, [ebx+3B0h]
                call    unknown_libname_547 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     esi
                pop     ebx
                retn
```

## `MenuMedSpeedClick` — `TFormPerforator000002` @ `0x47cbb0`

```asm
_TFormPerforator000002_MenuMedSpeedClick proc near ; DATA XREF: CODE:00477EA7↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                mov     eax, esi
                mov     edx, off_45B994
                call    @System@@AsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ AsClass(System::TObject *,System::TMetaClass *)
                mov     dl, 1           ; bool
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     eax, [ebx+35Ch]
                mov     eax, [eax+208h] ; this
                mov     edx, 2          ; int
                call    sub_4386CC
                mov     edx, offset _str__________2_0.Text
                call    unknown_libname_617 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     edx, 1F4h
                mov     eax, [ebx+3B0h]
                call    unknown_libname_547 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     esi
                pop     ebx
                retn
```

## `MenuLoSpeedClick` — `TFormPerforator000002` @ `0x47cc14`

```asm
_TFormPerforator000002_MenuLoSpeedClick proc near ; DATA XREF: CODE:00477EBF↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                mov     eax, esi
                mov     edx, off_45B994
                call    @System@@AsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ AsClass(System::TObject *,System::TMetaClass *)
                mov     dl, 1           ; bool
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     eax, [ebx+35Ch]
                mov     eax, [eax+208h] ; this
                mov     edx, 2          ; int
                call    sub_4386CC
                mov     edx, offset _str__________3.Text
                call    unknown_libname_617 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     edx, 3E8h
                mov     eax, [ebx+3B0h]
                call    unknown_libname_547 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     esi
                pop     ebx
                retn
```

## `SBOpenClick` — `TFormPerforator000002` @ `0x47cc78`

```asm
_TFormPerforator000002_SBOpenClick proc near ; DATA XREF: CODE:00477ED6↑o
                call    _TFormPerforator000002_MenuOpenClick
                retn
```

## `SBSaveClick` — `TFormPerforator000002` @ `0x47cc80`

```asm
_TFormPerforator000002_SBSaveClick proc near ; DATA XREF: CODE:00477EE8↑o
                call    _TFormPerforator000002_MenuSaveClick
                retn
```

## `SBCopyClick` — `TFormPerforator000002` @ `0x47cc88`

```asm
_TFormPerforator000002_SBCopyClick proc near ; DATA XREF: CODE:00477EFA↑o
                call    _TFormPerforator000002_MenuCopyClick
                retn
```

## `SBPasteClick` — `TFormPerforator000002` @ `0x47cc90`

```asm
_TFormPerforator000002_SBPasteClick proc near ; DATA XREF: CODE:00477F0C↑o
                call    _TFormPerforator000002_MenuPasteClick
                retn
```

## `SBCutClick` — `TFormPerforator000002` @ `0x47cc98`

```asm
_TFormPerforator000002_SBCutClick proc near ; DATA XREF: CODE:00477F1F↑o
                call    _TFormPerforator000002_MenuCutClick
                retn
```

## `SBClearClick` — `TFormPerforator000002` @ `0x47cca0`

```asm
_TFormPerforator000002_SBClearClick proc near ; DATA XREF: CODE:00477F30↑o
                call    _TFormPerforator000002_MenuClearClick
                retn
```

## `SBPlayClick` — `TFormPerforator000002` @ `0x47cca8`

```asm
_TFormPerforator000002_SBPlayClick proc near ; DATA XREF: CODE:00477F43↑o
                call    _TFormPerforator000002_MenuExecMPClick
                retn
```

## `SBStepClick` — `TFormPerforator000002` @ `0x47ccb0`

```asm
_TFormPerforator000002_SBStepClick proc near ; DATA XREF: CODE:00477F55↑o
                call    _TFormPerforator000002_MenuExecMKAndStepClick
                retn
```

## `SBPauseClick` — `TFormPerforator000002` @ `0x47ccb8`

```asm
_TFormPerforator000002_SBPauseClick proc near ; DATA XREF: CODE:00477F67↑o
                call    _TFormPerforator000002_MenuProgramResetClick
                retn
```

## `SBBreakPointClick` — `TFormPerforator000002` @ `0x47ccc0`

```asm
_TFormPerforator000002_SBBreakPointClick proc near ; DATA XREF: CODE:00477F90↑o
                call    _TFormPerforator000002_MenuSetBreakpointClick
                retn
```

## `MKMemo1DblClick` — `TFormPerforator000002` @ `0x47ccc8`

```asm
_TFormPerforator000002_MKMemo1DblClick proc near
                                        ; CODE XREF: _TFormPerforator000002_SwitchModeClick↓p
                                        ; DATA XREF: CODE:00477F7A↑o
                mov     ecx, [eax+3B0h]
                cmp     byte ptr [ecx+40h], 0
                jnz     short locret_47CCEC
                mov     ecx, [eax+370h]
                cmp     byte ptr [ecx+57h], 0
                jz      short loc_47CCE7
                call    _TFormPerforator000002_MenuEnterMKClick
                jmp     short locret_47CCEC
; ---------------------------------------------------------------------------

loc_47CCE7:                             ; CODE XREF: _TFormPerforator000002_MKMemo1DblClick+16↑j
                call    _TFormPerforator000002_MenuExecMKClick

locret_47CCEC:                          ; CODE XREF: _TFormPerforator000002_MKMemo1DblClick+A↑j
                                        ; _TFormPerforator000002_MKMemo1DblClick+1D↑j
                retn
```

## `SwitchModeClick` — `TFormPerforator000002` @ `0x47ccf0`

```asm
_TFormPerforator000002_SwitchModeClick proc near ; DATA XREF: CODE:00477FA8↑o
                call    _TFormPerforator000002_MKMemo1DblClick
                retn
```

## `FormResize` — `TFormPerforator000002` @ `0x47ccf8`

```asm
_TFormPerforator000002_FormResize proc near ; DATA XREF: CODE:00477FBE↑o
                push    ebx
                mov     ebx, eax
                mov     eax, [ebx+370h]
                cmp     byte ptr [eax+57h], 0
                jz      short loc_47CD31
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 19Ch
                mov     eax, 14h
                call    sub_46E204
                mov     edx, eax        ; int
                mov     cl, 2
                mov     eax, [ebx+2F8h] ; this
                call    sub_46EA3C
                jmp     short loc_47CD4D
; ---------------------------------------------------------------------------

loc_47CD31:                             ; CODE XREF: _TFormPerforator000002_FormResize+D↑j
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 82h        ; int
                mov     cl, 2
                mov     eax, [ebx+2F8h] ; this
                call    sub_46EA3C

loc_47CD4D:                             ; CODE XREF: _TFormPerforator000002_FormResize+37↑j
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+4ACh] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+4ACh]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+494h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+494h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+370h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                pop     ebx
                retn
```

## `MenuReportClick` — `TFormPerforator000002` @ `0x47cd94`

```asm
_TFormPerforator000002_MenuReportClick proc near ; DATA XREF: CODE:00477FCF↑o
                push    ebp
                mov     ebp, esp
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47CDC2
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     edx, esi
                mov     eax, ebx
                call    _TFormPerforator000002_Action1Execute
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47CDC9

loc_47CDC1:                             ; CODE XREF: _TFormPerforator000002_MenuReportClick+33↓j
                retn
; ---------------------------------------------------------------------------

loc_47CDC2:                             ; DATA XREF: _TFormPerforator000002_MenuReportClick+C↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47CDC1
; ---------------------------------------------------------------------------

loc_47CDC9:                             ; CODE XREF: _TFormPerforator000002_MenuReportClick:loc_47CDC1↑j
                                        ; DATA XREF: _TFormPerforator000002_MenuReportClick+28↑o
                pop     esi
                pop     ebx
                pop     ebp
                retn
```

## `PopupCutClick` — `TFormPerforator000002` @ `0x47cee4`

```asm
_TFormPerforator000002_PopupCutClick proc near ; DATA XREF: CODE:00478063↑o
                call    _TFormPerforator000002_MenuCutClick
                retn
```

## `PopupCopyClick` — `TFormPerforator000002` @ `0x47ceec`

```asm
_TFormPerforator000002_PopupCopyClick proc near ; DATA XREF: CODE:00478077↑o
                call    _TFormPerforator000002_MenuCopyClick
                retn
```

## `PopupPasteClick` — `TFormPerforator000002` @ `0x47cef4`

```asm
_TFormPerforator000002_PopupPasteClick proc near ; DATA XREF: CODE:0047808C↑o
                call    _TFormPerforator000002_MenuPasteClick
                retn
```

## `PopupClearClick` — `TFormPerforator000002` @ `0x47cefc`

```asm
_TFormPerforator000002_PopupClearClick proc near ; DATA XREF: CODE:004780A2↑o
                call    _TFormPerforator000002_MenuClearClick
                retn
```

## `CheckEdit1` — `TFormPerforator000002` @ `0x47cf04`

```asm
_TFormPerforator000002_CheckEdit1 proc near
                                        ; CODE XREF: _TFormPerforator000002_MenuResetClick+48C↑p
                                        ; _TFormPerforator000002_MenuCutClick+73↑p ...
                push    ebx
                push    esi
                mov     ebx, eax
                mov     esi, [ebx+4ACh]
                cmp     esi, [ebx+220h]
                jnz     loc_47CFA3
                mov     eax, esi
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                test    eax, eax
                jz      short loc_47CF40
                push    0               ; lParam
                push    0               ; wParam
                push    3E8h            ; Msg
                mov     eax, ebx        ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hWnd
                call    SendMessageA
                jmp     short loc_47CF56
; ---------------------------------------------------------------------------

loc_47CF40:                             ; CODE XREF: _TFormPerforator000002_CheckEdit1+22↑j
                push    0               ; lParam
                push    0               ; wParam
                push    3E9h            ; Msg
                mov     eax, ebx        ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hWnd
                call    SendMessageA

loc_47CF56:                             ; CODE XREF: _TFormPerforator000002_CheckEdit1+3A↑j
                call    sub_432150
                mov     dx, 1           ; unsigned __int16
                call    @Clipbrd@TClipboard@HasFormat$qqrus ; Clipbrd::TClipboard::HasFormat(ushort)
                test    al, al
                jz      short loc_47CF80
                push    0               ; lParam
                push    0               ; wParam
                push    3EAh            ; Msg
                mov     eax, ebx        ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hWnd
                call    SendMessageA
                jmp     short loc_47CF96
; ---------------------------------------------------------------------------

loc_47CF80:                             ; CODE XREF: _TFormPerforator000002_CheckEdit1+62↑j
                push    0               ; lParam
                push    0               ; wParam
                push    3EBh            ; Msg
                mov     eax, ebx        ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hWnd
                call    SendMessageA

loc_47CF96:                             ; CODE XREF: _TFormPerforator000002_CheckEdit1+7A↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+398h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)

loc_47CFA3:                             ; CODE XREF: _TFormPerforator000002_CheckEdit1+10↑j
                pop     esi
                pop     ebx
                retn
```

## `Edit1Enter` — `TFormPerforator000002` @ `0x47cfa8`

```asm
_TFormPerforator000002_Edit1Enter proc near ; DATA XREF: CODE:00477FE5↑o
                push    ebx
                push    esi
                mov     ebx, eax
                mov     eax, [ebx+2F8h]
                call    sub_47212C
                mov     esi, eax
                mov     [ebx+504h], esi
                mov     [ebx+564h], esi
                mov     eax, [ebx+504h]
                mov     [ebx+508h], eax
                mov     edx, [ebx+504h]
                mov     eax, [ebx+2F8h] ; this
                call    sub_472628
                mov     eax, ebx        ; this
                call    _TFormPerforator000002_CheckEdit1
                xor     edx, edx        ; bool
                mov     eax, [ebx+3A0h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+3A4h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                pop     esi
                pop     ebx
                retn
```

## `Edit1KeyUp` — `TFormPerforator000002` @ `0x47d008`

_Функция схлопнута в листинге._

## `Edit1MouseDown` — `TFormPerforator000002` @ `0x47d014`

```asm
_TFormPerforator000002_Edit1MouseDown proc near ; DATA XREF: CODE:0047802A↑o
                push    ebp
                mov     ebp, esp
                call    _TFormPerforator000002_CheckEdit1
                pop     ebp
                retn    0Ch
```

## `Edit1MouseUp` — `TFormPerforator000002` @ `0x47d020`

```asm
_TFormPerforator000002_Edit1MouseUp proc near ; DATA XREF: CODE:0047803F↑o
                push    ebp
                mov     ebp, esp
                call    _TFormPerforator000002_CheckEdit1
                pop     ebp
                retn    0Ch
```

## `Edit1KeyDown` — `TFormPerforator000002` @ `0x47d178`

```asm
_TFormPerforator000002_Edit1KeyDown proc near ; DATA XREF: CODE:00478006↑o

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
                push    offset loc_47D499
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                movzx   eax, word ptr [ecx]
                add     eax, 0FFFFFFDFh ; switch 8 cases
                cmp     eax, 7
                ja      def_47D1AB      ; jumptable 0047D1AB default case, cases 37,39
                jmp     jpt_47D1AB[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_47D1AB      dd offset loc_47D279    ; DATA XREF: _TFormPerforator000002_Edit1KeyDown+33↑r
                dd offset loc_47D321    ; jump table for switch statement
                dd offset loc_47D428
                dd offset loc_47D3DA
                dd offset def_47D1AB
                dd offset loc_47D1D2
                dd offset def_47D1AB
                dd offset loc_47D221
; ---------------------------------------------------------------------------

loc_47D1D2:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000002_Edit1KeyDown:jpt_47D1AB↑o
                mov     word ptr [ecx], 0 ; jumptable 0047D1AB case 38
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+504h]
                test    ebx, ebx
                jle     def_47D1AB      ; jumptable 0047D1AB default case, cases 37,39
                lea     edx, [ebp+var_8]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+4ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_8]
                mov     edx, ebx
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                call    sub_4726BC
                mov     eax, [ebp+var_4]
                dec     dword ptr [eax+504h]
                push    ebp
                call    sub_47D0D0
                pop     ecx
                jmp     def_47D1AB      ; jumptable 0047D1AB default case, cases 37,39
; ---------------------------------------------------------------------------

loc_47D221:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000002_Edit1KeyDown:jpt_47D1AB↑o
                mov     word ptr [ecx], 0 ; jumptable 0047D1AB case 40
                mov     eax, [ebp+var_4]
                mov     esi, [eax+504h]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+2F8h]
                mov     eax, [ebx+8ACh]
                dec     eax
                cmp     esi, eax
                jge     def_47D1AB      ; jumptable 0047D1AB default case, cases 37,39
                lea     edx, [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+4ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_C]
                mov     edx, esi
                mov     eax, ebx
                call    sub_4726BC
                mov     eax, [ebp+var_4]
                inc     dword ptr [eax+504h]
                push    ebp
                call    sub_47D0D0
                pop     ecx
                jmp     def_47D1AB      ; jumptable 0047D1AB default case, cases 37,39
; ---------------------------------------------------------------------------

loc_47D279:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000002_Edit1KeyDown:jpt_47D1AB↑o
                mov     word ptr [ecx], 0 ; jumptable 0047D1AB case 33
                lea     edx, [ebp+var_10]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+4ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_10]
                mov     eax, [ebp+var_4]
                mov     edx, [eax+504h]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                call    sub_4726BC
                test    [ebp+arg_0], 4
                jz      short loc_47D2BC
                mov     eax, [ebp+var_4]
                xor     edx, edx
                mov     [eax+504h], edx
                jmp     short loc_47D315
; ---------------------------------------------------------------------------

loc_47D2BC:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+135↑j
                mov     eax, [ebp+var_4]
                mov     edx, [eax+504h]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                movsx   eax, word ptr [eax+8B4h]
                sub     edx, eax
                xor     eax, eax
                call    sub_46E204
                mov     edx, [ebp+var_4]
                mov     [edx+504h], eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                movsx   eax, word ptr [eax+8B4h]
                neg     eax
                push    eax             ; lParam
                push    0               ; wParam
                push    0B6h            ; Msg
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h] ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hWnd
                call    SendMessageA

loc_47D315:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+142↑j
                push    ebp
                call    sub_47D0D0
                pop     ecx
                jmp     def_47D1AB      ; jumptable 0047D1AB default case, cases 37,39
; ---------------------------------------------------------------------------

loc_47D321:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000002_Edit1KeyDown:jpt_47D1AB↑o
                mov     word ptr [ecx], 0 ; jumptable 0047D1AB case 34
                lea     edx, [ebp+var_14]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+4ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_14]
                mov     eax, [ebp+var_4]
                mov     edx, [eax+504h]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                call    sub_4726BC
                test    [ebp+arg_0], 4
                jz      short loc_47D372
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+8ACh]
                dec     eax
                mov     edx, [ebp+var_4]
                mov     [edx+504h], eax
                jmp     short loc_47D3CE
; ---------------------------------------------------------------------------

loc_47D372:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+1DD↑j
                mov     eax, [ebp+var_4]
                mov     edx, [eax+504h]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+2F8h]
                movsx   eax, word ptr [ebx+8B4h]
                add     edx, eax
                mov     eax, [ebx+8ACh]
                dec     eax
                call    sub_46E1FC
                mov     edx, [ebp+var_4]
                mov     [edx+504h], eax
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                movsx   eax, word ptr [eax+8B4h]
                push    eax             ; lParam
                push    0               ; wParam
                push    0B6h            ; Msg
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h] ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hWnd
                call    SendMessageA

loc_47D3CE:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+1F8↑j
                push    ebp
                call    sub_47D0D0
                pop     ecx
                jmp     def_47D1AB      ; jumptable 0047D1AB default case, cases 37,39
; ---------------------------------------------------------------------------

loc_47D3DA:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000002_Edit1KeyDown:jpt_47D1AB↑o
                test    [ebp+arg_0], 4  ; jumptable 0047D1AB case 36
                jz      def_47D1AB      ; jumptable 0047D1AB default case, cases 37,39
                mov     word ptr [ecx], 0
                lea     edx, [ebp+var_18]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+4ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_18]
                mov     eax, [ebp+var_4]
                mov     edx, [eax+504h]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                call    sub_4726BC
                mov     eax, [ebp+var_4]
                xor     edx, edx
                mov     [eax+504h], edx
                push    ebp
                call    sub_47D0D0
                pop     ecx
                jmp     short def_47D1AB ; jumptable 0047D1AB default case, cases 37,39
; ---------------------------------------------------------------------------

loc_47D428:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000002_Edit1KeyDown:jpt_47D1AB↑o
                test    [ebp+arg_0], 4  ; jumptable 0047D1AB case 35
                jz      short def_47D1AB ; jumptable 0047D1AB default case, cases 37,39
                mov     word ptr [ecx], 0
                lea     edx, [ebp+var_1C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+4ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_1C]
                mov     eax, [ebp+var_4]
                mov     edx, [eax+504h]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                call    sub_4726BC
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+8ACh]
                dec     eax
                mov     edx, [ebp+var_4]
                mov     [edx+504h], eax
                push    ebp
                call    sub_47D0D0
                pop     ecx

def_47D1AB:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+2D↑j
                                        ; _TFormPerforator000002_Edit1KeyDown+33↑j ...
                xor     eax, eax        ; jumptable 0047D1AB default case, cases 37,39
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47D4A0

loc_47D48B:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+326↓j
                lea     eax, [ebp+var_1C]

; __fastcall Ibdatabaseinfo::TIBDatabaseInfo::GetWrites(void)
@Ibdatabaseinfo@TIBDatabaseInfo@GetWrites$qqrv:
                mov     edx, 6
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_47D499:                             ; DATA XREF: _TFormPerforator000002_Edit1KeyDown+19↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47D48B
; ---------------------------------------------------------------------------

loc_47D4A0:                             ; CODE XREF: _TFormPerforator000002_Edit1KeyDown+320↑j
                                        ; DATA XREF: _TFormPerforator000002_Edit1KeyDown+30E↑o
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn    4
```

## `Edit1Exit` — `TFormPerforator000002` @ `0x47d4a8`

```asm
_TFormPerforator000002_Edit1Exit proc near ; DATA XREF: CODE:00477FF6↑o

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
                push    offset loc_47D544
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_4]
                mov     eax, [ebx+4ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_4]
                mov     edx, [ebx+504h]
                mov     eax, [ebx+2F8h]
                call    sub_4726BC
                lea     ecx, [ebp+var_8]
                mov     edx, [ebx+508h]
                mov     eax, [ebx+2F8h]
                call    sub_472664
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_47D550
                mov     eax, [ebx+508h]
                mov     [ebx+564h], eax
                mov     dl, 1           ; bool
                mov     eax, [ebx+3A0h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+3A4h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47D54B

loc_47D533:                             ; CODE XREF: _TFormPerforator000002_Edit1Exit+A1↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47D544:                             ; DATA XREF: _TFormPerforator000002_Edit1Exit+D↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47D533
; ---------------------------------------------------------------------------

loc_47D54B:                             ; CODE XREF: _TFormPerforator000002_Edit1Exit+9B↑j
                                        ; DATA XREF: _TFormPerforator000002_Edit1Exit+86↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `HeaderControl2SectionClick` — `TFormPerforator000002` @ `0x47d5a0`

```asm
_TFormPerforator000002_HeaderControl2SectionClick proc near
                                        ; DATA XREF: CODE:004780B8↑o

var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                add     esp, 0FFFFFFF4h
                push    ebx
                push    esi
                push    edi
                xor     ebx, ebx
                mov     [ebp+var_4], ebx
                mov     edi, ecx
                mov     esi, edx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47DA80
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                xor     edx, edx        ; int
                mov     eax, [ebx+4D0h] ; this
                call    @Stdctrls@TCustomListBox@SetColumns$qqri ; Stdctrls::TCustomListBox::SetColumns(int)
                xor     edx, edx        ; bool
                mov     eax, [ebx+4D4h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     eax, [ebx+4D0h]
                mov     edx, [eax]
                call    dword ptr [edx+0D8h]
                mov     eax, [ebx+368h]
                mov     eax, [eax+0Ch]
                mov     [ebp+var_C], eax
                mov     edi, [edi+8]
                mov     eax, [ebx+368h]
                mov     eax, [eax+208h] ; this
                mov     edx, edi        ; int
                call    sub_439724
                call    @Comctrls@THeaderSection@GetLeft$qqrv ; Comctrls::THeaderSection::GetLeft(void)
                mov     edx, [ebx+368h]
                add     eax, [edx+40h]
                push    eax
                mov     eax, [ebx+368h]
                mov     eax, [eax+208h] ; this
                mov     edx, edi        ; int
                call    sub_439724
                pop     edx
                add     edx, [eax+10h]
                sub     edx, 1Eh        ; int
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     eax, edi
                dec     eax
                jz      short loc_47D664
                dec     eax
                jz      loc_47D6D5
                dec     eax
                sub     eax, 2
                jb      loc_47D87B
                sub     eax, 8
                jb      loc_47D976
                jmp     loc_47D9D7
; ---------------------------------------------------------------------------

loc_47D664:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2SectionClick+A3↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_8], 1
                mov     edx, offset _str___________.Text ; System::AnsiString
                mov     eax, [ebx+4C8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_________.Text ; System::AnsiString
                mov     eax, [ebx+4CCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+4D4h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     eax, [ebx+4D4h]
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]
                xor     edx, edx        ; bool
                mov     eax, [ebx+4D0h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, 5Ah ; 'Z'  ; int
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                jmp     loc_47D9D7
; ---------------------------------------------------------------------------

loc_47D6D5:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2SectionClick+A6↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+4D0h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_8], 2
                mov     edx, offset _str_________________24.Text ; System::AnsiString
                mov     eax, [ebx+4C8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_________________25.Text ; System::AnsiString
                mov     eax, [ebx+4CCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     ecx, esi
                mov     edx, offset _str_0______JZ______.Text ; str_0______JZ____
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_1______CJS_____.Text ; str_1______CJS___
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_2______JMAP____.Text ; str_2______JMAP__
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_3______CJP_____.Text ; str_3______CJP___
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_4______PUSH____.Text ; str_4______PUSH__
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_5______JSRP____.Text ; str_5______JSRP__
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_6______CJV_____.Text ; str_6______CJV___
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_7______JRP_____.Text ; str_7______JRP___
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_8______RFCT____.Text ; str_8______RFCT__
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_9______RPCT____.Text ; str_9______RPCT__
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_A______CRPN____.Text ; str_A______CRPN__
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_B______CJPP____.Text ; str_B______CJPP__
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_C______LDCT____.Text ; str_C______LDCT__
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_D______LOOP____.Text ; str_D______LOOP__
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_E______CONT____.Text ; str_E______CONT__
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str_F______TWB_____.Text ; str_F______TWB___
                mov     eax, [ebx+4D0h]
                mov     esi, [eax]
                call    dword ptr [esi+0D4h]
                mov     edx, 163h       ; int
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                jmp     loc_47D9D7
; ---------------------------------------------------------------------------

loc_47D87B:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2SectionClick+B0↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+4D0h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_8], 3
                mov     edx, offset _str_________________26.Text ; System::AnsiString
                mov     eax, [ebx+4C8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_A1_A0___U______.Text ; System::AnsiString
                mov     eax, [ebx+4CCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     ecx, esi
                mov     edx, offset _str___0___0____0___.Text
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str___0___0____1___.Text
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str___0___1____0___.Text
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str___0___1____1___.Text
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str___1___0____0___.Text
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str___1___0____1___.Text
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str___1___1____0___.Text
                mov     eax, [ebx+4D0h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, esi
                mov     edx, offset _str___1___1____1___.Text
                mov     eax, [ebx+4D0h]
                mov     esi, [eax]
                call    dword ptr [esi+0D4h]
                mov     edx, 78h ; 'x'  ; int
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                jmp     short loc_47D9D7
; ---------------------------------------------------------------------------

loc_47D976:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2SectionClick+B9↑j
                xor     edx, edx        ; bool
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                cmp     [ebp+var_C], 0
                jnz     short loc_47D99F
                mov     [ebp+var_C], 1
                lea     eax, [ebp+var_4]
                mov     edx, offset _str_1_11.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short loc_47D9B1
; ---------------------------------------------------------------------------

loc_47D99F:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2SectionClick+3E7↑j
                xor     eax, eax
                mov     [ebp+var_C], eax
                lea     eax, [ebp+var_4]
                mov     edx, offset _str_0_12.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)

loc_47D9B1:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2SectionClick+3FD↑j
                dec     edi
                mov     [ebp+var_8], edi
                lea     edx, [ebp+var_4]
                mov     eax, ds:dword_483DC0
                mov     eax, [eax+2F8h] ; this
                mov     ecx, [ebp+var_8]
                call    sub_4719B4
                mov     eax, [ebx+368h]
                mov     edx, [ebp+var_C]
                mov     [eax+0Ch], edx

loc_47D9D7:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2SectionClick+BF↑j
                                        ; _TFormPerforator000002_HeaderControl2SectionClick+130↑j ...
                mov     eax, [ebx+4D0h]
                mov     edx, [ebp+var_8]
                mov     [eax+0Ch], edx
                xor     edx, edx
                mov     ecx, [eax]
                call    dword ptr [ecx+0D0h]
                mov     esi, [ebx+4D0h]
                cmp     dword ptr [esi+22Ch], 0
                jz      short loc_47DA14
                mov     eax, esi        ; this
                call    @Stdctrls@TCustomListBox@GetItemHeight$qqrv ; Stdctrls::TCustomListBox::GetItemHeight(void)
                mov     edx, eax
                shl     edx, 3
                add     edx, 5          ; int
                mov     eax, esi        ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                jmp     short loc_47DA3D
; ---------------------------------------------------------------------------

loc_47DA14:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2SectionClick+45A↑j
                mov     eax, [ebx+4D0h]
                mov     eax, [eax+218h]
                mov     edx, [eax]
                call    dword ptr [edx+14h]
                mov     edi, eax
                mov     eax, esi        ; this
                call    @Stdctrls@TCustomListBox@GetItemHeight$qqrv ; Stdctrls::TCustomListBox::GetItemHeight(void)
                imul    edi, eax
                mov     edx, edi
                add     edx, 5          ; int
                mov     eax, esi        ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)

loc_47DA3D:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2SectionClick+472↑j
                mov     eax, [ebx+4D0h]
                mov     edx, [eax+4Ch]
                add     edx, 1Eh        ; int
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                cmp     [ebp+var_8], 1
                jnz     short loc_47DA6A
                mov     edx, 3Ch ; '<'  ; int
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)

loc_47DA6A:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2SectionClick+4B8↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47DA87

loc_47DA77:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2SectionClick+4E5↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47DA80:                             ; DATA XREF: _TFormPerforator000002_HeaderControl2SectionClick+17↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47DA77
; ---------------------------------------------------------------------------

loc_47DA87:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2SectionClick+4DF↑j
                                        ; DATA XREF: _TFormPerforator000002_HeaderControl2SectionClick+4D2↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `ComboBox1KeyPress` — `TFormPerforator000002` @ `0x47e078`

```asm
_TFormPerforator000002_ComboBox1KeyPress proc near ; DATA XREF: CODE:0047811F↑o
                cmp     byte ptr [ecx], 0Dh
                jnz     short locret_47E087
                mov     eax, ds:dword_483DC0
                call    _TFormPerforator000002_ComboBox1DblClick

locret_47E087:                          ; CODE XREF: _TFormPerforator000002_ComboBox1KeyPress+3↑j
                retn
```

## `ComboBox1DblClick` — `TFormPerforator000002` @ `0x47e088`

```asm
_TFormPerforator000002_ComboBox1DblClick proc near
                                        ; CODE XREF: _TFormPerforator000002_ComboBox1KeyPress+A↑p
                                        ; _TFormPerforator000002_Panel7DblClick+1C↓p ...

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
                push    offset loc_47E11E
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     eax, [ebp+var_8]
                push    eax
                lea     edx, [ebp+var_C]
                mov     eax, [ebx+4D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C]
                mov     ecx, 2
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     ecx, [ebp+var_8] ; void *
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str_00.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                lea     edx, [ebp+var_4]
                mov     eax, ds:dword_483DC0
                mov     eax, [eax+2F8h] ; this
                mov     ecx, 1
                call    sub_4719B4
                xor     edx, edx        ; bool
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47E125

loc_47E108:                             ; CODE XREF: _TFormPerforator000002_ComboBox1DblClick+9B↓j
                lea     eax, [ebp+var_C]
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47E11E:                             ; DATA XREF: _TFormPerforator000002_ComboBox1DblClick+F↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47E108
; ---------------------------------------------------------------------------

loc_47E125:                             ; CODE XREF: _TFormPerforator000002_ComboBox1DblClick+95↑j
                                        ; DATA XREF: _TFormPerforator000002_ComboBox1DblClick+7B↑o
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `ListBox1KeyPress` — `TFormPerforator000002` @ `0x47e138`

```asm
_TFormPerforator000002_ListBox1KeyPress proc near ; DATA XREF: CODE:004780F0↑o
                cmp     byte ptr [ecx], 0Dh
                jnz     short locret_47E147
                mov     eax, ds:dword_483DC0
                call    _TFormPerforator000002_ListBox1DblClick

locret_47E147:                          ; CODE XREF: _TFormPerforator000002_ListBox1KeyPress+3↑j
                retn
```

## `ListBox1DblClick` — `TFormPerforator000002` @ `0x47e148`

```asm
_TFormPerforator000002_ListBox1DblClick proc near
                                        ; CODE XREF: _TFormPerforator000002_ListBox1KeyPress+A↑p
                                        ; _TFormPerforator000002_Panel7DblClick+11↓p ...

var_C           = dword ptr -0Ch
var_8           = dword ptr -8
var_4           = byte ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    0
                push    0
                push    ebx
                push    esi
                push    edi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47E208
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebx+4D0h]
                mov     esi, [eax+0Ch]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                mov     edi, eax
                mov     eax, esi
                sub     eax, 2
                jz      short loc_47E183
                dec     eax
                jz      short loc_47E194
                jmp     short loc_47E1CB
; ---------------------------------------------------------------------------

loc_47E183:                             ; CODE XREF: _TFormPerforator000002_ListBox1DblClick+34↑j
                lea     ecx, [ebp+var_4]
                mov     edx, 4
                mov     eax, edi
                call    sub_46E350
                jmp     short loc_47E1CB
; ---------------------------------------------------------------------------

loc_47E194:                             ; CODE XREF: _TFormPerforator000002_ListBox1DblClick+37↑j
                lea     eax, [ebp+var_4]
                push    eax
                lea     ecx, [ebp+var_C]
                mov     eax, [ebx+4D0h]
                mov     eax, [eax+218h] ; this
                mov     edx, edi        ; int
                call    sub_41AE7C
                mov     eax, [ebp+var_C]
                lea     edx, [ebp+var_8]
                call    sub_4782A4
                mov     eax, [ebp+var_8]
                mov     ecx, 3
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)

loc_47E1CB:                             ; CODE XREF: _TFormPerforator000002_ListBox1DblClick+39↑j
                                        ; _TFormPerforator000002_ListBox1DblClick+4A↑j
                lea     edx, [ebp+var_4]
                mov     eax, ds:dword_483DC0
                mov     eax, [eax+2F8h] ; this
                mov     ecx, esi
                call    sub_4719B4
                xor     edx, edx        ; bool
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47E20F

loc_47E1FA:                             ; CODE XREF: _TFormPerforator000002_ListBox1DblClick+C5↓j
                lea     eax, [ebp+var_C]
                mov     edx, 3
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_47E208:                             ; DATA XREF: _TFormPerforator000002_ListBox1DblClick+11↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47E1FA
; ---------------------------------------------------------------------------

loc_47E20F:                             ; CODE XREF: _TFormPerforator000002_ListBox1DblClick+BF↑j
                                        ; DATA XREF: _TFormPerforator000002_ListBox1DblClick+AD↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `Panel7DblClick` — `TFormPerforator000002` @ `0x47e218`

```asm
_TFormPerforator000002_Panel7DblClick proc near ; DATA XREF: CODE:00478137↑o
                mov     eax, [eax+4D0h]
                cmp     byte ptr [eax+57h], 1
                jnz     short loc_47E22F
                mov     eax, ds:dword_483DC0
                call    _TFormPerforator000002_ListBox1DblClick
                retn
; ---------------------------------------------------------------------------

loc_47E22F:                             ; CODE XREF: _TFormPerforator000002_Panel7DblClick+A↑j
                mov     eax, ds:dword_483DC0
                call    _TFormPerforator000002_ComboBox1DblClick
                retn
```

## `L1DblClick` — `TFormPerforator000002` @ `0x47e23c`

```asm
_TFormPerforator000002_L1DblClick proc near ; DATA XREF: CODE:0047814C↑o
                mov     eax, [eax+4D0h]
                cmp     byte ptr [eax+57h], 1
                jnz     short loc_47E253
                mov     eax, ds:dword_483DC0
                call    _TFormPerforator000002_ListBox1DblClick
                retn
; ---------------------------------------------------------------------------

loc_47E253:                             ; CODE XREF: _TFormPerforator000002_L1DblClick+A↑j
                mov     eax, ds:dword_483DC0
                call    _TFormPerforator000002_ComboBox1DblClick
                retn
```

## `L11DblClick` — `TFormPerforator000002` @ `0x47e260`

```asm
_TFormPerforator000002_L11DblClick proc near ; DATA XREF: CODE:0047815D↑o
                mov     eax, [eax+4D0h]
                cmp     byte ptr [eax+57h], 1
                jnz     short loc_47E277
                mov     eax, ds:dword_483DC0
                call    _TFormPerforator000002_ListBox1DblClick
                retn
; ---------------------------------------------------------------------------

loc_47E277:                             ; CODE XREF: _TFormPerforator000002_L11DblClick+A↑j
                mov     eax, ds:dword_483DC0
                call    _TFormPerforator000002_ComboBox1DblClick
                retn
```

## `HeaderControl2MouseMove` — `TFormPerforator000002` @ `0x47e284`

```asm
_TFormPerforator000002_HeaderControl2MouseMove proc near
                                        ; DATA XREF: CODE:0047816F↑o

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
                push    offset loc_47E3C6
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     eax, [ebp+var_4]
                mov     edx, [ebx+500h]
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                mov     eax, [ebx+368h]
                mov     eax, [eax+208h]
                call    sub_419D4C
                mov     edi, eax
                dec     edi
                test    edi, edi
                jl      loc_47E385
                inc     edi
                xor     esi, esi

loc_47E2CF:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2MouseMove+FB↓j
                mov     eax, [ebx+368h]
                mov     eax, [eax+208h]
                call    sub_419D4C
                mov     edx, eax
                dec     edx             ; int
                mov     eax, [ebx+368h]
                mov     eax, [eax+208h] ; this
                call    sub_439724
                call    @Comctrls@THeaderSection@GetLeft$qqrv ; Comctrls::THeaderSection::GetLeft(void)
                cmp     eax, [ebp+arg_4]
                jge     short loc_47E321
                mov     eax, [ebx+368h]
                mov     eax, [eax+208h] ; this
                mov     edx, esi        ; int
                call    sub_439724
                mov     edx, [eax+0Ch]
                lea     eax, [ebx+500h]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_47E37D
; ---------------------------------------------------------------------------

loc_47E321:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2MouseMove+78↑j
                mov     eax, [ebx+368h]
                mov     eax, [eax+208h] ; this
                mov     edx, esi        ; int
                call    sub_439724
                call    @Comctrls@THeaderSection@GetLeft$qqrv ; Comctrls::THeaderSection::GetLeft(void)
                cmp     eax, [ebp+arg_4]
                jge     short loc_47E37D
                lea     edx, [esi+1]    ; int
                mov     eax, [ebx+368h]
                mov     eax, [eax+208h] ; this
                call    sub_439724
                call    @Comctrls@THeaderSection@GetLeft$qqrv ; Comctrls::THeaderSection::GetLeft(void)
                cmp     eax, [ebp+arg_4]
                jle     short loc_47E37D
                mov     eax, [ebx+368h]
                mov     eax, [eax+208h] ; this
                mov     edx, esi        ; int
                call    sub_439724
                mov     edx, [eax+0Ch]
                lea     eax, [ebx+500h]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)

loc_47E37D:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2MouseMove+9B↑j
                                        ; _TFormPerforator000002_HeaderControl2MouseMove+B8↑j ...
                inc     esi
                dec     edi
                jnz     loc_47E2CF

loc_47E385:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2MouseMove+42↑j
                mov     eax, [ebp+arg_4]
                mov     [ebp+var_C], eax
                mov     eax, [ebp+arg_0]
                mov     [ebp+var_8], eax
                mov     eax, [ebp+var_4]
                mov     edx, [ebx+500h]
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_47E3B0
                mov     eax, ds:off_482434
                mov     eax, [eax]
                lea     edx, [ebp+var_C]
                call    @Forms@TApplication@ActivateHint$qqrrx12Types@TPoint ; Forms::TApplication::ActivateHint(Types::TPoint &)

loc_47E3B0:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2MouseMove+11B↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47E3CD

loc_47E3BD:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2MouseMove+147↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47E3C6:                             ; DATA XREF: _TFormPerforator000002_HeaderControl2MouseMove+13↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47E3BD
; ---------------------------------------------------------------------------

loc_47E3CD:                             ; CODE XREF: _TFormPerforator000002_HeaderControl2MouseMove+141↑j
                                        ; DATA XREF: _TFormPerforator000002_HeaderControl2MouseMove+134↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn    8
```

## `Action1Execute` — `TFormPerforator000002` @ `0x47e3d8`

```asm
_TFormPerforator000002_Action1Execute proc near
                                        ; CODE XREF: _TFormPerforator000002_MenuReportClick+1B↑p
                                        ; DATA XREF: CODE:0047818D↑o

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
pvarg           = VARIANTARG ptr -20h
var_C           = dword ptr -0Ch
var_8           = byte ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                mov     ecx, 0Ch

loc_47E3E0:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_47E3E0
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], eax
                xor     eax, eax
                push    ebp
                push    offset loc_47FB22
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, ds:off_4825A4
                mov     eax, [eax]      ; this
                mov     dx, 0FFF5h
                call    @Forms@TScreen@SetCursor$qqr16Controls@TCursor ; Forms::TScreen::SetCursor(Controls::TCursor)
                mov     eax, ds:off_4824A8
                mov     eax, [eax]      ; this
                call    @Forms@TCustomForm@Show$qqrv ; Forms::TCustomForm::Show(void)
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                xor     edx, edx        ; wParam
                call    @Comctrls@TProgressBar@SetPosition$qqri ; Comctrls::TProgressBar::SetPosition(int)
                lea     edx, [ebp+var_24]
                mov     eax, offset _str_Word_Basic.Text ; System::AnsiString
                call    @Comobj@CreateOleObject$qqrx17System@AnsiString ; Comobj::CreateOleObject(System::AnsiString)
                mov     edx, [ebp+var_24]
                lea     eax, [ebp+pvarg] ; pvarg
                call    @Variants@@VarFromDisp$qqrr8TVarDatax36System@_DelphiInterface$t9IDispatch_ ; Variants::__linkproc__ VarFromDisp(TVarData &,System::DelphiInterface<IDispatch>)
                push    offset dword_47FB44
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_47FB58
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FB68
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Eh
                push    offset dword_47FB70
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_________________27.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset nullsub_3
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FC04
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FC34
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FC60
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FC98
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FCCC
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_47FCDC
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FCF8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FD0C
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FCF8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FD2C
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FCF8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________________28.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FCF8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_______________.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FCF8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str__230101__220100.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FCF8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FB68
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Dh
                push    offset dword_47FB70
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FDC4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str________________.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________________29.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str________________.Text ; str__._._________
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________________0.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________________30.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_______________.Text ; str__._.________
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Eh
                push    offset dword_47FB70
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FB58
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str______.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_2006.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_47FED0
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FEE4
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, ds:off_482410
                mov     eax, [eax]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                inc     eax             ; int
                lea     edx, [ebp+var_28]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     eax, [ebp+var_28]
                push    eax
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FB68
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FEF8
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FB68
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                mov     eax, ds:off_482410
                mov     eax, [eax]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 0Eh        ; switch 15 cases
                ja      def_47EBDF      ; jumptable 0047EBDF default case
                jmp     jpt_47EBDF[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_47EBDF      dd offset loc_47EC22    ; DATA XREF: _TFormPerforator000002_Action1Execute+807↑r
                dd offset loc_47EC3F    ; jump table for switch statement
                dd offset loc_47EC5C
                dd offset loc_47EC79
                dd offset loc_47EC96
                dd offset loc_47ECB3
                dd offset loc_47ECD0
                dd offset loc_47ECED
                dd offset loc_47ED0A
                dd offset loc_47ED27
                dd offset loc_47ED44
                dd offset loc_47ED5E
                dd offset loc_47ED78
                dd offset loc_47ED92
                dd offset loc_47EDAC
; ---------------------------------------------------------------------------

loc_47EC22:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset dword_47FF0C ; jumptable 0047EBDF case 0
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_47EBDF      ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47EC3F:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset dword_47FF68 ; jumptable 0047EBDF case 1
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_47EBDF      ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47EC5C:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset dword_47FFD4 ; jumptable 0047EBDF case 2
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_47EBDF      ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47EC79:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset _str_________________31.Text ; jumptable 0047EBDF case 3
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_47EBDF      ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47EC96:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset _str_________________32.Text ; jumptable 0047EBDF case 4
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_47EBDF      ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47ECB3:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset _str_________________33.Text ; jumptable 0047EBDF case 5
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_47EBDF      ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47ECD0:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset _str_________________34.Text ; jumptable 0047EBDF case 6
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_47EBDF      ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47ECED:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset _str_________________35.Text ; jumptable 0047EBDF case 7
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_47EBDF      ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47ED0A:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset _str_________________36.Text ; jumptable 0047EBDF case 8
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_47EBDF      ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47ED27:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset _str_________________37.Text ; jumptable 0047EBDF case 9
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_47EBDF      ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47ED44:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset _str_________________38.Text ; jumptable 0047EBDF case 10
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     short def_47EBDF ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47ED5E:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset _str_________________39.Text ; jumptable 0047EBDF case 11
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     short def_47EBDF ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47ED78:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset _str_________________40.Text ; jumptable 0047EBDF case 12
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     short def_47EBDF ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47ED92:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset _str_________________41.Text ; jumptable 0047EBDF case 13
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     short def_47EBDF ; jumptable 0047EBDF default case
; ---------------------------------------------------------------------------

loc_47EDAC:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+807↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute:jpt_47EBDF↑o
                push    offset _str_________________42.Text ; jumptable 0047EBDF case 14
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h

def_47EBDF:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+801↑j
                                        ; _TFormPerforator000002_Action1Execute+862↑j ...
                push    offset _str___9.Text ; jumptable 0047EBDF default case
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FB68
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_____.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FB68
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FB68
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_M____________a_.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FB68
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Dh
                push    2
                push    offset dword_4806A0
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 14h
                push    offset dword_4806B8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FB58
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    9
                push    offset dword_47FB70
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset byte_4806D4
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806E8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset aD110    ; "D11-0"
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_I3_0.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_A1A0.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_U.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str__CCE_0.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset _str_C0_0.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str__RLD_0.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str__OE_0.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_Z.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_F3.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_OVR.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_C4.Text
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     bx, [eax+8ACh]
                dec     ebx
                test    bx, bx
                jb      short loc_47F226
                inc     ebx
                xor     esi, esi

loc_47F1EF:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+E4C↓j
                movzx   eax, si
                mov     [ebp+var_C], eax
                lea     ecx, [ebp+var_2C]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     edx, [ebp+var_2C]
                mov     eax, offset _str___9.Text ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                call    unknown_libname_85 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                test    eax, eax
                jg      short loc_47F226
                inc     esi
                dec     bx
                jnz     short loc_47F1EF

loc_47F226:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+E12↑j
                                        ; _TFormPerforator000002_Action1Execute+E46↑j
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F292
                inc     ebx
                xor     esi, esi

loc_47F232:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+EB8↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_30]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_30]
                mov     ecx, 3
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F232

loc_47F292:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+E55↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F325
                inc     ebx
                xor     esi, esi

loc_47F2C5:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+F4B↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_34]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_34]
                mov     ecx, 4
                mov     edx, 7
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F2C5

loc_47F325:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+EE8↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F3B8
                inc     ebx
                xor     esi, esi

loc_47F358:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+FDE↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_38]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_38]
                mov     ecx, 4
                mov     edx, 10h
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F358

loc_47F3B8:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+F7B↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F44B
                inc     ebx
                xor     esi, esi

loc_47F3EB:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+1071↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_3C]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_3C]
                mov     ecx, 2
                mov     edx, 17h
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F3EB

loc_47F44B:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+100E↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F4DE
                inc     ebx
                xor     esi, esi

loc_47F47E:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+1104↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_40]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_40]
                mov     ecx, 1
                mov     edx, 1Ch
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F47E

loc_47F4DE:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+10A1↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F571
                inc     ebx
                xor     esi, esi

loc_47F511:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+1197↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_44]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_44]
                mov     ecx, 1
                mov     edx, 1Fh
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F511

loc_47F571:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+1134↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F604
                inc     ebx
                xor     esi, esi

loc_47F5A4:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+122A↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_48]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_48]
                mov     ecx, 1
                mov     edx, 23h ; '#'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F5A4

loc_47F604:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+11C7↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F697
                inc     ebx
                xor     esi, esi

loc_47F637:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+12BD↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_4C]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_4C]
                mov     ecx, 1
                mov     edx, 28h ; '('
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F637

loc_47F697:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+125A↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F72A
                inc     ebx
                xor     esi, esi

loc_47F6CA:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+1350↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_50]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_50]
                mov     ecx, 1
                mov     edx, 2Dh ; '-'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F6CA

loc_47F72A:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+12ED↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F7BD
                inc     ebx
                xor     esi, esi

loc_47F75D:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+13E3↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_54]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_54]
                mov     ecx, 1
                mov     edx, 30h ; '0'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F75D

loc_47F7BD:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+1380↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F850
                inc     ebx
                xor     esi, esi

loc_47F7F0:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+1476↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_58]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_58]
                mov     ecx, 1
                mov     edx, 33h ; '3'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F7F0

loc_47F850:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+1413↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F8E3
                inc     ebx
                xor     esi, esi

loc_47F883:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+1509↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_5C]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_5C]
                mov     ecx, 1
                mov     edx, 37h ; '7'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F883

loc_47F8E3:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+14A6↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4806D8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_47F976
                inc     ebx
                xor     esi, esi

loc_47F916:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+159C↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_60]
                movzx   edx, si
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+220h]
                mov     edi, [eax]
                call    dword ptr [edi+0Ch]
                mov     eax, [ebp+var_60]
                mov     ecx, 1
                mov     edx, 3Ah ; ':'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_47F916

loc_47F976:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+1539↑j
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_4807B0
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Eh
                push    offset dword_47FB70
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FB68
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4807C4
                push    offset dword_47FBAC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FB68
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     si, 9
                mov     ebx, ds:off_482420
                add     ebx, 28h ; '('
                mov     edi, ds:off_4824DC
                add     edi, 28h ; '('

loc_47FA3D:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+16D6↓j
                lea     eax, [ebp+var_8]
                mov     edx, [ebx]
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                lea     eax, [ebp+var_8]
                mov     edx, [edi]
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_4807A4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_47FBB8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                add     edi, 4
                add     ebx, 4
                dec     si
                jnz     short loc_47FA3D
                mov     eax, ds:off_4824A8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                mov     eax, ds:off_4824A8
                mov     eax, [eax]      ; this
                call    @Forms@TCustomForm@Close$qqrv ; Forms::TCustomForm::Close(void)
                push    offset dword_4807D0
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_4825A4
                mov     eax, [eax]      ; this
                xor     edx, edx
                call    @Forms@TScreen@SetCursor$qqr16Controls@TCursor ; Forms::TScreen::SetCursor(Controls::TCursor)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47FB29

loc_47FAFC:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+174F↓j
                lea     eax, [ebp+var_60]
                mov     edx, 0Fh
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_24]
                call    @System@@IntfClear$qqrr45System@_DelphiInterface$t17System@IInterface_ ; System::__linkproc__ IntfClear(System::DelphiInterface<System::IInterface> &)
                lea     eax, [ebp+pvarg]
                call    sub_40F878
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47FB22:                             ; DATA XREF: _TFormPerforator000002_Action1Execute+18↑o
                jmp     unknown_libname_68 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47FAFC
; ---------------------------------------------------------------------------

loc_47FB29:                             ; CODE XREF: _TFormPerforator000002_Action1Execute+1749↑j
                                        ; DATA XREF: _TFormPerforator000002_Action1Execute+171F↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `N17Click` — `TFormPerforator000002` @ `0x4807dc`

```asm
_TFormPerforator000002_N17Click proc near ; DATA XREF: CODE:004781A2↑o
                mov     eax, ds:off_482410
                mov     eax, [eax]      ; this
                call    @Forms@TCustomForm@Show$qqrv ; Forms::TCustomForm::Show(void)
                retn
```

## `SBStopClick` — `TFormPerforator000002` @ `0x4807ec`

```asm
_TFormPerforator000002_SBStopClick proc near ; DATA XREF: CODE:004781B1↑o
                call    _TFormPerforator000002_Model
                retn
```

## `SpeedButton1Click` — `TFormPerforator000002` @ `0x4807f4`

```asm
_TFormPerforator000002_SpeedButton1Click proc near ; DATA XREF: CODE:004781C3↑o
                call    _TFormPerforator000002_MenuResetClick
                retn
```

## `N16Click` — `TFormPerforator000002` @ `0x4807fc`

```asm
_TFormPerforator000002_N16Click proc near ; DATA XREF: CODE:004781DB↑o
                push    1               ; nShowCmd
                push    0               ; lpDirectory
                push    0               ; lpParameters
                push    offset File     ; "help.chm"
                push    0               ; lpOperation
                mov     eax, ds:off_482434
                mov     eax, [eax]
                mov     eax, [eax+44h]  ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hwnd
                call    ShellExecuteA
                retn
```

## `N10Click` — `TFormPerforator000002` @ `0x48082c`

```asm
_TFormPerforator000002_N10Click proc near ; DATA XREF: CODE:004781EA↑o
                mov     eax, ds:off_482578
                mov     eax, [eax]

unknown_libname_1123:                   ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     edx, [eax]
                call    dword ptr [edx+0ECh]
                retn
```
