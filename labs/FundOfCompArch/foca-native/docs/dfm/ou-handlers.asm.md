# `mou.exe` — ассемблер UI-обработчиков

Фрагменты полного листинга `mou.exe.asm` (см. `mou.exe.asm.gz`) для каждого обработчика. Адреса и имена — как в IDA.

## `ComboBox1Change` — `Tprovform` @ `0x479318`

```asm
_Tprovform_ComboBox1Change proc near    ; DATA XREF: CODE:00479273↑o
                push    ebx
                mov     ebx, eax
                mov     eax, [ebx+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 0Eh        ; switch 15 cases
                ja      def_479332      ; jumptable 00479332 default case
                jmp     jpt_479332[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_479332      dd offset loc_479375    ; DATA XREF: _Tprovform_ComboBox1Change+1A↑r
                dd offset loc_4793EB    ; jump table for switch statement
                dd offset loc_479437
                dd offset loc_47949D
                dd offset loc_479513
                dd offset loc_479579
                dd offset loc_4795DF
                dd offset loc_479645
                dd offset loc_4796BB
                dd offset loc_479731
                dd offset loc_4797A7
                dd offset loc_47981D
                dd offset loc_479883
                dd offset loc_4798E9
                dd offset loc_47995F
; ---------------------------------------------------------------------------

loc_479375:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str________________.Text ; jumptable 00479332 case 0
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

loc_4793EB:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str____________Y___.Text ; jumptable 00479332 case 1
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

loc_479437:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________0.Text ; jumptable 00479332 case 2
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

loc_47949D:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________1.Text ; jumptable 00479332 case 3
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

loc_479513:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________2.Text ; jumptable 00479332 case 4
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

loc_479579:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________3.Text ; jumptable 00479332 case 5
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

loc_4795DF:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________4.Text ; jumptable 00479332 case 6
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

loc_479645:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________5.Text ; jumptable 00479332 case 7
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

loc_4796BB:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________6.Text ; jumptable 00479332 case 8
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

loc_479731:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________7.Text ; jumptable 00479332 case 9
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

loc_4797A7:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________8.Text ; jumptable 00479332 case 10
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

loc_47981D:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________9.Text ; jumptable 00479332 case 11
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

loc_479883:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________10.Text ; jumptable 00479332 case 12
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

loc_4798E9:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________11.Text ; jumptable 00479332 case 13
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

loc_47995F:                             ; CODE XREF: _Tprovform_ComboBox1Change+1A↑j
                                        ; DATA XREF: _Tprovform_ComboBox1Change:jpt_479332↑o
                mov     edx, offset _str_________________12.Text ; jumptable 00479332 case 14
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

def_479332:                             ; CODE XREF: _Tprovform_ComboBox1Change+14↑j
                pop     ebx             ; jumptable 00479332 default case
                retn
```

## `Button1Click` — `Tprovform` @ `0x47a170`

```asm
_Tprovform_Button1Click proc near       ; DATA XREF: CODE:00479289↑o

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

loc_47A178:                             ; CODE XREF: _Tprovform_Button1Click+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_47A178
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     esi, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47A6D6
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                cmp     ds:dword_48CC68, 2
                jnz     short loc_47A1CF
                lea     edx, [ebp+var_8]
                mov     eax, [esi+304h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                lea     edx, [ebp+var_C]
                mov     eax, [esi+308h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8]
                call    sub_46F6FC
                mov     [ebp+var_4], eax
                mov     eax, [ebp+var_C]
                call    sub_46F6FC
                mov     ebx, eax
                jmp     short loc_47A220
; ---------------------------------------------------------------------------

loc_47A1CF:                             ; CODE XREF: _Tprovform_Button1Click+2A↑j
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
                call    sub_46F840
                lea     ecx, [ebp+var_C]
                mov     edx, 8
                mov     eax, ebx
                call    sub_46F840

loc_47A220:                             ; CODE XREF: _Tprovform_Button1Click+5D↑j
                mov     eax, [esi+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 0Eh        ; switch 15 cases
                ja      def_47A237      ; jumptable 0047A237 default case
                jmp     jpt_47A237[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_47A237      dd offset loc_47A27A    ; DATA XREF: _Tprovform_Button1Click+C7↑r
                dd offset loc_47A296    ; jump table for switch statement
                dd offset loc_47A2BE
                dd offset loc_47A30B
                dd offset loc_47A325
                dd offset loc_47A373
                dd offset loc_47A3F7
                dd offset loc_47A445
                dd offset loc_47A49A
                dd offset loc_47A4B4
                dd offset loc_47A515
                dd offset loc_47A56C
                dd offset loc_47A5BC
                dd offset loc_47A607
                dd offset loc_47A65B
; ---------------------------------------------------------------------------

loc_47A27A:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                mov     eax, [ebp+var_4] ; jumptable 0047A237 case 0
                cdq
                idiv    ebx
                mov     edi, edx
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46F840
                jmp     def_47A237      ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A296:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                xor     edi, edi        ; jumptable 0047A237 case 1
                mov     eax, [ebp+var_4]
                test    eax, eax
                jle     short loc_47A2AA
                mov     ebx, 1

loc_47A2A4:                             ; CODE XREF: _Tprovform_Button1Click+138↓j
                add     edi, ebx
                inc     ebx
                dec     eax
                jnz     short loc_47A2A4

loc_47A2AA:                             ; CODE XREF: _Tprovform_Button1Click+12D↑j
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46F840
                jmp     def_47A237      ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A2BE:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                xor     ebx, ebx        ; jumptable 0047A237 case 2

loc_47A2C0:                             ; CODE XREF: _Tprovform_Button1Click+17B↓j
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
                jz      short loc_47A2ED
                inc     ebx
                cmp     ebx, 8
                jnz     short loc_47A2C0

loc_47A2ED:                             ; CODE XREF: _Tprovform_Button1Click+175↑j
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, ebx
                call    sub_46F840
                mov     eax, [ebp+var_10]
                call    sub_46F6FC
                mov     edi, eax
                jmp     def_47A237      ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A30B:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                mov     edi, [ebp+var_4] ; jumptable 0047A237 case 3
                imul    edi, ebx
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46F840
                jmp     def_47A237      ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A325:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                xor     edi, edi        ; jumptable 0047A237 case 4
                mov     ebx, 1

loc_47A32C:                             ; CODE XREF: _Tprovform_Button1Click+1E3↓j
                lea     eax, [ebp+var_24]
                push    eax
                mov     ecx, 2
                mov     edx, ebx
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_24]
                mov     edx, offset _str_01.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47A34F
                inc     edi

loc_47A34F:                             ; CODE XREF: _Tprovform_Button1Click+1DC↑j
                inc     ebx
                cmp     ebx, 9
                jnz     short loc_47A32C
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46F840
                mov     eax, [ebp+var_10]
                call    sub_46F6FC
                mov     edi, eax
                jmp     def_47A237      ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A373:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                lea     eax, [ebp+var_2C] ; jumptable 0047A237 case 5
                push    eax
                mov     ecx, 4
                mov     edx, 5
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_2C]
                call    sub_46F6FC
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
                call    sub_46F6FC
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
                call    sub_46F840
                mov     eax, [ebp+var_10]
                call    sub_46F6FC
                mov     edi, eax
                jmp     def_47A237      ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A3F7:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                xor     edi, edi        ; jumptable 0047A237 case 6
                mov     ebx, 1

loc_47A3FE:                             ; CODE XREF: _Tprovform_Button1Click+2B5↓j
                lea     eax, [ebp+var_38]
                push    eax
                mov     ecx, 1
                mov     edx, ebx
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_38]
                mov     edx, offset _str_1_3.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47A421
                inc     edi

loc_47A421:                             ; CODE XREF: _Tprovform_Button1Click+2AE↑j
                inc     ebx
                cmp     ebx, 9
                jnz     short loc_47A3FE
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46F840
                mov     eax, [ebp+var_10]
                call    sub_46F6FC
                mov     edi, eax
                jmp     def_47A237      ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A445:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                lea     eax, [ebp+var_14] ; jumptable 0047A237 case 7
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
                call    sub_46F6FC
                mov     edi, eax
                jmp     def_47A237      ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A49A:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                mov     edi, [ebp+var_4] ; jumptable 0047A237 case 8
                imul    edi, ebx
                lea     ecx, [ebp+var_10]
                mov     edx, 10h
                mov     eax, edi
                call    sub_46F840
                jmp     def_47A237      ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A4B4:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                xor     edi, edi        ; jumptable 0047A237 case 9
                mov     ebx, 1

loc_47A4BB:                             ; CODE XREF: _Tprovform_Button1Click+385↓j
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
                jnz     short loc_47A4F1
                inc     edi

loc_47A4F1:                             ; CODE XREF: _Tprovform_Button1Click+37E↑j
                inc     ebx
                cmp     ebx, 9
                jnz     short loc_47A4BB
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46F840
                mov     eax, [ebp+var_10]
                call    sub_46F6FC
                mov     edi, eax
                jmp     def_47A237      ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A515:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                lea     eax, [ebp+var_14] ; jumptable 0047A237 case 10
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
                call    sub_46F6FC
                mov     edi, eax
                jmp     def_47A237      ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A56C:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                mov     ebx, 7          ; jumptable 0047A237 case 11

loc_47A571:                             ; CODE XREF: _Tprovform_Button1Click+42C↓j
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
                jz      short loc_47A59E
                dec     ebx
                cmp     ebx, 0FFFFFFFFh
                jnz     short loc_47A571

loc_47A59E:                             ; CODE XREF: _Tprovform_Button1Click+426↑j
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, ebx
                call    sub_46F840
                mov     eax, [ebp+var_10]
                call    sub_46F6FC
                mov     edi, eax
                jmp     def_47A237      ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A5BC:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                xor     edi, edi        ; jumptable 0047A237 case 12
                mov     ebx, 1

loc_47A5C3:                             ; CODE XREF: _Tprovform_Button1Click+47A↓j
                lea     eax, [ebp+var_58]
                push    eax
                mov     ecx, 2
                mov     edx, ebx
                mov     eax, [ebp+var_8]
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, [ebp+var_58]
                mov     edx, offset _str_11.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47A5E6
                inc     edi

loc_47A5E6:                             ; CODE XREF: _Tprovform_Button1Click+473↑j
                inc     ebx
                cmp     ebx, 9
                jnz     short loc_47A5C3
                lea     ecx, [ebp+var_10]
                mov     edx, 8
                mov     eax, edi
                call    sub_46F840
                mov     eax, [ebp+var_10]
                call    sub_46F6FC
                mov     edi, eax
                jmp     short def_47A237 ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A607:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                lea     eax, [ebp+var_14] ; jumptable 0047A237 case 13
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
                call    sub_46F6FC
                mov     edi, eax
                jmp     short def_47A237 ; jumptable 0047A237 default case
; ---------------------------------------------------------------------------

loc_47A65B:                             ; CODE XREF: _Tprovform_Button1Click+C7↑j
                                        ; DATA XREF: _Tprovform_Button1Click:jpt_47A237↑o
                mov     edi, [ebp+var_4] ; jumptable 0047A237 case 14
                imul    edi, ebx
                lea     ecx, [ebp+var_10]
                mov     edx, 10h
                mov     eax, edi
                call    sub_46F840

def_47A237:                             ; CODE XREF: _Tprovform_Button1Click+C1↑j
                                        ; _Tprovform_Button1Click+121↑j ...
                cmp     ds:dword_48CC68, 2 ; jumptable 0047A237 default case
                jnz     short loc_47A689
                mov     edx, [ebp+var_10] ; System::AnsiString
                mov     eax, [esi+314h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     short loc_47A6A1
; ---------------------------------------------------------------------------

loc_47A689:                             ; CODE XREF: _Tprovform_Button1Click+507↑j
                lea     edx, [ebp+var_64]
                mov     eax, edi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_64] ; System::AnsiString
                mov     eax, [esi+314h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_47A6A1:                             ; CODE XREF: _Tprovform_Button1Click+517↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47A6DD

loc_47A6AE:                             ; CODE XREF: _Tprovform_Button1Click+56B↓j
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

loc_47A6D6:                             ; DATA XREF: _Tprovform_Button1Click+18↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47A6AE
; ---------------------------------------------------------------------------

loc_47A6DD:                             ; CODE XREF: _Tprovform_Button1Click+565↑j
                                        ; DATA XREF: _Tprovform_Button1Click+539↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `Button2Click` — `Tprovform` @ `0x47a728`

```asm
_Tprovform_Button2Click proc near       ; DATA XREF: CODE:0047929C↑o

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

loc_47A730:                             ; CODE XREF: _Tprovform_Button2Click+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_47A730
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], eax
                xor     eax, eax
                push    ebp
                push    offset loc_47A958
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                xor     eax, eax
                push    ebp
                push    offset loc_47A8A7
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                cmp     ds:dword_48CC68, 2
                jnz     loc_47A7FD
                mov     ds:dword_48CC68, 0Ah
                lea     edx, [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+308h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C]
                call    sub_46F6FC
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
                call    sub_46F6FC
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
                call    sub_46F6FC
                lea     edx, [ebp+var_18]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_18] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     loc_47A89D
; ---------------------------------------------------------------------------

loc_47A7FD:                             ; CODE XREF: _Tprovform_Button2Click+39↑j
                mov     ds:dword_48CC68, 2
                lea     edx, [ebp+var_24]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+308h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_24] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                lea     ecx, [ebp+var_20]
                mov     edx, 8
                call    sub_46F840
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
                call    sub_46F840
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
                call    sub_46F840
                mov     edx, [ebp+var_30] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_47A89D:                             ; CODE XREF: _Tprovform_Button2Click+D0↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                jmp     short loc_47A8EA
; ---------------------------------------------------------------------------

loc_47A8A7:                             ; DATA XREF: _Tprovform_Button2Click+27↑o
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

loc_47A8EA:                             ; CODE XREF: _Tprovform_Button2Click+17D↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47A95F

loc_47A8F7:                             ; CODE XREF: _Tprovform_Button2Click+235↓j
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

loc_47A958:                             ; DATA XREF: _Tprovform_Button2Click+19↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47A8F7
; ---------------------------------------------------------------------------

loc_47A95F:                             ; CODE XREF: _Tprovform_Button2Click+22F↑j
                                        ; DATA XREF: _Tprovform_Button2Click+1CA↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `FormCreate` — `Tprovform` @ `0x47a984`

```asm
_Tprovform_FormCreate proc near         ; DATA XREF: CODE:004792AF↑o
                mov     ds:dword_48CC68, 0Ah
                retn
```

## `SpeedButton1Click` — `Tprovform` @ `0x47a990`

```asm
_Tprovform_SpeedButton1Click proc near  ; DATA XREF: CODE:004792C0↑o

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

loc_47A998:                             ; CODE XREF: _Tprovform_SpeedButton1Click+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_47A998
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], eax
                xor     eax, eax
                push    ebp
                push    offset loc_47ABF5
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 8
                jz      short loc_47A9E0
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 0Eh
                jnz     short loc_47A9E7

loc_47A9E0:                             ; CODE XREF: _Tprovform_SpeedButton1Click+38↑j
                mov     ebx, 10h
                jmp     short loc_47A9EC
; ---------------------------------------------------------------------------

loc_47A9E7:                             ; CODE XREF: _Tprovform_SpeedButton1Click+4E↑j
                mov     ebx, 8

loc_47A9EC:                             ; CODE XREF: _Tprovform_SpeedButton1Click+55↑j
                xor     eax, eax
                push    ebp
                push    offset loc_47AB44
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                cmp     ds:dword_48CC68, 2
                jnz     loc_47AA9D
                mov     ds:dword_48CC68, 0Ah
                lea     edx, [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+308h]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C]
                call    sub_46F6FC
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
                call    sub_46F6FC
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
                call    sub_46F6FC
                lea     edx, [ebp+var_18]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     edx, [ebp+var_18] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     loc_47AB3A
; ---------------------------------------------------------------------------

loc_47AA9D:                             ; CODE XREF: _Tprovform_SpeedButton1Click+71↑j
                mov     ds:dword_48CC68, 2
                lea     edx, [ebp+var_24]
                mov     eax, [ebp+var_4]
                mov     esi, [eax+308h]
                mov     eax, esi        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_24] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                lea     ecx, [ebp+var_20]
                mov     edx, 8
                call    sub_46F840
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
                call    sub_46F840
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
                call    sub_46F840
                mov     edx, [ebp+var_30] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_47AB3A:                             ; CODE XREF: _Tprovform_SpeedButton1Click+108↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                jmp     short loc_47AB87
; ---------------------------------------------------------------------------

loc_47AB44:                             ; DATA XREF: _Tprovform_SpeedButton1Click+5F↑o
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

loc_47AB87:                             ; CODE XREF: _Tprovform_SpeedButton1Click+1B2↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47ABFC

loc_47AB94:                             ; CODE XREF: _Tprovform_SpeedButton1Click+26A↓j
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

loc_47ABF5:                             ; DATA XREF: _Tprovform_SpeedButton1Click+19↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47AB94
; ---------------------------------------------------------------------------

loc_47ABFC:                             ; CODE XREF: _Tprovform_SpeedButton1Click+264↑j
                                        ; DATA XREF: _Tprovform_SpeedButton1Click+1FF↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `FormCreate` — `TVopros` @ `0x47b04c`

```asm
_TVopros_FormCreate proc near           ; DATA XREF: CODE:0047AFBF↑o
                push    ebx
                push    esi
                push    edi
                push    ebp
                mov     edi, eax
                mov     ebx, offset dword_48CC7C
                mov     esi, offset dword_48CDC0
                mov     ebp, offset dword_48CDBC
                mov     dword ptr [ebp+0], 1
                mov     dword ptr [esi], 1

loc_47B06E:                             ; CODE XREF: _TVopros_FormCreate+3F↓j
                mov     eax, [ebp+0]
                lea     eax, [eax+eax*4]
                lea     eax, dword_48CD1C[eax*8]
                mov     edx, [esi]
                lea     eax, [eax+edx*4-2Ch]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                inc     dword ptr [esi]
                cmp     dword ptr [esi], 0Ah
                jnz     short loc_47B06E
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

## `Button1Click` — `TVopros` @ `0x47ba24`

```asm
_TVopros_Button1Click proc near         ; DATA XREF: CODE:0047AFD0↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                push    esi
                mov     ebx, eax
                mov     esi, offset dword_48CDBC
                xor     eax, eax
                push    ebp
                push    offset loc_47BB89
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
                lea     eax, dword_48CD1C[eax*8]
                mov     ecx, ds:dword_48CDC0
                lea     eax, [eax+ecx*4-2Ch]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                mov     dl, 1           ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                cmp     dword ptr [esi], 1
                jz      short loc_47BA97
                cmp     dword ptr [esi], 2
                jnz     short loc_47BAA8

loc_47BA97:                             ; CODE XREF: _TVopros_Button1Click+6C↑j
                cmp     ds:dword_48CDC0, 9
                jz      short loc_47BAB7
                inc     ds:dword_48CDC0
                jmp     short loc_47BAB7
; ---------------------------------------------------------------------------

loc_47BAA8:                             ; CODE XREF: _TVopros_Button1Click+71↑j
                cmp     ds:dword_48CDC0, 5
                jz      short loc_47BAB7
                inc     ds:dword_48CDC0

loc_47BAB7:                             ; CODE XREF: _TVopros_Button1Click+7A↑j
                                        ; _TVopros_Button1Click+82↑j ...
                cmp     dword ptr [esi], 1
                jz      short loc_47BAC1
                cmp     dword ptr [esi], 2
                jnz     short loc_47BAE6

loc_47BAC1:                             ; CODE XREF: _TVopros_Button1Click+96↑j
                cmp     ds:dword_48CDC0, 9
                jnz     short loc_47BB09
                xor     edx, edx        ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                jmp     short loc_47BB09
; ---------------------------------------------------------------------------

loc_47BAE6:                             ; CODE XREF: _TVopros_Button1Click+9B↑j
                cmp     ds:dword_48CDC0, 5
                jnz     short loc_47BB09
                xor     edx, edx        ; bool
                mov     eax, [ebx+304h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+300h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)

loc_47BB09:                             ; CODE XREF: _TVopros_Button1Click+A4↑j
                                        ; _TVopros_Button1Click+C0↑j ...
                mov     eax, [ebx+2FCh]
                mov     edx, [eax]
                call    dword ptr [edx+0E0h]
                mov     eax, [esi]
                lea     eax, [eax+eax*4]
                lea     eax, dword_48CC7C[eax*8]
                mov     edx, ds:dword_48CDC0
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
                lea     eax, dword_48CD1C[eax*8]
                mov     edx, ds:dword_48CDC0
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
                push    offset loc_47BB90

loc_47BB80:                             ; CODE XREF: _TVopros_Button1Click+16A↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47BB89:                             ; DATA XREF: _TVopros_Button1Click+11↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47BB80
; ---------------------------------------------------------------------------

loc_47BB90:                             ; CODE XREF: _TVopros_Button1Click+164↑j
                                        ; DATA XREF: _TVopros_Button1Click+157↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `Button2Click` — `TVopros` @ `0x47bb98`

```asm
_TVopros_Button2Click proc near         ; DATA XREF: CODE:0047AFE3↑o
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
                cmp     ds:dword_48CDC0, 1
                jle     short loc_47BBD2
                dec     ds:dword_48CDC0

loc_47BBD2:                             ; CODE XREF: _TVopros_Button2Click+32↑j
                cmp     ds:dword_48CDC0, 1
                jnz     short loc_47BBE8
                xor     edx, edx        ; bool
                mov     eax, [ebx+308h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)

loc_47BBE8:                             ; CODE XREF: _TVopros_Button2Click+41↑j
                mov     eax, [ebx+2FCh]
                mov     edx, [eax]
                call    dword ptr [edx+0E0h]
                mov     eax, ds:dword_48CDBC
                lea     eax, [eax+eax*4]
                lea     eax, dword_48CC7C[eax*8]
                mov     edx, ds:dword_48CDC0
                mov     edx, [eax+edx*4-2Ch]
                mov     eax, [ebx+2FCh]
                mov     eax, [eax+220h]
                mov     ecx, [eax]
                call    dword ptr [ecx+2Ch]
                mov     eax, [ebx+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0E0h]
                mov     eax, ds:dword_48CDBC
                lea     eax, [eax+eax*4]
                lea     eax, dword_48CD1C[eax*8]
                mov     edx, ds:dword_48CDC0
                mov     edx, [eax+edx*4-2Ch]
                mov     eax, [ebx+2F8h]
                mov     eax, [eax+220h]
                mov     ecx, [eax]
                call    dword ptr [ecx+2Ch]
                pop     ebx
                retn
```

## `Button3Click` — `TVopros` @ `0x47bc5c`

```asm
_TVopros_Button3Click proc near         ; DATA XREF: CODE:0047AFF6↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47BCC7
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_4]
                mov     eax, [ebx+2F8h]
                mov     eax, [eax+220h]
                mov     ecx, [eax]
                call    dword ptr [ecx+1Ch]
                mov     edx, [ebp+var_4]
                mov     eax, ds:dword_48CDBC
                lea     eax, [eax+eax*4]
                lea     eax, dword_48CD1C[eax*8]
                mov     ecx, ds:dword_48CDC0
                lea     eax, [eax+ecx*4-2Ch]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                mov     eax, ds:dword_48CC78 ; this
                call    @Forms@TCustomForm@Close$qqrv ; Forms::TCustomForm::Close(void)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47BCCE

loc_47BCBE:                             ; CODE XREF: _TVopros_Button3Click+70↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47BCC7:                             ; DATA XREF: _TVopros_Button3Click+B↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47BCBE
; ---------------------------------------------------------------------------

loc_47BCCE:                             ; CODE XREF: _TVopros_Button3Click+6A↑j
                                        ; DATA XREF: _TVopros_Button3Click+5D↑o
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `FormShow` — `TVopros` @ `0x47bcd4`

```asm
_TVopros_FormShow proc near             ; DATA XREF: CODE:0047B009↑o
                mov     eax, [eax+2F8h]

unknown_libname_1137:                   ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]
                retn
```

## `FormCreate` — `TFormPerforator000001` @ `0x47d398`

```asm
_TFormPerforator000001_FormCreate proc near ; DATA XREF: CODE:0047C944↑o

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
                mov     ecx, 9

loc_47D3A0:                             ; CODE XREF: _TFormPerforator000001_FormCreate+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_47D3A0
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], edx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_47DB50
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     ds:dword_48CDCC, 808080h
                xor     eax, eax
                mov     ds:dword_48CDD0, eax
                mov     eax, ds:off_48B450
                mov     eax, [eax]
                add     eax, 50h ; 'P'
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___21.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___22.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___23.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___24.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___25.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___27.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___28.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___28.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___29.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___30.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___31.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___32.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___31.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___33.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___34.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___31.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___26.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___35.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___36.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___21.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                lea     eax, [ebx+6A4h] ; int
                mov     edx, offset _str___36.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     eax, [ebx+6A4h]
                call    unknown_libname_84 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     edi, eax
                test    edi, edi
                jle     short loc_47D5C4
                mov     esi, 1

loc_47D5A4:                             ; CODE XREF: _TFormPerforator000001_FormCreate+22A↓j
                lea     eax, [ebx+6A4h]
                call    j_unknown_libname_85_0
                mov     edx, [ebx+6A4h]
                mov     dl, [edx+esi-1]
                add     dl, 41h ; 'A'
                mov     [eax+esi-1], dl
                inc     esi
                dec     edi
                jnz     short loc_47D5A4

loc_47D5C4:                             ; CODE XREF: _TFormPerforator000001_FormCreate+205↑j
                mov     byte ptr [ebx+612h], 1
                lea     eax, [ebx+608h]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     edx, [ebp+var_8]
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_8]
                lea     eax, [ebx+60Ch]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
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
                mov     [ebx+698h], eax
                lea     eax, [ebx+69Ch]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebx+6A0h]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                mov     eax, ds:dword_48CDC8
                push    eax             ; char
                push    1               ; Controls::TWinControl *
                mov     ecx, 40h ; '@'  ; int
                mov     edx, offset _str_NN__111__111__1.Text ; int
                mov     eax, [ebx+2F8h] ; this
                call    sub_47002C
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 19Ch
                mov     eax, 14h
                call    sub_46F6F4
                mov     edx, eax        ; int
                mov     cl, 2
                mov     eax, [ebx+2F8h] ; this
                call    sub_46FF2C
                push    offset sub_46F8D0 ; int
                mov     cx, 2           ; int
                mov     dx, 1           ; int
                mov     eax, [ebx+2F8h] ; this
                call    sub_473650
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+568h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+568h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+558h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+558h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+374h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, off_43D28C
                mov     [ebx+614h], eax
                xor     esi, esi

loc_47D6DC:                             ; CODE XREF: _TFormPerforator000001_FormCreate+5A1↓j
                mov     ecx, [ebx+474h]
                mov     dl, 1
                mov     eax, [ebx+614h]
                call    dword ptr [eax+2Ch]
                mov     edi, eax
                mov     [ebx+esi*4+618h], edi
                mov     edx, [ebx+474h]
                mov     eax, edi
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 3          ; int
                mov     eax, [ebx+esi*4+618h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edi, esi
                shl     edi, 4
                add     edi, 2
                mov     edx, edi        ; int
                mov     eax, [ebx+esi*4+618h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                lea     edx, [ebp+var_14]
                mov     eax, esi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_14] ; void *
                lea     eax, [ebp+var_10] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_10]
                mov     eax, [ebx+esi*4+618h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+esi*4+618h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     dl, 1           ; bool
                mov     eax, [ebx+esi*4+618h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     ecx, [ebx+470h]
                mov     dl, 1
                mov     eax, [ebx+614h]
                call    dword ptr [eax+2Ch]
                mov     [ebx+esi*4+638h], eax
                mov     edx, [ebx+470h]
                mov     eax, [ebx+esi*4+638h]
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 3          ; int
                mov     eax, [ebx+esi*4+638h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, edi        ; int
                mov     eax, [ebx+esi*4+638h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                lea     edx, [ebp+var_1C]
                mov     eax, esi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_1C] ; void *
                lea     eax, [ebp+var_18] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_18]
                mov     eax, [ebx+esi*4+638h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+esi*4+638h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     dl, 1           ; bool
                mov     eax, [ebx+esi*4+638h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     ecx, [ebx+484h]
                mov     dl, 1
                mov     eax, [ebx+614h]
                call    dword ptr [eax+2Ch]
                mov     [ebx+esi*4+658h], eax
                mov     edx, [ebx+484h]
                mov     eax, [ebx+esi*4+658h]
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 3          ; int
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, edi        ; int
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                lea     edx, [ebp+var_24]
                mov     eax, esi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_24] ; void *
                lea     eax, [ebp+var_20] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_20]
                mov     eax, [ebx+esi*4+658h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+esi*4+658h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     dl, 1           ; bool
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     ecx, [ebx+480h]
                mov     dl, 1
                mov     eax, [ebx+614h]
                call    dword ptr [eax+2Ch]
                mov     [ebx+esi*4+678h], eax
                mov     edx, [ebx+480h]
                mov     eax, [ebx+esi*4+678h]
                mov     ecx, [eax]
                call    dword ptr [ecx+68h]
                mov     edx, 3          ; int
                mov     eax, [ebx+esi*4+678h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     edx, edi        ; int
                mov     eax, [ebx+esi*4+678h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                lea     edx, [ebp+var_2C]
                mov     eax, esi        ; int
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     ecx, [ebp+var_2C] ; void *
                lea     eax, [ebp+var_28] ; int
                mov     edx, offset _str_label.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     edx, [ebp+var_28]
                mov     eax, [ebx+esi*4+678h]
                mov     ecx, [eax]
                call    dword ptr [ecx+18h]
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+esi*4+678h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     dl, 1           ; bool
                mov     eax, [ebx+esi*4+678h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                inc     esi
                cmp     esi, 8
                jnz     loc_47D6DC
                lea     edx, [ebp+var_30]
                mov     eax, [ebx+2F8h]
                mov     eax, [eax+68h]  ; this
                call    @Graphics@TFont@GetName$qqrv ; Graphics::TFont::GetName(void)
                mov     eax, [ebp+var_30]
                mov     edx, offset _str_Fixedsys_0.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_47D983
                mov     eax, ds:dword_48CDC8
                mov     eax, [eax+68h]  ; this
                mov     edx, offset _str_Arial_Cyr.Text ; System::AnsiString
                call    @Graphics@TFont@SetName$qqrx17System@AnsiString ; Graphics::TFont::SetName(System::AnsiString)
                mov     eax, ds:dword_48CDC8
                mov     eax, [eax+68h]  ; this
                mov     edx, 0FFFFFFF5h ; int
                call    @Graphics@TFont@SetHeight$qqri ; Graphics::TFont::SetHeight(int)

loc_47D983:                             ; CODE XREF: _TFormPerforator000001_FormCreate+5C5↑j
                mov     edx, [ebp+var_4]
                mov     eax, ebx
                call    _TFormPerforator000001_MenuResetClick
                mov     eax, [ebx+360h]
                mov     eax, [eax+208h] ; this
                mov     edx, 1          ; int
                call    sub_439110
                mov     edx, offset _str_________________13.Text
                call    unknown_libname_627 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+360h]
                mov     eax, [eax+208h] ; this
                mov     edx, 2          ; int
                call    sub_439110
                mov     edx, offset _str__________2.Text
                call    unknown_libname_627 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, ds:off_48B450
                mov     eax, [eax]
                mov     [eax+0FCh], ebx
                mov     dword ptr [eax+0F8h], offset _TFormPerforator000001_ShowHint
                mov     eax, ds:off_48B450
                mov     eax, [eax]
                mov     [eax+134h], ebx
                mov     dword ptr [eax+130h], offset _TFormPerforator000001_DoShowHint
                call    @System@ParamCount$qqrv ; System::ParamCount(void)
                test    eax, eax
                jle     loc_47DB13
                lea     edx, [ebp+var_34]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                mov     eax, [ebp+var_34] ; System::AnsiString
                call    @Sysutils@FileExists$qqrx17System@AnsiString ; Sysutils::FileExists(System::AnsiString)
                test    al, al
                jz      loc_47DAC8
                lea     edx, [ebp+var_38]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                mov     edx, [ebp+var_38]
                mov     eax, ebx
                call    _TFormPerforator000001_LoadAll
                test    al, al
                jz      short loc_47DA7D
                lea     edx, [ebx+608h]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                push    dword ptr [ebx+60Ch]
                push    offset _str____.Text
                push    dword ptr [ebx+608h]
                lea     eax, [ebp+var_3C]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_3C] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     loc_47DB0C
; ---------------------------------------------------------------------------

loc_47DA7D:                             ; CODE XREF: _TFormPerforator000001_FormCreate+6A6↑j
                push    10h             ; uType
                push    offset _str_________________14.Text
                lea     edx, [ebp+var_44]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                push    [ebp+var_44]
                push    offset _str_________________15.Text
                push    offset _str_________________16.Text
                lea     eax, [ebp+var_40]
                mov     edx, 4
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_40]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47DD5C ; lpCaption
                mov     eax, ds:off_48B450
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_47DB0C
; ---------------------------------------------------------------------------

loc_47DAC8:                             ; CODE XREF: _TFormPerforator000001_FormCreate+687↑j
                push    10h             ; uType
                push    offset dword_47DD6C
                lea     edx, [ebp+var_4C]
                mov     eax, 1          ; int
                call    @System@ParamStr$qqri ; System::ParamStr(int)
                push    [ebp+var_4C]
                push    offset dword_47DD8C
                lea     eax, [ebp+var_48]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_48]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47DD5C ; lpCaption
                mov     eax, ds:off_48B450
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)

loc_47DB0C:                             ; CODE XREF: _TFormPerforator000001_FormCreate+6E0↑j
                                        ; _TFormPerforator000001_FormCreate+72E↑j
                mov     eax, ebx
                call    sub_47E824

loc_47DB13:                             ; CODE XREF: _TFormPerforator000001_FormCreate+66A↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47DB57

loc_47DB20:                             ; CODE XREF: _TFormPerforator000001_FormCreate+7BD↓j
                lea     eax, [ebp+var_4C]
                mov     edx, 7
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_30]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_2C]
                mov     edx, 8
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_C]

; __fastcall Dbxmetadatareader::TDBXDataTypeDescription::IsBestMatch(void)
@Dbxmetadatareader@TDBXDataTypeDescription@IsBestMatch$qqrv:
                mov     edx, 2
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_47DB50:                             ; DATA XREF: _TFormPerforator000001_FormCreate+1B↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47DB20
; ---------------------------------------------------------------------------

loc_47DB57:                             ; CODE XREF: _TFormPerforator000001_FormCreate+7B7↑j
                                        ; DATA XREF: _TFormPerforator000001_FormCreate+783↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `ShowHint` — `TFormPerforator000001` @ `0x47dd90`

```asm
_TFormPerforator000001_ShowHint proc near ; DATA XREF: CODE:0047C955↑o
                                        ; _TFormPerforator000001_FormCreate+642↑o
                push    ebx
                mov     ebx, eax
                mov     eax, [ebx+360h]
                mov     eax, [eax+208h] ; this
                xor     edx, edx        ; int
                call    sub_439110
                mov     edx, ds:off_48B450
                mov     edx, [edx]
                mov     edx, [edx+54h]
                call    unknown_libname_627 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     ebx
                retn
```

## `DoShowHint` — `TFormPerforator000001` @ `0x47ddb8`

```asm
_TFormPerforator000001_DoShowHint proc near ; DATA XREF: CODE:0047C964↑o
                                        ; _TFormPerforator000001_FormCreate+659↑o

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
                push    offset loc_47DE8D
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebp+arg_0]
                mov     eax, [eax]
                mov     esi, [ebx+36Ch]
                cmp     eax, esi
                jnz     loc_47DE77
                mov     eax, [ebx+6A8h]
                mov     edx, offset _str_C0.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47DE09
                lea     eax, [esi+80h]
                mov     edx, offset _str_________________17.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_47DE38
; ---------------------------------------------------------------------------

loc_47DE09:                             ; CODE XREF: _TFormPerforator000001_DoShowHint+3D↑j
                mov     eax, [ebx+6A8h]
                mov     edx, offset _str__OE.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47DE2D
                lea     eax, [esi+80h]
                mov     edx, offset _str_0______________.Text
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_47DE38
; ---------------------------------------------------------------------------

loc_47DE2D:                             ; CODE XREF: _TFormPerforator000001_DoShowHint+61↑j
                lea     eax, [esi+80h]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)

loc_47DE38:                             ; CODE XREF: _TFormPerforator000001_DoShowHint+4F↑j
                                        ; _TFormPerforator000001_DoShowHint+73↑j
                mov     eax, [ebx+36Ch]
                mov     edx, [eax+80h]
                mov     eax, offset _str___37.Text
                call    unknown_libname_86 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     esi, eax
                lea     eax, [ebp+var_4]
                push    eax
                mov     ecx, esi
                dec     ecx
                mov     eax, [ebx+36Ch]
                mov     eax, [eax+80h]
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                mov     eax, edi
                mov     edx, [ebp+var_4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)

loc_47DE77:                             ; CODE XREF: _TFormPerforator000001_DoShowHint+27↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47DE94

loc_47DE84:                             ; CODE XREF: _TFormPerforator000001_DoShowHint+DA↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47DE8D:                             ; DATA XREF: _TFormPerforator000001_DoShowHint+F↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47DE84
; ---------------------------------------------------------------------------

loc_47DE94:                             ; CODE XREF: _TFormPerforator000001_DoShowHint+D4↑j
                                        ; DATA XREF: _TFormPerforator000001_DoShowHint+C7↑o
                pop     edi
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn    4
```

## `MenuEnterMKClick` — `TFormPerforator000001` @ `0x47e9f0`

```asm
_TFormPerforator000001_MenuEnterMKClick proc near
                                        ; CODE XREF: _TFormPerforator000001_MKMemo1DblClick+18↓p
                                        ; DATA XREF: CODE:0047C975↑o
                push    ebx
                push    esi
                mov     ebx, eax
                mov     eax, [ebx+374h] ; this
                cmp     byte ptr [eax+57h], 0
                jz      short loc_47EA51
                xor     edx, edx        ; bool
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 82h        ; int
                mov     cl, 2
                mov     eax, [ebx+2F8h] ; this
                call    sub_46FF2C
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+568h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+568h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+558h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)

loc_47EA51:                             ; CODE XREF: _TFormPerforator000001_MenuEnterMKClick+E↑j
                xor     edx, edx        ; bool
                mov     eax, [ebx+334h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+338h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+4D0h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+4D8h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx
                mov     eax, [ebx+52Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+530h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+538h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+5F4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46F544
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47EAD7
                mov     eax, esi
                call    sub_473910

loc_47EAD7:                             ; CODE XREF: _TFormPerforator000001_MenuEnterMKClick+DE↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+328h] ; this
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     eax, [ebx+360h]
                mov     eax, [eax+208h] ; this
                mov     edx, 1          ; int
                call    sub_439110
                mov     edx, offset _str_________________18.Text
                call    unknown_libname_627 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     esi
                pop     ebx
                retn
```

## `MenuExecMKClick` — `TFormPerforator000001` @ `0x47eb24`

```asm
_TFormPerforator000001_MenuExecMKClick proc near
                                        ; CODE XREF: _TFormPerforator000001_MKMemo1DblClick:loc_4826AF↓p
                                        ; DATA XREF: CODE:0047C98C↑o
                push    ebx
                push    esi
                mov     ebx, eax
                mov     eax, [ebx+374h]
                cmp     byte ptr [eax+57h], 0
                jnz     short loc_47EBAE
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 19Ch
                mov     eax, 14h
                call    sub_46F6F4
                mov     edx, eax        ; int
                mov     cl, 2
                mov     eax, [ebx+2F8h] ; this
                call    sub_46FF2C
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+568h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+568h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+558h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+558h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+374h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+374h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)

loc_47EBAE:                             ; CODE XREF: _TFormPerforator000001_MenuExecMKClick+E↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+334h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+338h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+4D0h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+4D8h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1
                mov     eax, [ebx+52Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+530h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+538h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+5F4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46F544
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_47EC34
                mov     eax, esi
                call    sub_473910

loc_47EC34:                             ; CODE XREF: _TFormPerforator000001_MenuExecMKClick+107↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+32Ch] ; this
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     eax, [ebx+360h]
                mov     eax, [eax+208h] ; this
                mov     edx, 1          ; int
                call    sub_439110
                mov     edx, offset _str_________________19.Text
                call    unknown_libname_627 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, ebx
                call    sub_47E824
                pop     esi
                pop     ebx
                retn
```

## `MenuExitClick` — `TFormPerforator000001` @ `0x47ec8c`

```asm
_TFormPerforator000001_MenuExitClick proc near ; DATA XREF: CODE:0047C9A2↑o
                call    @Forms@TCustomForm@Close$qqrv ; Forms::TCustomForm::Close(void)
                retn
```

## `LoadAll` — `TFormPerforator000001` @ `0x47ec94`

```asm
_TFormPerforator000001_LoadAll proc near
                                        ; CODE XREF: _TFormPerforator000001_FormCreate+69F↑p
                                        ; _TFormPerforator000001_MenuOpenClick+B2↓p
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
                mov     edi, eax
                mov     eax, [ebp+var_4]
                call    @System@@LStrAddRef$qqrpv ; System::__linkproc__ LStrAddRef(void *)
                lea     esi, [ebp+var_1D8]
                xor     eax, eax
                push    ebp
                push    offset loc_47F825
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     edx, [ebp+var_4]
                mov     eax, esi
                call    @System@@Assign$qqrr15System@TTextRecx17System@AnsiString ; System::__linkproc__ Assign(System::TTextRec &,System::AnsiString)
                mov     eax, esi
                call    @System@@ResetText$qqrr15System@TTextRec ; System::__linkproc__ ResetText(System::TTextRec &)
                mov     bl, 1
                test    bl, bl
                jz      short loc_47ECF4
                lea     edx, [ebp+var_8]
                mov     eax, esi
                call    sub_46FDE4
                test    al, al
                jnz     short loc_47ECF8

loc_47ECF4:                             ; CODE XREF: _TFormPerforator000001_LoadAll+50↑j
                xor     eax, eax
                jmp     short loc_47ECFA
; ---------------------------------------------------------------------------

loc_47ECF8:                             ; CODE XREF: _TFormPerforator000001_LoadAll+5E↑j
                mov     al, 1

loc_47ECFA:                             ; CODE XREF: _TFormPerforator000001_LoadAll+62↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47ED11
                mov     edx, esi
                mov     eax, [edi+2F8h] ; this
                call    sub_4706C4
                test    al, al
                jnz     short loc_47ED15

loc_47ED11:                             ; CODE XREF: _TFormPerforator000001_LoadAll+6A↑j
                xor     eax, eax
                jmp     short loc_47ED17
; ---------------------------------------------------------------------------

loc_47ED15:                             ; CODE XREF: _TFormPerforator000001_LoadAll+7B↑j
                mov     al, 1

loc_47ED17:                             ; CODE XREF: _TFormPerforator000001_LoadAll+7F↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47ED2E
                mov     edx, esi
                mov     eax, [edi+2F8h]
                call    sub_473BA0
                test    al, al
                jnz     short loc_47ED32

loc_47ED2E:                             ; CODE XREF: _TFormPerforator000001_LoadAll+87↑j
                xor     eax, eax
                jmp     short loc_47ED34
; ---------------------------------------------------------------------------

loc_47ED32:                             ; CODE XREF: _TFormPerforator000001_LoadAll+98↑j
                mov     al, 1

loc_47ED34:                             ; CODE XREF: _TFormPerforator000001_LoadAll+9C↑j
                mov     ebx, eax
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5A0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5A8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5ACh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5B0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5B4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5B8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5BCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5C0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5C4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5C8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5CCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5D0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5D4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5D8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5DCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     edx, [ebp+var_C] ; System::AnsiString
                mov     eax, [edi+5E0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47EF7C
                mov     dl, 1
                mov     eax, [edi+5A0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+3F0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+618h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+658h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47EFB0
; ---------------------------------------------------------------------------

loc_47EF7C:                             ; CODE XREF: _TFormPerforator000001_LoadAll+2B0↑j
                xor     edx, edx
                mov     eax, [edi+5A0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+3F0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+618h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+658h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47EFB0:                             ; CODE XREF: _TFormPerforator000001_LoadAll+2E6↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F006
                mov     dl, 1
                mov     eax, [edi+5A8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+3F4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+61Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+65Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F03A
; ---------------------------------------------------------------------------

loc_47F006:                             ; CODE XREF: _TFormPerforator000001_LoadAll+33A↑j
                xor     edx, edx
                mov     eax, [edi+5A8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+3F4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+61Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+65Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F03A:                             ; CODE XREF: _TFormPerforator000001_LoadAll+370↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F090
                mov     dl, 1
                mov     eax, [edi+5ACh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+3F8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+620h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+660h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F0C4
; ---------------------------------------------------------------------------

loc_47F090:                             ; CODE XREF: _TFormPerforator000001_LoadAll+3C4↑j
                xor     edx, edx
                mov     eax, [edi+5ACh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+3F8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+620h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+660h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F0C4:                             ; CODE XREF: _TFormPerforator000001_LoadAll+3FA↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F11A
                mov     dl, 1
                mov     eax, [edi+5B0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+3FCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+624h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+664h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F14E
; ---------------------------------------------------------------------------

loc_47F11A:                             ; CODE XREF: _TFormPerforator000001_LoadAll+44E↑j
                xor     edx, edx
                mov     eax, [edi+5B0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+3FCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+624h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+664h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F14E:                             ; CODE XREF: _TFormPerforator000001_LoadAll+484↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F1A4
                mov     dl, 1
                mov     eax, [edi+5B4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+400h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+628h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+668h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F1D8
; ---------------------------------------------------------------------------

loc_47F1A4:                             ; CODE XREF: _TFormPerforator000001_LoadAll+4D8↑j
                xor     edx, edx
                mov     eax, [edi+5B4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+400h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+628h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+668h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F1D8:                             ; CODE XREF: _TFormPerforator000001_LoadAll+50E↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F22E
                mov     dl, 1
                mov     eax, [edi+5B8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+404h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+62Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+66Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F262
; ---------------------------------------------------------------------------

loc_47F22E:                             ; CODE XREF: _TFormPerforator000001_LoadAll+562↑j
                xor     edx, edx
                mov     eax, [edi+5B8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+404h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+62Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+66Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F262:                             ; CODE XREF: _TFormPerforator000001_LoadAll+598↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F2B8
                mov     dl, 1
                mov     eax, [edi+5BCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+408h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+630h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+670h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F2EC
; ---------------------------------------------------------------------------

loc_47F2B8:                             ; CODE XREF: _TFormPerforator000001_LoadAll+5EC↑j
                xor     edx, edx
                mov     eax, [edi+5BCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+408h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+630h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+670h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F2EC:                             ; CODE XREF: _TFormPerforator000001_LoadAll+622↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F342
                mov     dl, 1
                mov     eax, [edi+5C0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+40Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+634h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+674h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F376
; ---------------------------------------------------------------------------

loc_47F342:                             ; CODE XREF: _TFormPerforator000001_LoadAll+676↑j
                xor     edx, edx
                mov     eax, [edi+5C0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+40Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+634h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+674h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F376:                             ; CODE XREF: _TFormPerforator000001_LoadAll+6AC↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F3CC
                mov     dl, 1
                mov     eax, [edi+5C4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+424h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+638h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+678h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F400
; ---------------------------------------------------------------------------

loc_47F3CC:                             ; CODE XREF: _TFormPerforator000001_LoadAll+700↑j
                xor     edx, edx
                mov     eax, [edi+5C4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+418h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+638h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+678h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F400:                             ; CODE XREF: _TFormPerforator000001_LoadAll+736↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F456
                mov     dl, 1
                mov     eax, [edi+5C8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+41Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+63Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+67Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F48A
; ---------------------------------------------------------------------------

loc_47F456:                             ; CODE XREF: _TFormPerforator000001_LoadAll+78A↑j
                xor     edx, edx
                mov     eax, [edi+5C8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+41Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+63Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+67Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F48A:                             ; CODE XREF: _TFormPerforator000001_LoadAll+7C0↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F4E0
                mov     dl, 1
                mov     eax, [edi+5CCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+420h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+640h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+680h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F514
; ---------------------------------------------------------------------------

loc_47F4E0:                             ; CODE XREF: _TFormPerforator000001_LoadAll+814↑j
                xor     edx, edx
                mov     eax, [edi+5CCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+420h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+640h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+680h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F514:                             ; CODE XREF: _TFormPerforator000001_LoadAll+84A↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F56A
                mov     dl, 1
                mov     eax, [edi+5D0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+424h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+644h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+684h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F59E
; ---------------------------------------------------------------------------

loc_47F56A:                             ; CODE XREF: _TFormPerforator000001_LoadAll+89E↑j
                xor     edx, edx
                mov     eax, [edi+5D0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+424h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+644h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+684h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F59E:                             ; CODE XREF: _TFormPerforator000001_LoadAll+8D4↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F5F4
                mov     dl, 1
                mov     eax, [edi+5D4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+428h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+648h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+688h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F628
; ---------------------------------------------------------------------------

loc_47F5F4:                             ; CODE XREF: _TFormPerforator000001_LoadAll+928↑j
                xor     edx, edx
                mov     eax, [edi+5D4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+428h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+648h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+688h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F628:                             ; CODE XREF: _TFormPerforator000001_LoadAll+95E↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F67E
                mov     dl, 1
                mov     eax, [edi+5D8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+42Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+64Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+68Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F6B2
; ---------------------------------------------------------------------------

loc_47F67E:                             ; CODE XREF: _TFormPerforator000001_LoadAll+9B2↑j
                xor     edx, edx
                mov     eax, [edi+5D8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+42Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+64Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+68Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F6B2:                             ; CODE XREF: _TFormPerforator000001_LoadAll+9E8↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F708
                mov     dl, 1
                mov     eax, [edi+5DCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+430h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+650h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+690h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F73C
; ---------------------------------------------------------------------------

loc_47F708:                             ; CODE XREF: _TFormPerforator000001_LoadAll+A3C↑j
                xor     edx, edx
                mov     eax, [edi+5DCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+430h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+650h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+690h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F73C:                             ; CODE XREF: _TFormPerforator000001_LoadAll+A72↑j
                lea     edx, [ebp+var_C]
                mov     eax, esi
                call    @System@@ReadLString$qqrr15System@TTextRecr17System@AnsiString ; System::__linkproc__ ReadLString(System::TTextRec &,System::AnsiString &)
                mov     eax, esi
                call    @System@@ReadLn$qqrr15System@TTextRec ; System::__linkproc__ ReadLn(System::TTextRec &)
                mov     eax, [ebp+var_C]
                mov     edx, offset _str_1_4.Text
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jnz     short loc_47F792
                mov     dl, 1
                mov     eax, [edi+5E0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+434h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+654h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [edi+694h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                jmp     short loc_47F7C6
; ---------------------------------------------------------------------------

loc_47F792:                             ; CODE XREF: _TFormPerforator000001_LoadAll+AC6↑j
                xor     edx, edx
                mov     eax, [edi+5E0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+434h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+654h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [edi+694h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_47F7C6:                             ; CODE XREF: _TFormPerforator000001_LoadAll+AFC↑j
                mov     eax, esi
                call    @System@@Close$qqrr15System@TTextRec ; System::__linkproc__ Close(System::TTextRec &)
                lea     ecx, [ebp+var_1DC]
                mov     edx, [edi+698h]
                mov     eax, [edi+2F8h]
                call    sub_473A54
                mov     edx, [ebp+var_1DC] ; System::AnsiString
                mov     eax, edi        ; int
                call    sub_482EE8
                mov     eax, [edi+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47F82C

loc_47F80C:                             ; CODE XREF: _TFormPerforator000001_LoadAll+B96↓j
                lea     eax, [ebp+var_1DC]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_C]
                mov     edx, 3
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_47F825:                             ; DATA XREF: _TFormPerforator000001_LoadAll+30↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47F80C
; ---------------------------------------------------------------------------

loc_47F82C:                             ; CODE XREF: _TFormPerforator000001_LoadAll+B90↑j
                                        ; DATA XREF: _TFormPerforator000001_LoadAll+B73↑o
                mov     eax, ebx
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuOpenClick` — `TFormPerforator000001` @ `0x47f844`

```asm
_TFormPerforator000001_MenuOpenClick proc near
                                        ; CODE XREF: _TFormPerforator000001_SBOpenClick↓p
                                        ; DATA XREF: CODE:0047C9B6↑o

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
                push    offset loc_47FA37
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebx+2F8h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jnz     short loc_47F883
                mov     eax, [ebx+568h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jz      short loc_47F8B2

loc_47F883:                             ; CODE XREF: _TFormPerforator000001_MenuOpenClick+2E↑j
                push    23h ; '#'       ; uType
                mov     ecx, offset dword_47FA44 ; lpCaption
                mov     edx, offset dword_47FA60 ; lpText
                mov     eax, ds:off_48B450
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                sub     eax, 2
                jz      loc_47F9F7
                sub     eax, 4
                jnz     short loc_47F8B2
                mov     edx, esi
                mov     eax, ebx        ; this
                call    _TFormPerforator000001_MenuSaveClick

loc_47F8B2:                             ; CODE XREF: _TFormPerforator000001_MenuOpenClick+3D↑j
                                        ; _TFormPerforator000001_MenuOpenClick+63↑j
                mov     eax, [ebx+4DCh]
                mov     edx, [eax]
                call    dword ptr [edx+3Ch]
                test    al, al
                jz      loc_47F9E2
                lea     edx, [ebp+var_4]
                mov     eax, [ebx+4DCh] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     eax, [ebp+var_4] ; System::AnsiString
                call    @Sysutils@FileExists$qqrx17System@AnsiString ; Sysutils::FileExists(System::AnsiString)
                test    al, al
                jz      loc_47F99D
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+4DCh] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     edx, [ebp+var_8]
                mov     eax, ebx
                call    _TFormPerforator000001_LoadAll
                test    al, al
                jz      short loc_47F951
                lea     edx, [ebp+var_C]
                mov     eax, [ebx+4DCh] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     edx, [ebp+var_C]
                lea     eax, [ebx+608h]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                push    dword ptr [ebx+60Ch]
                push    offset dword_47FA9C
                push    dword ptr [ebx+608h]
                lea     eax, [ebp+var_10]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_10] ; System::AnsiString
                mov     eax, ebx        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, esi
                mov     eax, ebx
                call    _TFormPerforator000001_MenuResetClick
                jmp     loc_47F9E2
; ---------------------------------------------------------------------------

loc_47F951:                             ; CODE XREF: _TFormPerforator000001_MenuOpenClick+B9↑j
                push    10h             ; uType
                push    offset dword_47FAA8
                lea     edx, [ebp+var_18]
                mov     eax, [ebx+4DCh] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                push    [ebp+var_18]
                push    offset dword_47FAC4
                push    offset _str_________________20.Text
                lea     eax, [ebp+var_14]
                mov     edx, 4
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_14]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47FB08 ; lpCaption
                mov     eax, ds:off_48B450
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_47F9E2
; ---------------------------------------------------------------------------

loc_47F99D:                             ; CODE XREF: _TFormPerforator000001_MenuOpenClick+99↑j
                push    10h             ; uType
                push    offset dword_47FB18
                lea     edx, [ebp+var_20]
                mov     eax, [ebx+4DCh] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                push    [ebp+var_20]
                push    offset dword_47FB38
                lea     eax, [ebp+var_1C]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_1C]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_47FB08 ; lpCaption
                mov     eax, ds:off_48B450
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)

loc_47F9E2:                             ; CODE XREF: _TFormPerforator000001_MenuOpenClick+7B↑j
                                        ; _TFormPerforator000001_MenuOpenClick+108↑j ...
                mov     eax, [ebx+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]
                mov     eax, ebx
                call    sub_47E824

loc_47F9F7:                             ; CODE XREF: _TFormPerforator000001_MenuOpenClick+5A↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47FA3E

loc_47FA04:                             ; CODE XREF: _TFormPerforator000001_MenuOpenClick+1F8↓j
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

loc_47FA37:                             ; DATA XREF: _TFormPerforator000001_MenuOpenClick+16↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47FA04
; ---------------------------------------------------------------------------

loc_47FA3E:                             ; CODE XREF: _TFormPerforator000001_MenuOpenClick+1F2↑j
                                        ; DATA XREF: _TFormPerforator000001_MenuOpenClick+1BB↑o
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `SaveAll` — `TFormPerforator000001` @ `0x47fb3c`

```asm
_TFormPerforator000001_SaveAll proc near
                                        ; CODE XREF: _TFormPerforator000001_MenuSaveAsClick+C6↓p
                                        ; _TFormPerforator000001_MenuSaveClick+17↓p
                                        ; DATA XREF: ...

var_214         = dword ptr -214h
var_210         = dword ptr -210h
var_20C         = dword ptr -20Ch
var_208         = dword ptr -208h
var_204         = dword ptr -204h
var_200         = dword ptr -200h
var_1FC         = dword ptr -1FCh
var_1F8         = dword ptr -1F8h
var_1F4         = dword ptr -1F4h
var_1F0         = dword ptr -1F0h
var_1EC         = dword ptr -1ECh
var_1E8         = dword ptr -1E8h
var_1E4         = dword ptr -1E4h
var_1E0         = dword ptr -1E0h
var_1DC         = dword ptr -1DCh
var_1D8         = dword ptr -1D8h
var_1D4         = dword ptr -1D4h
var_1D0         = byte ptr -1D0h
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                mov     ecx, 42h

loc_47FB44:                             ; CODE XREF: _TFormPerforator000001_SaveAll+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_47FB44
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], edx
                mov     edi, eax
                mov     eax, [ebp+var_4]
                call    @System@@LStrAddRef$qqrpv ; System::__linkproc__ LStrAddRef(void *)
                xor     eax, eax
                push    ebp
                push    offset loc_47FEF1
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     edx, [ebp+var_4]
                lea     eax, [ebp+var_1D0]
                call    @System@@Assign$qqrr15System@TTextRecx17System@AnsiString ; System::__linkproc__ Assign(System::TTextRec &,System::AnsiString)
                lea     eax, [ebp+var_1D0]
                call    @System@@RewritText$qqrr15System@TTextRec ; System::__linkproc__ RewritText(System::TTextRec &)
                mov     bl, 1
                test    bl, bl
                jz      short loc_47FB9D
                lea     eax, [ebp+var_1D0]
                mov     edx, offset _str_____I8_6_I5_3_I.Text
                call    sub_46FDBC
                test    al, al
                jnz     short loc_47FBA1

loc_47FB9D:                             ; CODE XREF: _TFormPerforator000001_SaveAll+4B↑j
                xor     eax, eax
                jmp     short loc_47FBA3
; ---------------------------------------------------------------------------

loc_47FBA1:                             ; CODE XREF: _TFormPerforator000001_SaveAll+5F↑j
                mov     al, 1

loc_47FBA3:                             ; CODE XREF: _TFormPerforator000001_SaveAll+63↑j
                mov     ebx, eax
                test    bl, bl
                jz      short loc_47FBBE
                lea     edx, [ebp+var_1D0]
                mov     eax, [edi+2F8h] ; this
                call    sub_470620
                test    al, al
                jnz     short loc_47FBC2

loc_47FBBE:                             ; CODE XREF: _TFormPerforator000001_SaveAll+6B↑j
                xor     eax, eax
                jmp     short loc_47FBC4
; ---------------------------------------------------------------------------

loc_47FBC2:                             ; CODE XREF: _TFormPerforator000001_SaveAll+80↑j
                mov     al, 1

loc_47FBC4:                             ; CODE XREF: _TFormPerforator000001_SaveAll+84↑j
                mov     ebx, eax
                lea     edx, [ebp+var_1D4]
                mov     eax, [edi+568h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_1D4]
                mov     edx, [edi+698h]
                mov     eax, [edi+2F8h]
                call    sub_473AAC
                lea     edx, [ebp+var_1D0]
                mov     eax, [edi+2F8h]
                call    sub_473AFC
                lea     edx, [ebp+var_1D8]
                mov     eax, [edi+5A0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_1D8]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_1DC]
                mov     eax, [edi+5A8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_1DC]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_1E0]
                mov     eax, [edi+5ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_1E0]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_1E4]
                mov     eax, [edi+5B0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_1E4]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_1E8]
                mov     eax, [edi+5B4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_1E8]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_1EC]
                mov     eax, [edi+5B8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_1EC]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_1F0]
                mov     eax, [edi+5BCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_1F0]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_1F4]
                mov     eax, [edi+5C0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_1F4]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_1F8]
                mov     eax, [edi+5C4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_1F8]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_1FC]
                mov     eax, [edi+5C8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_1FC]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_200]
                mov     eax, [edi+5CCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_200]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_204]
                mov     eax, [edi+5D0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_204]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_208]
                mov     eax, [edi+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_208]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_20C]
                mov     eax, [edi+5D8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_20C]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_210]
                mov     eax, [edi+5DCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_210]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                lea     edx, [ebp+var_214]
                mov     eax, [edi+5E0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_214]
                lea     eax, [ebp+var_1D0]
                call    sub_404F34
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                xor     esi, esi

loc_47FE71:                             ; CODE XREF: _TFormPerforator000001_SaveAll+373↓j
                movzx   eax, si
                mov     eax, [edi+eax*4+618h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_47FE98
                mov     dl, 31h ; '1'
                lea     eax, [ebp+var_1D0]
                call    @System@@Write0Char$qqrr15System@TTextRecc ; System::__linkproc__ Write0Char(System::TTextRec &,char)
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)
                jmp     short loc_47FEAA
; ---------------------------------------------------------------------------

loc_47FE98:                             ; CODE XREF: _TFormPerforator000001_SaveAll+346↑j
                mov     dl, 30h ; '0'
                lea     eax, [ebp+var_1D0]
                call    @System@@Write0Char$qqrr15System@TTextRecc ; System::__linkproc__ Write0Char(System::TTextRec &,char)
                call    @System@@WriteLn$qqrr15System@TTextRec ; System::__linkproc__ WriteLn(System::TTextRec &)

loc_47FEAA:                             ; CODE XREF: _TFormPerforator000001_SaveAll+35A↑j
                inc     esi
                cmp     si, 10h
                jnz     short loc_47FE71
                lea     eax, [ebp+var_1D0]
                call    @System@@Close$qqrr15System@TTextRec ; System::__linkproc__ Close(System::TTextRec &)
                test    bl, bl
                jnz     short loc_47FECB
                lea     eax, [ebp+var_1D0]
                call    @System@@Erase$qqrr15System@TFileRec ; System::__linkproc__ Erase(System::TFileRec &)

loc_47FECB:                             ; CODE XREF: _TFormPerforator000001_SaveAll+382↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_47FEF8

loc_47FED8:                             ; CODE XREF: _TFormPerforator000001_SaveAll+3BA↓j
                lea     eax, [ebp+var_214]
                mov     edx, 11h
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_47FEF1:                             ; DATA XREF: _TFormPerforator000001_SaveAll+23↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_47FED8
; ---------------------------------------------------------------------------

loc_47FEF8:                             ; CODE XREF: _TFormPerforator000001_SaveAll+3B4↑j
                                        ; DATA XREF: _TFormPerforator000001_SaveAll+397↑o
                mov     eax, ebx
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuSaveAsClick` — `TFormPerforator000001` @ `0x47ff48`

```asm
_TFormPerforator000001_MenuSaveAsClick proc near
                                        ; CODE XREF: _TFormPerforator000001_MenuSaveClick+4E↓p
                                        ; DATA XREF: CODE:0047C9CA↑o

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
                push    offset loc_4800B5
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     bx, 7
                jmp     short loc_47FFD2
; ---------------------------------------------------------------------------

loc_47FF6B:                             ; CODE XREF: _TFormPerforator000001_MenuSaveAsClick+A3↓j
                lea     edx, [ebp+var_4]
                mov     eax, [esi+4E0h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     eax, [ebp+var_4] ; System::AnsiString
                call    @Sysutils@FileExists$qqrx17System@AnsiString ; Sysutils::FileExists(System::AnsiString)
                test    al, al
                jz      short loc_47FFCE
                push    23h ; '#'       ; uType
                push    offset _str_______.Text
                lea     edx, [ebp+var_C]
                mov     eax, [esi+4E0h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                push    [ebp+var_C]
                push    offset _str_________________21.Text
                lea     eax, [ebp+var_8]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     eax, [ebp+var_8]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_4800F8 ; lpCaption
                mov     eax, ds:off_48B450
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                mov     ebx, eax
                jmp     short loc_47FFD2
; ---------------------------------------------------------------------------

loc_47FFCE:                             ; CODE XREF: _TFormPerforator000001_MenuSaveAsClick+3B↑j
                mov     bx, 6

loc_47FFD2:                             ; CODE XREF: _TFormPerforator000001_MenuSaveAsClick+21↑j
                                        ; _TFormPerforator000001_MenuSaveAsClick+84↑j
                cmp     bx, 6
                jz      short loc_47FFF1
                cmp     bx, 2
                jz      short loc_47FFF1
                mov     eax, [esi+4E0h]
                mov     edx, [eax]
                call    dword ptr [edx+3Ch]
                test    al, al
                jnz     loc_47FF6B

loc_47FFF1:                             ; CODE XREF: _TFormPerforator000001_MenuSaveAsClick+8E↑j
                                        ; _TFormPerforator000001_MenuSaveAsClick+94↑j
                cmp     bx, 6
                jnz     loc_480082
                lea     edx, [ebp+var_10]
                mov     eax, [esi+4E0h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     edx, [ebp+var_10]
                mov     eax, esi
                call    _TFormPerforator000001_SaveAll
                test    al, al
                jnz     short loc_480031
                push    10h             ; uType
                mov     ecx, offset dword_480104 ; lpCaption
                mov     edx, offset dword_48010C ; lpText
                mov     eax, ds:off_48B450
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_480082
; ---------------------------------------------------------------------------

loc_480031:                             ; CODE XREF: _TFormPerforator000001_MenuSaveAsClick+CD↑j
                lea     edx, [ebp+var_14]
                mov     eax, [esi+4E0h] ; this
                call    @Dialogs@TOpenDialog@GetFileName$qqrv ; Dialogs::TOpenDialog::GetFileName(void)
                mov     edx, [ebp+var_14]
                lea     eax, [esi+608h]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                push    dword ptr [esi+60Ch]
                push    offset dword_48017C
                push    dword ptr [esi+608h]
                lea     eax, [ebp+var_18]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                mov     edx, [ebp+var_18] ; System::AnsiString
                mov     eax, esi        ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     edx, edx        ; bool
                mov     eax, [esi+568h] ; this
                call    @Stdctrls@TCustomEdit@SetModified$qqro ; Stdctrls::TCustomEdit::SetModified(bool)

loc_480082:                             ; CODE XREF: _TFormPerforator000001_MenuSaveAsClick+AD↑j
                                        ; _TFormPerforator000001_MenuSaveAsClick+E7↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_4800BC

loc_48008F:                             ; CODE XREF: _TFormPerforator000001_MenuSaveAsClick+172↓j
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

loc_4800B5:                             ; DATA XREF: _TFormPerforator000001_MenuSaveAsClick+12↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_48008F
; ---------------------------------------------------------------------------

loc_4800BC:                             ; CODE XREF: _TFormPerforator000001_MenuSaveAsClick+16C↑j
                                        ; DATA XREF: _TFormPerforator000001_MenuSaveAsClick+142↑o
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuSaveClick` — `TFormPerforator000001` @ `0x480180`

```asm
_TFormPerforator000001_MenuSaveClick proc near
                                        ; CODE XREF: _TFormPerforator000001_MenuOpenClick+69↑p
                                        ; _TFormPerforator000001_FormClose+52↓p ...
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                cmp     dword ptr [ebx+608h], 0
                jz      short loc_4801CA
                mov     edx, [ebx+608h]
                mov     eax, ebx
                call    _TFormPerforator000001_SaveAll
                test    al, al
                jnz     short loc_4801BA
                push    10h             ; uType
                mov     ecx, offset dword_4801D8 ; lpCaption
                mov     edx, offset dword_4801E0 ; lpText
                mov     eax, ds:off_48B450
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_4801D3
; ---------------------------------------------------------------------------

loc_4801BA:                             ; CODE XREF: _TFormPerforator000001_MenuSaveClick+1E↑j
                xor     edx, edx        ; bool
                mov     eax, [ebx+568h] ; this
                call    @Stdctrls@TCustomEdit@SetModified$qqro ; Stdctrls::TCustomEdit::SetModified(bool)
                pop     esi
                pop     ebx
                retn
; ---------------------------------------------------------------------------

loc_4801CA:                             ; CODE XREF: _TFormPerforator000001_MenuSaveClick+D↑j
                mov     edx, esi
                mov     eax, ebx        ; this
                call    _TFormPerforator000001_MenuSaveAsClick

loc_4801D3:                             ; CODE XREF: _TFormPerforator000001_MenuSaveClick+38↑j
                pop     esi
                pop     ebx
                retn
```

## `MenuAboutClick` — `TFormPerforator000001` @ `0x480248`

```asm
_TFormPerforator000001_MenuAboutClick proc near ; DATA XREF: CODE:0047C9F4↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_4802A4
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                push    0               ; uType
                lea     eax, [ebp+var_4] ; int
                mov     ecx, [ebx+6A4h] ; void *
                mov     edx, offset _str_________________22.Text ; void *
                call    @System@@LStrCat3$qqrv ; System::__linkproc__ LStrCat3(void)
                mov     eax, [ebp+var_4]
                call    @System@@LStrToPChar$qqrx17System@AnsiString ; System::__linkproc__ LStrToPChar(System::AnsiString)
                mov     edx, eax        ; lpText
                mov     ecx, offset dword_4802EC ; lpCaption
                mov     eax, ds:off_48B450
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_4802AB

loc_48029B:                             ; CODE XREF: _TFormPerforator000001_MenuAboutClick+61↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_4802A4:                             ; DATA XREF: _TFormPerforator000001_MenuAboutClick+B↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_48029B
; ---------------------------------------------------------------------------

loc_4802AB:                             ; CODE XREF: _TFormPerforator000001_MenuAboutClick+5B↑j
                                        ; DATA XREF: _TFormPerforator000001_MenuAboutClick+4E↑o
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuResetClick` — `TFormPerforator000001` @ `0x4802f8`

```asm
_TFormPerforator000001_MenuResetClick proc near
                                        ; CODE XREF: _TFormPerforator000001_FormCreate+5F0↑p
                                        ; _TFormPerforator000001_MenuOpenClick+103↑p ...
                push    ebx
                push    esi
                mov     ebx, eax
                xor     esi, esi

loc_4802FE:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+4E↓j
                mov     edx, offset _str_________.Text ; System::AnsiString
                mov     eax, [ebx+esi*4+618h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+esi*4+618h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, offset _str_________.Text ; System::AnsiString
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+esi*4+658h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                inc     esi
                cmp     esi, 10h
                jnz     short loc_4802FE
                xor     esi, esi

loc_48034A:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+8E↓j
                xor     edx, edx
                mov     eax, [ebx+esi*4+618h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+esi*4+638h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+esi*4+658h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+esi*4+678h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                inc     esi
                cmp     esi, 8
                jnz     short loc_48034A
                mov     eax, [ebx+3F0h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4803B1
                mov     dl, 1
                mov     eax, [ebx+618h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+658h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_4803B1:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+9D↑j
                mov     eax, [ebx+3F4h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4803DA
                mov     dl, 1
                mov     eax, [ebx+61Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+65Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_4803DA:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+C6↑j
                mov     eax, [ebx+3F8h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_480403
                mov     dl, 1
                mov     eax, [ebx+620h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+660h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_480403:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+EF↑j
                mov     eax, [ebx+3FCh]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_48042C
                mov     dl, 1
                mov     eax, [ebx+624h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+664h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_48042C:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+118↑j
                mov     eax, [ebx+400h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_480455
                mov     dl, 1
                mov     eax, [ebx+628h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+668h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_480455:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+141↑j
                mov     eax, [ebx+404h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_48047E
                mov     dl, 1
                mov     eax, [ebx+62Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+66Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_48047E:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+16A↑j
                mov     eax, [ebx+408h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4804A7
                mov     dl, 1
                mov     eax, [ebx+630h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+670h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_4804A7:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+193↑j
                mov     eax, [ebx+40Ch]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4804D0
                mov     dl, 1
                mov     eax, [ebx+634h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+674h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_4804D0:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+1BC↑j
                mov     eax, [ebx+418h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4804F9
                mov     dl, 1
                mov     eax, [ebx+638h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+678h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_4804F9:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+1E5↑j
                mov     eax, [ebx+41Ch]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_480522
                mov     dl, 1
                mov     eax, [ebx+63Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+67Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_480522:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+20E↑j
                mov     eax, [ebx+420h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_48054B
                mov     dl, 1
                mov     eax, [ebx+640h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+680h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_48054B:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+237↑j
                mov     eax, [ebx+424h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_480574
                mov     dl, 1
                mov     eax, [ebx+644h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+684h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_480574:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+260↑j
                mov     eax, [ebx+428h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_48059D
                mov     dl, 1
                mov     eax, [ebx+648h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+688h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_48059D:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+289↑j
                mov     eax, [ebx+42Ch]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4805C6
                mov     dl, 1
                mov     eax, [ebx+64Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+68Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_4805C6:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+2B2↑j
                mov     eax, [ebx+430h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4805EF
                mov     dl, 1
                mov     eax, [ebx+650h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+690h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_4805EF:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+2DB↑j
                mov     eax, [ebx+434h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_480618
                mov     dl, 1
                mov     eax, [ebx+654h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+694h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]

loc_480618:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+304↑j
                mov     edx, offset _str_________.Text ; System::AnsiString
                mov     eax, [ebx+478h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_________.Text ; System::AnsiString
                mov     eax, [ebx+4F8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_________.Text ; System::AnsiString
                mov     eax, [ebx+4C4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_________.Text ; System::AnsiString
                mov     eax, [ebx+4C8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_________.Text ; System::AnsiString
                mov     eax, [ebx+504h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_________.Text ; System::AnsiString
                mov     eax, [ebx+4CCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+47Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+488h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+48Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+490h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+494h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+498h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+49Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+4A0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+4A4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+4A8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+4ACh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+4B0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+4B4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+4B8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+4BCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str___8.Text ; System::AnsiString
                mov     eax, [ebx+4C0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+478h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4F8h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4C4h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4C8h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+504h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4CCh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+47Ch]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+488h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+48Ch]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+490h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+494h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+498h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+49Ch]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4A0h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4A4h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4A8h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4ACh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4B0h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4B4h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4B8h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4BCh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4C0h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+478h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4F8h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4C4h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4C8h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+504h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4CCh]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+47Ch]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+488h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+48Ch]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+490h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+494h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+498h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+49Ch]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4A0h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4A4h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4A8h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4ACh]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4B0h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4B4h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4B8h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4BCh]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+4C0h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+68h]
                mov     eax, [ebx+544h]
                call    unknown_libname_839 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                xor     edx, edx        ; System::AnsiString
                mov     eax, [ebx+544h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     byte ptr [ebx+612h], 1
                mov     eax, ebx
                call    sub_47E824
                mov     byte ptr [ebx+610h], 1
                mov     eax, [ebx+220h]
                cmp     eax, [ebx+568h]
                jnz     short loc_480AEC
                mov     edx, [ebx+600h]
                mov     eax, [ebx+2F8h] ; this
                call    sub_473A18
                mov     eax, ebx        ; this
                call    _TFormPerforator000001_CheckEdit1

loc_480AEC:                             ; CODE XREF: _TFormPerforator000001_MenuResetClick+7DA↑j
                pop     esi
                pop     ebx
                retn
```

## `FormClose` — `TFormPerforator000001` @ `0x480b10`

```asm
_TFormPerforator000001_FormClose proc near ; DATA XREF: CODE:0047CA1E↑o
                push    ebx
                push    esi
                push    edi
                mov     esi, ecx
                mov     edi, edx
                mov     ebx, eax
                mov     eax, [ebx+2F8h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jnz     short loc_480B37
                mov     eax, [ebx+568h] ; this
                call    @Stdctrls@TCustomEdit@GetModified$qqrv ; Stdctrls::TCustomEdit::GetModified(void)
                test    al, al
                jz      short loc_480B74

loc_480B37:                             ; CODE XREF: _TFormPerforator000001_FormClose+16↑j
                push    23h ; '#'       ; uType
                mov     ecx, offset dword_480B78 ; lpCaption
                mov     edx, offset dword_480B94 ; lpText
                mov     eax, ds:off_48B450
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                sub     eax, 2
                jz      short loc_480B71
                sub     eax, 4
                jz      short loc_480B5E
                dec     eax
                jz      short loc_480B6C
                jmp     short loc_480B74
; ---------------------------------------------------------------------------

loc_480B5E:                             ; CODE XREF: _TFormPerforator000001_FormClose+47↑j
                mov     edx, edi
                mov     eax, ebx        ; this
                call    _TFormPerforator000001_MenuSaveClick
                mov     byte ptr [esi], 2
                jmp     short loc_480B74
; ---------------------------------------------------------------------------

loc_480B6C:                             ; CODE XREF: _TFormPerforator000001_FormClose+4A↑j
                mov     byte ptr [esi], 2
                jmp     short loc_480B74
; ---------------------------------------------------------------------------

loc_480B71:                             ; CODE XREF: _TFormPerforator000001_FormClose+42↑j
                mov     byte ptr [esi], 0

loc_480B74:                             ; CODE XREF: _TFormPerforator000001_FormClose+25↑j
                                        ; _TFormPerforator000001_FormClose+4C↑j ...
                pop     edi
                pop     esi
                pop     ebx
                retn
```

## `MenuExecMKAndStepClick` — `TFormPerforator000001` @ `0x480bc8`

```asm
_TFormPerforator000001_MenuExecMKAndStepClick proc near
                                        ; CODE XREF: _TFormPerforator000001_Timer1Timer+13↓p
                                        ; _TFormPerforator000001_SBStepClick↓p
                                        ; DATA XREF: ...
                push    ebx
                push    esi
                mov     ebx, eax
                mov     eax, ebx
                call    _TFormPerforator000001_Model
                mov     esi, [ebx+2F8h]
                mov     eax, esi
                call    sub_4735B8
                mov     edx, eax
                inc     edx
                mov     eax, esi        ; this
                call    sub_4735C4
                pop     esi
                pop     ebx
                retn
```

## `Model` — `TFormPerforator000001` @ `0x480e88`

```asm
_TFormPerforator000001_Model proc near  ; CODE XREF: _TFormPerforator000001_MenuExecMKAndStepClick+6↑p
                                        ; _TFormPerforator000001_SBStopClick↓p
                                        ; DATA XREF: ...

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
var_18          = byte ptr -18h
var_17          = byte ptr -17h
var_16          = byte ptr -16h
var_15          = byte ptr -15h
var_14          = byte ptr -14h
var_13          = byte ptr -13h
var_12          = byte ptr -12h
var_11          = byte ptr -11h
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_7           = byte ptr -7
var_6           = byte ptr -6
var_5           = byte ptr -5
var_4           = byte ptr -4
var_3           = byte ptr -3
var_2           = byte ptr -2
var_1           = byte ptr -1

                push    ebp
                mov     ebp, esp
                mov     ecx, 1Fh

loc_480E90:                             ; CODE XREF: _TFormPerforator000001_Model+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_480E90
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_C], edx
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_481D97
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebx+5E4h]
                mov     si, 0FFEFh
                call    @System@@CallDynaInst$qqrv ; System::__linkproc__ CallDynaInst(void)
                xor     edx, edx        ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                mov     byte ptr [ebx+612h], 0
                mov     eax, ebx
                call    sub_480BF0
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4CCh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+504h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                xor     esi, esi

loc_480EFA:                             ; CODE XREF: _TFormPerforator000001_Model+87↓j
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+esi*4+658h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                inc     esi
                cmp     esi, 10h
                jnz     short loc_480EFA
                cmp     byte ptr [ebx+610h], 0
                jz      short loc_480F5A
                mov     byte ptr [ebx+610h], 0
                mov     edx, offset _str_00000000_0.Text ; System::AnsiString
                mov     eax, [ebx+4CCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_00000000_0.Text ; System::AnsiString
                mov     eax, [ebx+504h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     esi, esi

loc_480F43:                             ; CODE XREF: _TFormPerforator000001_Model+D0↓j
                mov     edx, offset _str_00000000_0.Text ; System::AnsiString
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                inc     esi
                cmp     esi, 10h
                jnz     short loc_480F43

loc_480F5A:                             ; CODE XREF: _TFormPerforator000001_Model+90↑j
                mov     eax, [ebx+2F8h]
                call    sub_4735B8
                mov     [ebp+var_10], eax
                lea     ecx, [ebp+var_20]
                mov     eax, [ebx+2F8h]
                mov     eax, [eax+220h]
                mov     edx, [ebp+var_10]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     edx, [ebp+var_20] ; System::AnsiString
                mov     eax, [ebx+544h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     ecx, [ebp+var_24]
                mov     edx, [ebp+var_10]
                inc     edx
                mov     eax, [ebx+2F8h]
                mov     eax, [eax+220h]
                mov     esi, [eax]
                call    dword ptr [esi+0Ch]
                mov     eax, [ebp+var_24]
                push    eax
                mov     eax, ds:off_48B55C
                mov     eax, [eax]
                mov     eax, [eax+300h]
                mov     eax, [eax+208h] ; this
                mov     edx, 1          ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                push    offset _str___38.Text
                lea     eax, [ebp+var_28]
                push    eax
                lea     edx, [ebp+var_2C]
                mov     eax, [ebx+544h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_2C]
                mov     ecx, 2
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                push    [ebp+var_28]
                push    offset _str___38.Text
                lea     eax, [ebp+var_1C]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)
                xor     esi, esi

loc_48100C:                             ; CODE XREF: _TFormPerforator000001_Model+1BF↓j
                mov     eax, [ebx+esi*4+618h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_481043
                push    [ebp+var_1C]
                push    offset _str______.Text
                lea     edx, [ebp+var_30]
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                push    [ebp+var_30]
                lea     eax, [ebp+var_1C]
                mov     edx, 3
                call    @System@@LStrCatN$qqrv ; System::__linkproc__ LStrCatN(void)

loc_481043:                             ; CODE XREF: _TFormPerforator000001_Model+192↑j
                inc     esi
                cmp     esi, 10h
                jnz     short loc_48100C
                mov     eax, ds:off_48B55C
                mov     eax, [eax]
                mov     eax, [eax+2F8h]
                mov     ecx, [ebp+var_C]
                mov     edx, [ebp+var_1C]
                mov     esi, [eax]
                call    dword ptr [esi+0D4h]
                lea     eax, [ebp+var_34]
                push    eax
                mov     ecx, 4
                mov     edx, [ebp+var_10]
                mov     eax, [ebx+2F8h]
                call    sub_473500
                mov     eax, [ebp+var_34]
                call    sub_46F6FC
                mov     [ebp+var_11], al
                lea     eax, [ebp+var_38]
                push    eax
                mov     ecx, 2
                mov     edx, [ebp+var_10]
                mov     eax, [ebx+2F8h]
                call    sub_473500
                mov     eax, [ebp+var_38]
                call    sub_46F6FC
                mov     [ebp+var_12], al
                lea     eax, [ebp+var_3C]
                push    eax
                mov     ecx, 3
                mov     edx, [ebp+var_10]
                mov     eax, [ebx+2F8h]
                call    sub_473500
                mov     eax, [ebp+var_3C]
                call    sub_46F6FC
                mov     [ebp+var_13], al
                lea     eax, [ebp+var_40]
                push    eax
                mov     ecx, 5
                mov     edx, [ebp+var_10]
                mov     eax, [ebx+2F8h]
                call    sub_473500
                mov     eax, [ebp+var_40]
                call    sub_46F6FC
                mov     [ebp+var_14], al
                lea     eax, [ebp+var_44]
                push    eax
                mov     ecx, 6
                mov     edx, [ebp+var_10]
                mov     eax, [ebx+2F8h]
                call    sub_473500
                mov     eax, [ebp+var_44]
                call    sub_46F6FC
                mov     [ebp+var_15], al
                lea     eax, [ebp+var_48]
                push    eax
                mov     ecx, 7
                mov     edx, [ebp+var_10]
                mov     eax, [ebx+2F8h]
                call    sub_473500
                mov     eax, [ebp+var_48]
                call    sub_46F6FC
                mov     [ebp+var_16], al
                lea     eax, [ebp+var_4C]
                push    eax
                mov     ecx, 8
                mov     edx, [ebp+var_10]
                mov     eax, [ebx+2F8h]
                call    sub_473500
                mov     eax, [ebp+var_4C]
                call    sub_46F6FC
                mov     [ebp+var_1], al
                lea     eax, [ebp+var_50]
                push    eax
                mov     ecx, 9
                mov     edx, [ebp+var_10]
                mov     eax, [ebx+2F8h]
                call    sub_473500
                mov     eax, [ebp+var_50]
                call    sub_46F6FC
                mov     [ebp+var_18], al
                lea     eax, [ebp+var_54]
                push    eax
                mov     ecx, 0Ah
                mov     edx, [ebp+var_10]
                mov     eax, [ebx+2F8h]
                call    sub_473500
                mov     eax, [ebp+var_54]
                call    sub_46F6FC
                add     eax, eax
                push    eax
                lea     eax, [ebp+var_58]
                push    eax
                mov     ecx, 0Bh
                mov     edx, [ebp+var_10]
                mov     eax, [ebx+2F8h]
                call    sub_473500
                mov     eax, [ebp+var_58]
                call    sub_46F6FC
                pop     edx
                or      dl, al
                mov     [ebp+var_17], dl
                lea     edx, [ebp+var_5C]
                mov     eax, [ebx+4CCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_5C]
                call    sub_46F6FC
                mov     [ebp+var_7], al
                lea     ecx, [ebp+var_60]
                xor     eax, eax
                mov     al, [ebp+var_14]
                mov     edx, 8
                call    sub_46F840
                mov     edx, [ebp+var_60] ; System::AnsiString
                mov     eax, [ebx+504h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     eax, eax
                mov     al, [ebp+var_11]
                cmp     eax, 7          ; switch 8 cases
                ja      def_481202      ; jumptable 00481202 default case
                jmp     jpt_481202[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_481202      dd offset loc_481229    ; DATA XREF: _TFormPerforator000001_Model+37A↑r
                dd offset loc_481273    ; jump table for switch statement
                dd offset loc_4812D6
                dd offset loc_4812F5
                dd offset loc_48132D
                dd offset loc_481365
                dd offset loc_4813AC
                dd offset loc_4813DA
; ---------------------------------------------------------------------------

loc_481229:                             ; CODE XREF: _TFormPerforator000001_Model+37A↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481202↑o
                lea     edx, [ebp+var_64] ; jumptable 00481202 case 0
                movzx   esi, [ebp+var_15]
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_64]
                call    sub_46F6FC
                mov     [ebp+var_2], al
                mov     al, [ebp+var_7]
                mov     [ebp+var_3], al
                mov     eax, [ebx+esi*4+658h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00h
                mov     eax, [ebx+4CCh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     def_481202      ; jumptable 00481202 default case
; ---------------------------------------------------------------------------

loc_481273:                             ; CODE XREF: _TFormPerforator000001_Model+37A↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481202↑o
                lea     edx, [ebp+var_68] ; jumptable 00481202 case 1
                movzx   esi, [ebp+var_15]
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_68]
                call    sub_46F6FC
                mov     [ebp+var_2], al
                lea     edx, [ebp+var_6C]
                movzx   edi, [ebp+var_16]
                mov     eax, [ebx+edi*4+658h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_6C]
                call    sub_46F6FC
                mov     [ebp+var_3], al
                mov     eax, [ebx+esi*4+658h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     eax, [ebx+edi*4+658h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     def_481202      ; jumptable 00481202 default case
; ---------------------------------------------------------------------------

loc_4812D6:                             ; CODE XREF: _TFormPerforator000001_Model+37A↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481202↑o
                mov     [ebp+var_2], 0  ; jumptable 00481202 case 2
                mov     al, [ebp+var_7]
                mov     [ebp+var_3], al
                mov     edx, 0FF00h
                mov     eax, [ebx+4CCh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     def_481202      ; jumptable 00481202 default case
; ---------------------------------------------------------------------------

loc_4812F5:                             ; CODE XREF: _TFormPerforator000001_Model+37A↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481202↑o
                mov     [ebp+var_2], 0  ; jumptable 00481202 case 3
                lea     edx, [ebp+var_70]
                movzx   esi, [ebp+var_16]
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_70]
                call    sub_46F6FC
                mov     [ebp+var_3], al
                mov     eax, [ebx+esi*4+658h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     def_481202      ; jumptable 00481202 default case
; ---------------------------------------------------------------------------

loc_48132D:                             ; CODE XREF: _TFormPerforator000001_Model+37A↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481202↑o
                mov     [ebp+var_2], 0  ; jumptable 00481202 case 4
                lea     edx, [ebp+var_74]
                movzx   esi, [ebp+var_15]
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_74]
                call    sub_46F6FC
                mov     [ebp+var_3], al
                mov     eax, [ebx+esi*4+658h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     def_481202      ; jumptable 00481202 default case
; ---------------------------------------------------------------------------

loc_481365:                             ; CODE XREF: _TFormPerforator000001_Model+37A↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481202↑o
                mov     al, [ebp+var_14] ; jumptable 00481202 case 5
                mov     [ebp+var_2], al
                lea     edx, [ebp+var_78]
                movzx   esi, [ebp+var_15]
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_78]
                call    sub_46F6FC
                mov     [ebp+var_3], al
                mov     edx, 0FF00h
                mov     eax, [ebx+504h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     eax, [ebx+esi*4+658h]
                mov     edx, 0FF00h
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short def_481202 ; jumptable 00481202 default case
; ---------------------------------------------------------------------------

loc_4813AC:                             ; CODE XREF: _TFormPerforator000001_Model+37A↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481202↑o
                mov     al, [ebp+var_14] ; jumptable 00481202 case 6
                mov     [ebp+var_2], al
                mov     al, [ebp+var_7]
                mov     [ebp+var_3], al
                mov     edx, 0FF00h
                mov     eax, [ebx+504h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                mov     edx, 0FF00h
                mov     eax, [ebx+4CCh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short def_481202 ; jumptable 00481202 default case
; ---------------------------------------------------------------------------

loc_4813DA:                             ; CODE XREF: _TFormPerforator000001_Model+37A↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481202↑o
                mov     al, [ebp+var_14] ; jumptable 00481202 case 7
                mov     [ebp+var_2], al
                mov     [ebp+var_3], 0
                mov     edx, 0FF00h
                mov     eax, [ebx+504h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

def_481202:                             ; CODE XREF: _TFormPerforator000001_Model+374↑j
                                        ; _TFormPerforator000001_Model+3E6↑j ...
                mov     [ebp+var_5], 0  ; jumptable 00481202 default case
                mov     [ebp+var_6], 0
                xor     eax, eax
                mov     al, [ebp+var_13]
                cmp     eax, 7          ; switch 8 cases
                ja      def_48140A      ; jumptable 0048140A default case
                jmp     jpt_48140A[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_48140A      dd offset loc_481431    ; DATA XREF: _TFormPerforator000001_Model+582↑r
                dd offset loc_48145D    ; jump table for switch statement
                dd offset loc_481486
                dd offset loc_4814AF
                dd offset loc_4814BA
                dd offset loc_4814C5
                dd offset loc_4814D2
                dd offset loc_4814DD
; ---------------------------------------------------------------------------

loc_481431:                             ; CODE XREF: _TFormPerforator000001_Model+582↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_48140A↑o
                push    ax              ; jumptable 0048140A case 0
                pushfw
                clc
                cmp     [ebp+var_1], 0
                jz      short loc_48143D
                stc

loc_48143D:                             ; CODE XREF: _TFormPerforator000001_Model+5B2↑j
                mov     al, [ebp+var_2]
                mov     ah, [ebp+var_3]
                adc     al, ah
                mov     [ebp+var_4], al
                jnb     short loc_48144E
                mov     [ebp+var_5], 1

loc_48144E:                             ; CODE XREF: _TFormPerforator000001_Model+5C0↑j
                jno     short loc_481454
                mov     [ebp+var_6], 1

loc_481454:                             ; CODE XREF: _TFormPerforator000001_Model:loc_48144E↑j
                popfw
                pop     ax
                jmp     def_48140A      ; jumptable 0048140A default case
; ---------------------------------------------------------------------------

loc_48145D:                             ; CODE XREF: _TFormPerforator000001_Model+582↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_48140A↑o
                push    ax              ; jumptable 0048140A case 1
                pushfw
                clc
                cmp     [ebp+var_1], 0
                jnz     short loc_481469
                stc

loc_481469:                             ; CODE XREF: _TFormPerforator000001_Model+5DE↑j
                mov     al, [ebp+var_3]
                mov     ah, [ebp+var_2]
                sbb     al, ah
                mov     [ebp+var_4], al
                jnb     short loc_48147A
                mov     [ebp+var_5], 1

loc_48147A:                             ; CODE XREF: _TFormPerforator000001_Model+5EC↑j
                jno     short loc_481480
                mov     [ebp+var_6], 1

loc_481480:                             ; CODE XREF: _TFormPerforator000001_Model:loc_48147A↑j
                popfw
                pop     ax
                jmp     short def_48140A ; jumptable 0048140A default case
; ---------------------------------------------------------------------------

loc_481486:                             ; CODE XREF: _TFormPerforator000001_Model+582↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_48140A↑o
                push    ax              ; jumptable 0048140A case 2
                pushfw
                clc
                cmp     [ebp+var_1], 0
                jnz     short loc_481492
                stc

loc_481492:                             ; CODE XREF: _TFormPerforator000001_Model+607↑j
                mov     al, [ebp+var_2]
                mov     ah, [ebp+var_3]
                sbb     al, ah
                mov     [ebp+var_4], al
                jnb     short loc_4814A3
                mov     [ebp+var_5], 1

loc_4814A3:                             ; CODE XREF: _TFormPerforator000001_Model+615↑j
                jno     short loc_4814A9
                mov     [ebp+var_6], 1

loc_4814A9:                             ; CODE XREF: _TFormPerforator000001_Model:loc_4814A3↑j
                popfw
                pop     ax
                jmp     short def_48140A ; jumptable 0048140A default case
; ---------------------------------------------------------------------------

loc_4814AF:                             ; CODE XREF: _TFormPerforator000001_Model+582↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_48140A↑o
                mov     al, [ebp+var_2] ; jumptable 0048140A case 3
                or      al, [ebp+var_3]
                mov     [ebp+var_4], al
                jmp     short def_48140A ; jumptable 0048140A default case
; ---------------------------------------------------------------------------

loc_4814BA:                             ; CODE XREF: _TFormPerforator000001_Model+582↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_48140A↑o
                mov     al, [ebp+var_2] ; jumptable 0048140A case 4
                and     al, [ebp+var_3]
                mov     [ebp+var_4], al
                jmp     short def_48140A ; jumptable 0048140A default case
; ---------------------------------------------------------------------------

loc_4814C5:                             ; CODE XREF: _TFormPerforator000001_Model+582↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_48140A↑o
                mov     al, [ebp+var_2] ; jumptable 0048140A case 5
                not     al
                and     al, [ebp+var_3]
                mov     [ebp+var_4], al
                jmp     short def_48140A ; jumptable 0048140A default case
; ---------------------------------------------------------------------------

loc_4814D2:                             ; CODE XREF: _TFormPerforator000001_Model+582↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_48140A↑o
                mov     al, [ebp+var_2] ; jumptable 0048140A case 6
                xor     al, [ebp+var_3]
                mov     [ebp+var_4], al
                jmp     short def_48140A ; jumptable 0048140A default case
; ---------------------------------------------------------------------------

loc_4814DD:                             ; CODE XREF: _TFormPerforator000001_Model+582↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_48140A↑o
                mov     al, [ebp+var_2] ; jumptable 0048140A case 7
                xor     al, [ebp+var_3]
                not     al
                mov     [ebp+var_4], al

def_48140A:                             ; CODE XREF: _TFormPerforator000001_Model+57C↑j
                                        ; _TFormPerforator000001_Model+5D0↑j ...
                cmp     [ebp+var_5], 0  ; jumptable 0048140A default case
                jz      short loc_481500
                mov     edx, offset _str_1_5.Text ; System::AnsiString
                mov     eax, [ebx+4B0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     short loc_481510
; ---------------------------------------------------------------------------

loc_481500:                             ; CODE XREF: _TFormPerforator000001_Model+664↑j
                mov     edx, offset _str_0_8.Text ; System::AnsiString
                mov     eax, [ebx+4B0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_481510:                             ; CODE XREF: _TFormPerforator000001_Model+676↑j
                cmp     [ebp+var_6], 0
                jz      short loc_481528
                mov     edx, offset _str_1_5.Text ; System::AnsiString
                mov     eax, [ebx+4ACh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     short loc_481538
; ---------------------------------------------------------------------------

loc_481528:                             ; CODE XREF: _TFormPerforator000001_Model+68C↑j
                mov     edx, offset _str_0_8.Text ; System::AnsiString
                mov     eax, [ebx+4ACh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_481538:                             ; CODE XREF: _TFormPerforator000001_Model+69E↑j
                lea     ecx, [ebp+var_7C]
                xor     eax, eax
                mov     al, [ebp+var_4]
                shr     eax, 7
                and     ax, 1
                mov     edx, 1
                call    sub_46F840
                mov     edx, [ebp+var_7C] ; System::AnsiString
                mov     eax, [ebx+4A4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                cmp     [ebp+var_4], 0
                jnz     short loc_481577
                mov     edx, offset _str_1_5.Text ; System::AnsiString
                mov     eax, [ebx+4A8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     short loc_481587
; ---------------------------------------------------------------------------

loc_481577:                             ; CODE XREF: _TFormPerforator000001_Model+6DB↑j
                mov     edx, offset _str_0_8.Text ; System::AnsiString
                mov     eax, [ebx+4A8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_481587:                             ; CODE XREF: _TFormPerforator000001_Model+6ED↑j
                lea     edx, [ebp+var_80]
                mov     eax, [ebx+4B0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_80]
                push    eax
                lea     edx, [ebp+var_84]
                mov     eax, [ebx+490h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_84]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_4815CA
                mov     edx, 0FFFFh
                mov     eax, [ebx+4B0h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_4815DA
; ---------------------------------------------------------------------------

loc_4815CA:                             ; CODE XREF: _TFormPerforator000001_Model+72E↑j
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4B0h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_4815DA:                             ; CODE XREF: _TFormPerforator000001_Model+740↑j
                lea     edx, [ebp+var_88]
                mov     eax, [ebx+4ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_88]
                push    eax
                lea     edx, [ebp+var_8C]
                mov     eax, [ebx+48Ch] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_8C]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_481623
                mov     edx, 0FFFFh
                mov     eax, [ebx+4ACh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_481633
; ---------------------------------------------------------------------------

loc_481623:                             ; CODE XREF: _TFormPerforator000001_Model+787↑j
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4ACh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_481633:                             ; CODE XREF: _TFormPerforator000001_Model+799↑j
                lea     edx, [ebp+var_90]
                mov     eax, [ebx+4A4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_90]
                push    eax
                lea     edx, [ebp+var_94]
                mov     eax, [ebx+47Ch] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_94]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_48167C
                mov     edx, 0FFFFh
                mov     eax, [ebx+4A4h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_48168C
; ---------------------------------------------------------------------------

loc_48167C:                             ; CODE XREF: _TFormPerforator000001_Model+7E0↑j
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4A4h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_48168C:                             ; CODE XREF: _TFormPerforator000001_Model+7F2↑j
                lea     edx, [ebp+var_98]
                mov     eax, [ebx+4A8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_98]
                push    eax
                lea     edx, [ebp+var_9C]
                mov     eax, [ebx+488h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_9C]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_4816D5
                mov     edx, 0FFFFh
                mov     eax, [ebx+4A8h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_4816E5
; ---------------------------------------------------------------------------

loc_4816D5:                             ; CODE XREF: _TFormPerforator000001_Model+839↑j
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4A8h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_4816E5:                             ; CODE XREF: _TFormPerforator000001_Model+84B↑j
                cmp     [ebp+var_18], 1
                jnz     short loc_4816FD
                mov     edx, offset _str_ZZZZZZZZ.Text ; System::AnsiString
                mov     eax, [ebx+4C8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     short loc_481753
; ---------------------------------------------------------------------------

loc_4816FD:                             ; CODE XREF: _TFormPerforator000001_Model+861↑j
                cmp     [ebp+var_12], 2
                jnz     short loc_48172D
                lea     edx, [ebp+var_A0]
                xor     eax, eax
                mov     al, [ebp+var_15]
                mov     eax, [ebx+eax*4+658h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_A0] ; System::AnsiString
                mov     eax, [ebx+4C8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                jmp     short loc_481753
; ---------------------------------------------------------------------------

loc_48172D:                             ; CODE XREF: _TFormPerforator000001_Model+879↑j
                lea     ecx, [ebp+var_A4]
                xor     eax, eax
                mov     al, [ebp+var_4]
                mov     edx, 8
                call    sub_46F840
                mov     edx, [ebp+var_A4] ; System::AnsiString
                mov     eax, [ebx+4C8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_481753:                             ; CODE XREF: _TFormPerforator000001_Model+873↑j
                                        ; _TFormPerforator000001_Model+8A3↑j
                mov     al, [ebp+var_12]
                sub     al, 4
                jnb     short loc_48179A
                mov     edx, offset _str_Z.Text ; System::AnsiString
                mov     eax, [ebx+4BCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Z.Text ; System::AnsiString
                mov     eax, [ebx+4B4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Z.Text ; System::AnsiString
                mov     eax, [ebx+4C0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_Z.Text ; System::AnsiString
                mov     eax, [ebx+4B8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_48179A:                             ; CODE XREF: _TFormPerforator000001_Model+8D0↑j
                mov     al, [ebp+var_12]
                add     al, 0FCh
                sub     al, 2
                jnb     loc_4818CE
                mov     al, [ebp+var_7]
                and     al, 1
                and     eax, 0FFh
                lea     ecx, [ebp+var_A8]
                mov     edx, 1
                call    sub_46F840
                mov     edx, [ebp+var_A8] ; System::AnsiString
                mov     eax, [ebx+4BCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     al, [ebp+var_4]
                and     al, 1
                and     eax, 0FFh
                lea     ecx, [ebp+var_AC]
                mov     edx, 1
                call    sub_46F840
                mov     edx, [ebp+var_AC] ; System::AnsiString
                mov     eax, [ebx+4B4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     al, [ebp+var_17]
                sub     al, 1
                jb      short loc_481810
                jz      short loc_48182A
                dec     al
                jz      short loc_481844
                dec     al
                jz      short loc_48185D
                jmp     short loc_481874
; ---------------------------------------------------------------------------

loc_481810:                             ; CODE XREF: _TFormPerforator000001_Model+97A↑j
                pushfw
                push    ax
                mov     al, [ebp+var_4]
                mov     ah, [ebp+var_7]
                shr     al, 1
                shr     ah, 1
                mov     [ebp+var_4], al
                mov     [ebp+var_7], ah
                pop     ax
                popfw
                jmp     short loc_481874
; ---------------------------------------------------------------------------

loc_48182A:                             ; CODE XREF: _TFormPerforator000001_Model+97C↑j
                pushfw
                push    ax
                mov     al, [ebp+var_4]
                mov     ah, [ebp+var_7]
                ror     al, 1
                ror     ah, 1
                mov     [ebp+var_4], al
                mov     [ebp+var_7], ah
                pop     ax
                popfw
                jmp     short loc_481874
; ---------------------------------------------------------------------------

loc_481844:                             ; CODE XREF: _TFormPerforator000001_Model+980↑j
                pushfw
                push    ax
                mov     ah, [ebp+var_4]
                mov     al, [ebp+var_7]
                ror     ax, 1
                mov     [ebp+var_7], al
                mov     [ebp+var_4], ah
                pop     ax
                popfw
                jmp     short loc_481874
; ---------------------------------------------------------------------------

loc_48185D:                             ; CODE XREF: _TFormPerforator000001_Model+984↑j
                pushfw
                push    ax
                mov     ah, [ebp+var_4]
                mov     al, [ebp+var_7]
                sar     ax, 1
                mov     [ebp+var_7], al
                mov     [ebp+var_4], ah
                pop     ax
                popfw

loc_481874:                             ; CODE XREF: _TFormPerforator000001_Model+986↑j
                                        ; _TFormPerforator000001_Model+9A0↑j ...
                lea     ecx, [ebp+var_B0]
                xor     eax, eax
                mov     al, [ebp+var_7]
                shr     eax, 7
                and     ax, 1
                mov     edx, 1
                call    sub_46F840
                mov     edx, [ebp+var_B0] ; System::AnsiString
                mov     eax, [ebx+4C0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     ecx, [ebp+var_B4]
                xor     eax, eax
                mov     al, [ebp+var_4]
                shr     eax, 7
                and     ax, 1
                mov     edx, 1
                call    sub_46F840
                mov     edx, [ebp+var_B4] ; System::AnsiString
                mov     eax, [ebx+4B8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_4818CE:                             ; CODE XREF: _TFormPerforator000001_Model+919↑j
                mov     al, [ebp+var_12]
                add     al, 0FAh
                sub     al, 2
                jnb     loc_4819F0
                lea     ecx, [ebp+var_B8]
                xor     eax, eax
                mov     al, [ebp+var_7]
                shr     eax, 7
                and     ax, 1
                mov     edx, 1
                call    sub_46F840
                mov     edx, [ebp+var_B8] ; System::AnsiString
                mov     eax, [ebx+4C0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                lea     ecx, [ebp+var_BC]
                xor     eax, eax
                mov     al, [ebp+var_4]
                shr     eax, 7
                and     ax, 1
                mov     edx, 1
                call    sub_46F840
                mov     edx, [ebp+var_BC] ; System::AnsiString
                mov     eax, [ebx+4B8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     al, [ebp+var_17]
                sub     al, 1
                jb      short loc_481948
                jz      short loc_481950
                dec     al
                jz      short loc_48196A
                dec     al
                jz      short loc_481983
                jmp     short loc_48199A
; ---------------------------------------------------------------------------

loc_481948:                             ; CODE XREF: _TFormPerforator000001_Model+AB2↑j
                shl     [ebp+var_4], 1
                shl     [ebp+var_7], 1
                jmp     short loc_48199A
; ---------------------------------------------------------------------------

loc_481950:                             ; CODE XREF: _TFormPerforator000001_Model+AB4↑j
                pushfw
                push    ax
                mov     al, [ebp+var_4]
                mov     ah, [ebp+var_7]
                rol     al, 1
                rol     ah, 1
                mov     [ebp+var_4], al
                mov     [ebp+var_7], ah
                pop     ax
                popfw
                jmp     short loc_48199A
; ---------------------------------------------------------------------------

loc_48196A:                             ; CODE XREF: _TFormPerforator000001_Model+AB8↑j
                pushfw
                push    ax
                mov     ah, [ebp+var_4]
                mov     al, [ebp+var_7]
                rol     ax, 1
                mov     [ebp+var_7], al
                mov     [ebp+var_4], ah
                pop     ax
                popfw
                jmp     short loc_48199A
; ---------------------------------------------------------------------------

loc_481983:                             ; CODE XREF: _TFormPerforator000001_Model+ABC↑j
                pushfw
                push    ax
                mov     ah, [ebp+var_4]
                mov     al, [ebp+var_7]
                shl     ax, 1
                mov     [ebp+var_7], al
                mov     [ebp+var_4], ah
                pop     ax
                popfw

loc_48199A:                             ; CODE XREF: _TFormPerforator000001_Model+ABE↑j
                                        ; _TFormPerforator000001_Model+AC6↑j ...
                mov     al, [ebp+var_7]
                and     al, 1
                and     eax, 0FFh
                lea     ecx, [ebp+var_C0]
                mov     edx, 1
                call    sub_46F840
                mov     edx, [ebp+var_C0] ; System::AnsiString
                mov     eax, [ebx+4BCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     al, [ebp+var_4]
                and     al, 1
                and     eax, 0FFh
                lea     ecx, [ebp+var_C4]
                mov     edx, 1
                call    sub_46F840
                mov     edx, [ebp+var_C4] ; System::AnsiString
                mov     eax, [ebx+4B4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)

loc_4819F0:                             ; CODE XREF: _TFormPerforator000001_Model+A4D↑j
                lea     edx, [ebp+var_C8]
                mov     eax, [ebx+4C0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C8]
                push    eax
                lea     edx, [ebp+var_CC]
                mov     eax, [ebx+4A0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_CC]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_481A39
                mov     edx, 0FFFFh
                mov     eax, [ebx+4C0h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_481A49
; ---------------------------------------------------------------------------

loc_481A39:                             ; CODE XREF: _TFormPerforator000001_Model+B9D↑j
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4C0h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_481A49:                             ; CODE XREF: _TFormPerforator000001_Model+BAF↑j
                lea     edx, [ebp+var_D0]
                mov     eax, [ebx+4BCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_D0]
                push    eax
                lea     edx, [ebp+var_D4]
                mov     eax, [ebx+49Ch] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_D4]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_481A92
                mov     edx, 0FFFFh
                mov     eax, [ebx+4BCh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_481AA2
; ---------------------------------------------------------------------------

loc_481A92:                             ; CODE XREF: _TFormPerforator000001_Model+BF6↑j
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4BCh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_481AA2:                             ; CODE XREF: _TFormPerforator000001_Model+C08↑j
                lea     edx, [ebp+var_D8]
                mov     eax, [ebx+4B8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_D8]
                push    eax
                lea     edx, [ebp+var_DC]
                mov     eax, [ebx+498h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_DC]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_481AEB
                mov     edx, 0FFFFh
                mov     eax, [ebx+4B8h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_481AFB
; ---------------------------------------------------------------------------

loc_481AEB:                             ; CODE XREF: _TFormPerforator000001_Model+C4F↑j
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4B8h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_481AFB:                             ; CODE XREF: _TFormPerforator000001_Model+C61↑j
                lea     edx, [ebp+var_E0]
                mov     eax, [ebx+4B4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_E0]
                push    eax
                lea     edx, [ebp+var_E4]
                mov     eax, [ebx+494h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     edx, [ebp+var_E4]
                pop     eax
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_481B44
                mov     edx, 0FFFFh
                mov     eax, [ebx+4B4h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short loc_481B54
; ---------------------------------------------------------------------------

loc_481B44:                             ; CODE XREF: _TFormPerforator000001_Model+CA8↑j
                mov     edx, 0FF00000Fh
                mov     eax, [ebx+4B4h]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

loc_481B54:                             ; CODE XREF: _TFormPerforator000001_Model+CBA↑j
                xor     eax, eax
                mov     al, [ebp+var_12]
                cmp     eax, 7          ; switch 8 cases
                ja      def_481B62      ; jumptable 00481B62 default case, case 1
                jmp     jpt_481B62[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_481B62      dd offset loc_481B89    ; DATA XREF: _TFormPerforator000001_Model+CDA↑r
                dd offset def_481B62    ; jump table for switch statement
                dd offset loc_481BC4
                dd offset loc_481C05
                dd offset loc_481C46
                dd offset loc_481CBA
                dd offset loc_481C46
                dd offset loc_481CBA
; ---------------------------------------------------------------------------

loc_481B89:                             ; CODE XREF: _TFormPerforator000001_Model+CDA↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481B62↑o
                lea     ecx, [ebp+var_E8] ; jumptable 00481B62 case 0
                xor     eax, eax
                mov     al, [ebp+var_4]
                mov     edx, 8
                call    sub_46F840
                mov     edx, [ebp+var_E8] ; System::AnsiString
                mov     eax, [ebx+4CCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, 0FFFFh
                mov     eax, [ebx+4CCh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     def_481B62      ; jumptable 00481B62 default case, case 1
; ---------------------------------------------------------------------------

loc_481BC4:                             ; CODE XREF: _TFormPerforator000001_Model+CDA↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481B62↑o
                lea     ecx, [ebp+var_EC] ; jumptable 00481B62 case 2
                xor     eax, eax
                mov     al, [ebp+var_4]
                mov     edx, 8
                call    sub_46F840
                mov     edx, [ebp+var_EC] ; System::AnsiString
                movzx   esi, [ebp+var_16]
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebx+esi*4+658h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     def_481B62      ; jumptable 00481B62 default case, case 1
; ---------------------------------------------------------------------------

loc_481C05:                             ; CODE XREF: _TFormPerforator000001_Model+CDA↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481B62↑o
                lea     ecx, [ebp+var_F0] ; jumptable 00481B62 case 3
                xor     eax, eax
                mov     al, [ebp+var_4]
                mov     edx, 8
                call    sub_46F840
                mov     edx, [ebp+var_F0] ; System::AnsiString
                movzx   esi, [ebp+var_16]
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebx+esi*4+658h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     def_481B62      ; jumptable 00481B62 default case, case 1
; ---------------------------------------------------------------------------

loc_481C46:                             ; CODE XREF: _TFormPerforator000001_Model+CDA↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481B62↑o
                lea     ecx, [ebp+var_F4] ; jumptable 00481B62 cases 4,6
                xor     eax, eax
                mov     al, [ebp+var_4]
                mov     edx, 8
                call    sub_46F840
                mov     edx, [ebp+var_F4] ; System::AnsiString
                movzx   esi, [ebp+var_16]
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebx+esi*4+658h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                lea     ecx, [ebp+var_F8]
                xor     eax, eax
                mov     al, [ebp+var_7]
                mov     edx, 8
                call    sub_46F840
                mov     edx, [ebp+var_F8] ; System::AnsiString
                mov     eax, [ebx+4CCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, 0FFFFh
                mov     eax, [ebx+4CCh]
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)
                jmp     short def_481B62 ; jumptable 00481B62 default case, case 1
; ---------------------------------------------------------------------------

loc_481CBA:                             ; CODE XREF: _TFormPerforator000001_Model+CDA↑j
                                        ; DATA XREF: _TFormPerforator000001_Model:jpt_481B62↑o
                lea     ecx, [ebp+var_FC] ; jumptable 00481B62 cases 5,7
                xor     eax, eax
                mov     al, [ebp+var_4]
                mov     edx, 8
                call    sub_46F840
                mov     edx, [ebp+var_FC] ; System::AnsiString
                movzx   esi, [ebp+var_16]
                mov     eax, [ebx+esi*4+658h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     eax, [ebx+esi*4+658h]
                mov     edx, 0FFFFh
                call    @Controls@TControl@SetColor$qqr15Graphics@TColor ; Controls::TControl::SetColor(Graphics::TColor)

def_481B62:                             ; CODE XREF: _TFormPerforator000001_Model+CD4↑j
                                        ; _TFormPerforator000001_Model+CDA↑j ...
                mov     byte ptr [ebx+612h], 1 ; jumptable 00481B62 default case, case 1
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_481DA1

loc_481D0A:                             ; CODE XREF: _TFormPerforator000001_Model+F14↓j
                lea     eax, [ebp+var_FC]
                mov     edx, 6
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_E4]
                mov     edx, 8
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_C4]
                mov     edx, 9
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_A0]
                mov     edx, 9
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_7C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_78]
                mov     edx, 6
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_60]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_5C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_58]
                mov     edx, 0Ah
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_30]
                mov     edx, 3
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_24]
                mov     edx, 3
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_481D97:                             ; DATA XREF: _TFormPerforator000001_Model+1B↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     loc_481D0A
; ---------------------------------------------------------------------------

loc_481DA1:                             ; CODE XREF: _TFormPerforator000001_Model+F0E↑j
                                        ; DATA XREF: _TFormPerforator000001_Model+E7D↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `MenuCutClick` — `TFormPerforator000001` @ `0x481e10`

```asm
_TFormPerforator000001_MenuCutClick proc near
                                        ; CODE XREF: _TFormPerforator000001_SBCutClick↓p
                                        ; _TFormPerforator000001_PopupCutClick↓p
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
                push    offset loc_481E9E
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46F544
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_481E63
                mov     eax, esi        ; this
                call    sub_4726CC
                lea     ecx, [ebp+var_4]
                mov     edx, [ebx+698h]
                mov     eax, [ebx+2F8h]
                call    sub_473A54
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_482EE8

loc_481E63:                             ; CODE XREF: _TFormPerforator000001_MenuCutClick+2C↑j
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_43DB28
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_481E88
                mov     eax, esi        ; this
                call    @Stdctrls@TCustomEdit@CutToClipboard$qqrv ; Stdctrls::TCustomEdit::CutToClipboard(void)
                mov     eax, ebx        ; this
                call    _TFormPerforator000001_CheckEdit1

loc_481E88:                             ; CODE XREF: _TFormPerforator000001_MenuCutClick+68↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_481EA5

loc_481E95:                             ; CODE XREF: _TFormPerforator000001_MenuCutClick+93↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_481E9E:                             ; DATA XREF: _TFormPerforator000001_MenuCutClick+C↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_481E95
; ---------------------------------------------------------------------------

loc_481EA5:                             ; CODE XREF: _TFormPerforator000001_MenuCutClick+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_MenuCutClick+80↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuCopyClick` — `TFormPerforator000001` @ `0x481eac`

```asm
_TFormPerforator000001_MenuCopyClick proc near
                                        ; CODE XREF: _TFormPerforator000001_SBCopyClick↓p
                                        ; _TFormPerforator000001_PopupCopyClick↓p
                                        ; DATA XREF: ...
                push    ebx
                push    esi
                mov     ebx, eax
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46F544
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_481ECE
                mov     eax, esi
                call    sub_472468

loc_481ECE:                             ; CODE XREF: _TFormPerforator000001_MenuCopyClick+19↑j
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_43DB28
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_481EF3
                mov     eax, esi        ; this
                call    @Stdctrls@TCustomEdit@CopyToClipboard$qqrv ; Stdctrls::TCustomEdit::CopyToClipboard(void)
                mov     eax, ebx        ; this
                call    _TFormPerforator000001_CheckEdit1

loc_481EF3:                             ; CODE XREF: _TFormPerforator000001_MenuCopyClick+37↑j
                pop     esi
                pop     ebx
                retn
```

## `MenuPasteClick` — `TFormPerforator000001` @ `0x481ef8`

```asm
_TFormPerforator000001_MenuPasteClick proc near
                                        ; CODE XREF: _TFormPerforator000001_SBPasteClick↓p
                                        ; _TFormPerforator000001_PopupPasteClick↓p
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
                push    offset loc_481F95
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46F544
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_481F5A
                mov     eax, esi        ; this
                call    sub_4726E0
                mov     eax, [ebx+2F8h]
                call    sub_4735B8
                mov     esi, eax
                mov     [ebx+698h], esi
                lea     ecx, [ebp+var_4]
                mov     edx, esi
                mov     eax, [ebx+2F8h]
                call    sub_473A54
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_482EE8

loc_481F5A:                             ; CODE XREF: _TFormPerforator000001_MenuPasteClick+2C↑j
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_43DB28
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_481F7F
                mov     eax, esi        ; this
                call    @Stdctrls@TCustomEdit@PasteFromClipboard$qqrv ; Stdctrls::TCustomEdit::PasteFromClipboard(void)
                mov     eax, ebx        ; this
                call    _TFormPerforator000001_CheckEdit1

loc_481F7F:                             ; CODE XREF: _TFormPerforator000001_MenuPasteClick+77↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_481F9C

loc_481F8C:                             ; CODE XREF: _TFormPerforator000001_MenuPasteClick+A2↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_481F95:                             ; DATA XREF: _TFormPerforator000001_MenuPasteClick+C↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_481F8C
; ---------------------------------------------------------------------------

loc_481F9C:                             ; CODE XREF: _TFormPerforator000001_MenuPasteClick+9C↑j
                                        ; DATA XREF: _TFormPerforator000001_MenuPasteClick+8F↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuClearClick` — `TFormPerforator000001` @ `0x481fa4`

```asm
_TFormPerforator000001_MenuClearClick proc near
                                        ; CODE XREF: _TFormPerforator000001_SBClearClick↓p
                                        ; _TFormPerforator000001_PopupClearClick↓p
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
                push    offset loc_482059
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46F544
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_481FF7
                mov     eax, esi        ; this
                call    sub_471FE4
                lea     ecx, [ebp+var_4]
                mov     edx, [ebx+698h]
                mov     eax, [ebx+2F8h]
                call    sub_473A54
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_482EE8

loc_481FF7:                             ; CODE XREF: _TFormPerforator000001_MenuClearClick+2C↑j
                mov     eax, [ebx+220h]
                mov     edx, off_43DB28
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_482043
                mov     eax, [ebx+568h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                test    eax, eax
                jnz     short loc_482031
                mov     edx, 1
                mov     eax, [ebx+568h]
                mov     ecx, [eax]
                call    dword ptr [ecx+0D8h]

loc_482031:                             ; CODE XREF: _TFormPerforator000001_MenuClearClick+78↑j
                mov     eax, [ebx+220h] ; this
                call    @Stdctrls@TCustomEdit@ClearSelection$qqrv ; Stdctrls::TCustomEdit::ClearSelection(void)
                mov     eax, ebx        ; this
                call    _TFormPerforator000001_CheckEdit1

loc_482043:                             ; CODE XREF: _TFormPerforator000001_MenuClearClick+66↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_482060

loc_482050:                             ; CODE XREF: _TFormPerforator000001_MenuClearClick+BA↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_482059:                             ; DATA XREF: _TFormPerforator000001_MenuClearClick+C↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_482050
; ---------------------------------------------------------------------------

loc_482060:                             ; CODE XREF: _TFormPerforator000001_MenuClearClick+B4↑j
                                        ; DATA XREF: _TFormPerforator000001_MenuClearClick+A7↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuDelLineClick` — `TFormPerforator000001` @ `0x482068`

```asm
_TFormPerforator000001_MenuDelLineClick proc near ; DATA XREF: CODE:0047CA93↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                push    esi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_4820D1
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46F544
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_4820BB
                mov     eax, esi        ; this
                call    sub_4729C8
                lea     ecx, [ebp+var_4]
                mov     edx, [ebx+698h]
                mov     eax, [ebx+2F8h]
                call    sub_473A54
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_482EE8

loc_4820BB:                             ; CODE XREF: _TFormPerforator000001_MenuDelLineClick+2C↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_4820D8

loc_4820C8:                             ; CODE XREF: _TFormPerforator000001_MenuDelLineClick+6E↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_4820D1:                             ; DATA XREF: _TFormPerforator000001_MenuDelLineClick+C↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_4820C8
; ---------------------------------------------------------------------------

loc_4820D8:                             ; CODE XREF: _TFormPerforator000001_MenuDelLineClick+68↑j
                                        ; DATA XREF: _TFormPerforator000001_MenuDelLineClick+5B↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuInsLineClick` — `TFormPerforator000001` @ `0x4820e0`

```asm
_TFormPerforator000001_MenuInsLineClick proc near ; DATA XREF: CODE:0047CAAA↑o

var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    ebx
                push    esi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_482149
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46F544
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_482133
                mov     eax, esi        ; this
                call    sub_473190
                lea     ecx, [ebp+var_4]
                mov     edx, [ebx+698h]
                mov     eax, [ebx+2F8h]
                call    sub_473A54
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_482EE8

loc_482133:                             ; CODE XREF: _TFormPerforator000001_MenuInsLineClick+2C↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_482150

loc_482140:                             ; CODE XREF: _TFormPerforator000001_MenuInsLineClick+6E↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_482149:                             ; DATA XREF: _TFormPerforator000001_MenuInsLineClick+C↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_482140
; ---------------------------------------------------------------------------

loc_482150:                             ; CODE XREF: _TFormPerforator000001_MenuInsLineClick+68↑j
                                        ; DATA XREF: _TFormPerforator000001_MenuInsLineClick+5B↑o
                pop     esi
                pop     ebx
                pop     ecx
                pop     ebp
                retn
```

## `MenuSetBreakpointClick` — `TFormPerforator000001` @ `0x482158`

```asm
_TFormPerforator000001_MenuSetBreakpointClick proc near
                                        ; CODE XREF: _TFormPerforator000001_SBBreakPointClick↓p
                                        ; DATA XREF: CODE:0047CAC1↑o
                mov     eax, [eax+2F8h] ; this
                call    sub_473798
                retn
```

## `MenuExecMPClick` — `TFormPerforator000001` @ `0x482164`

```asm
_TFormPerforator000001_MenuExecMPClick proc near
                                        ; CODE XREF: _TFormPerforator000001_SBPlayClick↓p
                                        ; DATA XREF: CODE:0047CADE↑o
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
                mov     eax, [ebx+554h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+334h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+338h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+4D0h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+50Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+4D8h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+318h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+324h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+33Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+514h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+574h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+570h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+57Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+578h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1
                mov     eax, [ebx+534h]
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
                mov     eax, [ebx+35Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+364h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+370h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+528h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+52Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+530h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+538h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+5F4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     eax, [ebx+360h]
                mov     eax, [eax+208h] ; this
                mov     edx, 1          ; int
                call    sub_439110
                mov     edx, offset _str_________________23.Text
                call    unknown_libname_627 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     byte ptr [ebx+612h], 1
                mov     dl, 1
                mov     eax, [ebx+510h]
                call    unknown_libname_547 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     ebx
                retn
```

## `Timer1Timer` — `TFormPerforator000001` @ `0x48233c`

```asm
_TFormPerforator000001_Timer1Timer proc near ; DATA XREF: CODE:0047CAF4↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                cmp     byte ptr [ebx+612h], 0
                jz      short loc_48237E
                mov     edx, esi
                mov     eax, ebx
                call    _TFormPerforator000001_MenuExecMKAndStepClick
                mov     eax, [ebx+2F8h]
                call    sub_4735B8
                mov     edx, [ebx+2F8h]
                cmp     eax, 0FFh
                ja      short loc_482373
                bt      [edx+88Ch], eax

loc_482373:                             ; CODE XREF: _TFormPerforator000001_Timer1Timer+2E↑j
                jnb     short loc_48237E
                mov     edx, esi
                mov     eax, ebx
                call    _TFormPerforator000001_MenuProgramResetClick

loc_48237E:                             ; CODE XREF: _TFormPerforator000001_Timer1Timer+D↑j
                                        ; _TFormPerforator000001_Timer1Timer:loc_482373↑j
                pop     esi
                pop     ebx
                retn
```

## `MenuProgramResetClick` — `TFormPerforator000001` @ `0x482384`

```asm
_TFormPerforator000001_MenuProgramResetClick proc near
                                        ; CODE XREF: _TFormPerforator000001_Timer1Timer+3D↑p
                                        ; _TFormPerforator000001_SBPauseClick↓p
                                        ; DATA XREF: ...
                push    ebx
                push    esi
                mov     ebx, eax
                mov     dl, 1           ; bool
                mov     eax, [ebx+304h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+308h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+554h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+30Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+334h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+338h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+4D0h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+50Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+4D8h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+318h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+324h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+33Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+57Ch] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+514h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx
                mov     eax, [ebx+534h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+354h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+35Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+528h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+52Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+530h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+538h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+5F4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     esi, [ebx+220h]
                mov     eax, esi
                mov     edx, off_46F544
                call    @System@@IsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ IsClass(System::TObject *,System::TMetaClass *)
                test    al, al
                jz      short loc_4824C4
                mov     eax, esi
                call    sub_473910

loc_4824C4:                             ; CODE XREF: _TFormPerforator000001_MenuProgramResetClick+137↑j
                xor     edx, edx
                mov     eax, [ebx+510h]
                call    unknown_libname_547 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     eax, [ebx+360h]
                mov     eax, [eax+208h] ; this
                mov     edx, 1          ; int
                call    sub_439110
                mov     edx, offset _str_________________24.Text
                call    unknown_libname_627 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     esi
                pop     ebx
                retn
```

## `MenuHiSpeedClick` — `TFormPerforator000001` @ `0x482514`

```asm
_TFormPerforator000001_MenuHiSpeedClick proc near ; DATA XREF: CODE:0047CB22↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                mov     eax, esi
                mov     edx, off_45CE84
                call    @System@@AsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ AsClass(System::TObject *,System::TMetaClass *)
                mov     dl, 1           ; bool
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     eax, [ebx+360h]
                mov     eax, [eax+208h] ; this
                mov     edx, 2          ; int
                call    sub_439110
                mov     edx, offset _str__________1.Text
                call    unknown_libname_627 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     edx, 64h ; 'd'
                mov     eax, [ebx+510h]
                call    unknown_libname_548 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     esi
                pop     ebx
                retn
```

## `MenuMedSpeedClick` — `TFormPerforator000001` @ `0x482578`

```asm
_TFormPerforator000001_MenuMedSpeedClick proc near ; DATA XREF: CODE:0047CB39↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                mov     eax, esi
                mov     edx, off_45CE84
                call    @System@@AsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ AsClass(System::TObject *,System::TMetaClass *)
                mov     dl, 1           ; bool
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     eax, [ebx+360h]
                mov     eax, [eax+208h] ; this
                mov     edx, 2          ; int
                call    sub_439110
                mov     edx, offset _str__________2_0.Text
                call    unknown_libname_627 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     edx, 1F4h
                mov     eax, [ebx+510h]
                call    unknown_libname_548 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     esi
                pop     ebx
                retn
```

## `MenuLoSpeedClick` — `TFormPerforator000001` @ `0x4825dc`

```asm
_TFormPerforator000001_MenuLoSpeedClick proc near ; DATA XREF: CODE:0047CB51↑o
                push    ebx
                push    esi
                mov     esi, edx
                mov     ebx, eax
                mov     eax, esi
                mov     edx, off_45CE84
                call    @System@@AsClass$qqrp14System@TObjectp17System@TMetaClass ; System::__linkproc__ AsClass(System::TObject *,System::TMetaClass *)
                mov     dl, 1           ; bool
                call    @Menus@TMenuItem@SetChecked$qqro ; Menus::TMenuItem::SetChecked(bool)
                mov     eax, [ebx+360h]
                mov     eax, [eax+208h] ; this
                mov     edx, 2          ; int
                call    sub_439110
                mov     edx, offset _str__________3.Text
                call    unknown_libname_627 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     edx, 3E8h
                mov     eax, [ebx+510h]
                call    unknown_libname_548 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                pop     esi
                pop     ebx
                retn
```

## `SBOpenClick` — `TFormPerforator000001` @ `0x482640`

```asm
_TFormPerforator000001_SBOpenClick proc near ; DATA XREF: CODE:0047CB68↑o
                call    _TFormPerforator000001_MenuOpenClick
                retn
```

## `SBSaveClick` — `TFormPerforator000001` @ `0x482648`

```asm
_TFormPerforator000001_SBSaveClick proc near ; DATA XREF: CODE:0047CB7A↑o
                call    _TFormPerforator000001_MenuSaveClick
                retn
```

## `SBCopyClick` — `TFormPerforator000001` @ `0x482650`

```asm
_TFormPerforator000001_SBCopyClick proc near ; DATA XREF: CODE:0047CB8C↑o
                call    _TFormPerforator000001_MenuCopyClick
                retn
```

## `SBPasteClick` — `TFormPerforator000001` @ `0x482658`

```asm
_TFormPerforator000001_SBPasteClick proc near ; DATA XREF: CODE:0047CB9E↑o
                call    _TFormPerforator000001_MenuPasteClick
                retn
```

## `SBCutClick` — `TFormPerforator000001` @ `0x482660`

```asm
_TFormPerforator000001_SBCutClick proc near ; DATA XREF: CODE:0047CBB1↑o
                call    _TFormPerforator000001_MenuCutClick
                retn
```

## `SBClearClick` — `TFormPerforator000001` @ `0x482668`

```asm
_TFormPerforator000001_SBClearClick proc near ; DATA XREF: CODE:0047CBC2↑o
                call    _TFormPerforator000001_MenuClearClick
                retn
```

## `SBPlayClick` — `TFormPerforator000001` @ `0x482670`

```asm
_TFormPerforator000001_SBPlayClick proc near ; DATA XREF: CODE:0047CBD5↑o
                call    _TFormPerforator000001_MenuExecMPClick
                retn
```

## `SBStepClick` — `TFormPerforator000001` @ `0x482678`

```asm
_TFormPerforator000001_SBStepClick proc near ; DATA XREF: CODE:0047CBE7↑o
                call    _TFormPerforator000001_MenuExecMKAndStepClick
                retn
```

## `SBPauseClick` — `TFormPerforator000001` @ `0x482680`

```asm
_TFormPerforator000001_SBPauseClick proc near ; DATA XREF: CODE:0047CBF9↑o
                call    _TFormPerforator000001_MenuProgramResetClick
                retn
```

## `SBStopClick` — `TFormPerforator000001` @ `0x482688`

```asm
_TFormPerforator000001_SBStopClick proc near ; DATA XREF: CODE:0047CC0C↑o
                call    _TFormPerforator000001_Model
                retn
```

## `MKMemo1DblClick` — `TFormPerforator000001` @ `0x482690`

```asm
_TFormPerforator000001_MKMemo1DblClick proc near
                                        ; CODE XREF: _TFormPerforator000001_SwitchModeClick↓p
                                        ; DATA XREF: CODE:0047CC1E↑o
                mov     ecx, [eax+510h]
                cmp     byte ptr [ecx+40h], 0
                jnz     short locret_4826B4
                mov     ecx, [eax+374h]
                cmp     byte ptr [ecx+57h], 0
                jz      short loc_4826AF
                call    _TFormPerforator000001_MenuEnterMKClick
                jmp     short locret_4826B4
; ---------------------------------------------------------------------------

loc_4826AF:                             ; CODE XREF: _TFormPerforator000001_MKMemo1DblClick+16↑j
                call    _TFormPerforator000001_MenuExecMKClick

locret_4826B4:                          ; CODE XREF: _TFormPerforator000001_MKMemo1DblClick+A↑j
                                        ; _TFormPerforator000001_MKMemo1DblClick+1D↑j
                retn
```

## `SwitchModeClick` — `TFormPerforator000001` @ `0x4826b8`

```asm
_TFormPerforator000001_SwitchModeClick proc near ; DATA XREF: CODE:0047CC34↑o
                call    _TFormPerforator000001_MKMemo1DblClick
                retn
```

## `FormResize` — `TFormPerforator000001` @ `0x4826c0`

```asm
_TFormPerforator000001_FormResize proc near ; DATA XREF: CODE:0047CC60↑o
                push    ebx
                mov     ebx, eax
                mov     eax, [ebx+374h]
                cmp     byte ptr [eax+57h], 0
                jz      short loc_4826F9
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 19Ch
                mov     eax, 14h
                call    sub_46F6F4
                mov     edx, eax        ; int
                mov     cl, 2
                mov     eax, [ebx+2F8h] ; this
                call    sub_46FF2C
                jmp     short loc_482715
; ---------------------------------------------------------------------------

loc_4826F9:                             ; CODE XREF: _TFormPerforator000001_FormResize+D↑j
                mov     eax, ebx        ; this
                call    @Controls@TControl@GetClientHeight$qqrv ; Controls::TControl::GetClientHeight(void)
                mov     edx, eax
                sub     edx, 82h        ; int
                mov     cl, 2
                mov     eax, [ebx+2F8h] ; this
                call    sub_46FF2C

loc_482715:                             ; CODE XREF: _TFormPerforator000001_FormResize+37↑j
                mov     eax, [ebx+2F8h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+568h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+568h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+558h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                mov     eax, [ebx+558h]
                mov     edx, [eax+44h]
                add     edx, [eax+4Ch]  ; int
                mov     eax, [ebx+374h] ; this
                call    @Controls@TControl@SetTop$qqri ; Controls::TControl::SetTop(int)
                pop     ebx
                retn
```

## `MenuReportClick` — `TFormPerforator000001` @ `0x48275c`

```asm
_TFormPerforator000001_MenuReportClick proc near ; DATA XREF: CODE:0047CC4A↑o
                mov     eax, ds:dword_48CDC8
                call    _TFormPerforator000001_Action1Execute
                retn
```

## `PopupCutClick` — `TFormPerforator000001` @ `0x48287c`

```asm
_TFormPerforator000001_PopupCutClick proc near ; DATA XREF: CODE:0047CCFA↑o
                call    _TFormPerforator000001_MenuCutClick
                retn
```

## `PopupCopyClick` — `TFormPerforator000001` @ `0x482884`

```asm
_TFormPerforator000001_PopupCopyClick proc near ; DATA XREF: CODE:0047CD0E↑o
                call    _TFormPerforator000001_MenuCopyClick
                retn
```

## `PopupPasteClick` — `TFormPerforator000001` @ `0x48288c`

```asm
_TFormPerforator000001_PopupPasteClick proc near ; DATA XREF: CODE:0047CD23↑o
                call    _TFormPerforator000001_MenuPasteClick
                retn
```

## `PopupClearClick` — `TFormPerforator000001` @ `0x482894`

```asm
_TFormPerforator000001_PopupClearClick proc near ; DATA XREF: CODE:0047CD39↑o
                call    _TFormPerforator000001_MenuClearClick
                retn
```

## `CheckEdit1` — `TFormPerforator000001` @ `0x48289c`

```asm
_TFormPerforator000001_CheckEdit1 proc near
                                        ; CODE XREF: _TFormPerforator000001_MenuResetClick+7EF↑p
                                        ; _TFormPerforator000001_MenuCutClick+73↑p ...
                push    ebx
                push    esi
                mov     ebx, eax
                mov     esi, [ebx+568h]
                cmp     esi, [ebx+220h]
                jnz     loc_48293B
                mov     eax, esi
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                test    eax, eax
                jz      short loc_4828D8
                push    0               ; lParam
                push    0               ; wParam
                push    3E8h            ; Msg
                mov     eax, ebx        ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hWnd
                call    SendMessageA
                jmp     short loc_4828EE
; ---------------------------------------------------------------------------

loc_4828D8:                             ; CODE XREF: _TFormPerforator000001_CheckEdit1+22↑j
                push    0               ; lParam
                push    0               ; wParam
                push    3E9h            ; Msg
                mov     eax, ebx        ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hWnd
                call    SendMessageA

loc_4828EE:                             ; CODE XREF: _TFormPerforator000001_CheckEdit1+3A↑j
                call    sub_4322D4
                mov     dx, 1           ; unsigned __int16
                call    @Clipbrd@TClipboard@HasFormat$qqrus ; Clipbrd::TClipboard::HasFormat(ushort)
                test    al, al
                jz      short loc_482918
                push    0               ; lParam
                push    0               ; wParam
                push    3EAh            ; Msg
                mov     eax, ebx        ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hWnd
                call    SendMessageA
                jmp     short loc_48292E
; ---------------------------------------------------------------------------

loc_482918:                             ; CODE XREF: _TFormPerforator000001_CheckEdit1+62↑j
                push    0               ; lParam
                push    0               ; wParam
                push    3EBh            ; Msg
                mov     eax, ebx        ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hWnd
                call    SendMessageA

loc_48292E:                             ; CODE XREF: _TFormPerforator000001_CheckEdit1+7A↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+4E8h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)

loc_48293B:                             ; CODE XREF: _TFormPerforator000001_CheckEdit1+10↑j
                pop     esi
                pop     ebx
                retn
```

## `Edit1Enter` — `TFormPerforator000001` @ `0x482940`

```asm
_TFormPerforator000001_Edit1Enter proc near ; DATA XREF: CODE:0047CC8D↑o
                push    ebx
                push    esi
                mov     ebx, eax
                mov     eax, [ebx+2F8h]
                call    sub_4735B8
                mov     esi, eax
                mov     [ebx+600h], esi
                mov     [ebx+698h], esi
                mov     eax, [ebx+600h]
                mov     [ebx+604h], eax
                mov     edx, [ebx+600h]
                mov     eax, [ebx+2F8h] ; this
                call    sub_473A18
                mov     eax, ebx        ; this
                call    _TFormPerforator000001_CheckEdit1
                xor     edx, edx        ; bool
                mov     eax, [ebx+4F0h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+4F4h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                pop     esi
                pop     ebx
                retn
```

## `Edit1KeyUp` — `TFormPerforator000001` @ `0x4829a0`

_Функция схлопнута в листинге._

## `Edit1MouseDown` — `TFormPerforator000001` @ `0x4829ac`

```asm
_TFormPerforator000001_Edit1MouseDown proc near ; DATA XREF: CODE:0047CCD2↑o
                push    ebp
                mov     ebp, esp
                call    _TFormPerforator000001_CheckEdit1
                pop     ebp
                retn    0Ch
```

## `Edit1MouseUp` — `TFormPerforator000001` @ `0x4829b8`

```asm
_TFormPerforator000001_Edit1MouseUp proc near ; DATA XREF: CODE:0047CCE7↑o
                push    ebp
                mov     ebp, esp
                call    _TFormPerforator000001_CheckEdit1
                pop     ebp
                retn    0Ch
```

## `Edit1KeyDown` — `TFormPerforator000001` @ `0x482b10`

```asm
_TFormPerforator000001_Edit1KeyDown proc near ; DATA XREF: CODE:0047CCAE↑o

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
                push    offset loc_482E31
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                movzx   eax, word ptr [ecx]
                add     eax, 0FFFFFFDFh ; switch 8 cases
                cmp     eax, 7
                ja      def_482B43      ; jumptable 00482B43 default case, cases 37,39
                jmp     jpt_482B43[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_482B43      dd offset loc_482C11    ; DATA XREF: _TFormPerforator000001_Edit1KeyDown+33↑r
                dd offset loc_482CB9    ; jump table for switch statement
                dd offset loc_482DC0
                dd offset loc_482D72
                dd offset def_482B43
                dd offset loc_482B6A
                dd offset def_482B43
                dd offset loc_482BB9
; ---------------------------------------------------------------------------

loc_482B6A:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000001_Edit1KeyDown:jpt_482B43↑o
                mov     word ptr [ecx], 0 ; jumptable 00482B43 case 38
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+600h]
                test    ebx, ebx
                jle     def_482B43      ; jumptable 00482B43 default case, cases 37,39
                lea     edx, [ebp+var_8]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+568h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_8]
                mov     edx, ebx
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                call    sub_473AAC
                mov     eax, [ebp+var_4]
                dec     dword ptr [eax+600h]
                push    ebp
                call    sub_482A68
                pop     ecx
                jmp     def_482B43      ; jumptable 00482B43 default case, cases 37,39
; ---------------------------------------------------------------------------

loc_482BB9:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000001_Edit1KeyDown:jpt_482B43↑o
                mov     word ptr [ecx], 0 ; jumptable 00482B43 case 40
                mov     eax, [ebp+var_4]
                mov     esi, [eax+600h]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+2F8h]
                mov     eax, [ebx+8ACh]
                dec     eax
                cmp     esi, eax
                jge     def_482B43      ; jumptable 00482B43 default case, cases 37,39
                lea     edx, [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+568h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_C]
                mov     edx, esi
                mov     eax, ebx
                call    sub_473AAC
                mov     eax, [ebp+var_4]
                inc     dword ptr [eax+600h]
                push    ebp
                call    sub_482A68
                pop     ecx
                jmp     def_482B43      ; jumptable 00482B43 default case, cases 37,39
; ---------------------------------------------------------------------------

loc_482C11:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000001_Edit1KeyDown:jpt_482B43↑o
                mov     word ptr [ecx], 0 ; jumptable 00482B43 case 33
                lea     edx, [ebp+var_10]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+568h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_10]
                mov     eax, [ebp+var_4]
                mov     edx, [eax+600h]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                call    sub_473AAC
                test    [ebp+arg_0], 4
                jz      short loc_482C54
                mov     eax, [ebp+var_4]
                xor     edx, edx
                mov     [eax+600h], edx
                jmp     short loc_482CAD
; ---------------------------------------------------------------------------

loc_482C54:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+135↑j
                mov     eax, [ebp+var_4]
                mov     edx, [eax+600h]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                movsx   eax, word ptr [eax+8B4h]
                sub     edx, eax
                xor     eax, eax
                call    sub_46F6F4
                mov     edx, [ebp+var_4]
                mov     [edx+600h], eax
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

loc_482CAD:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+142↑j
                push    ebp
                call    sub_482A68
                pop     ecx
                jmp     def_482B43      ; jumptable 00482B43 default case, cases 37,39
; ---------------------------------------------------------------------------

loc_482CB9:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000001_Edit1KeyDown:jpt_482B43↑o
                mov     word ptr [ecx], 0 ; jumptable 00482B43 case 34
                lea     edx, [ebp+var_14]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+568h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_14]
                mov     eax, [ebp+var_4]
                mov     edx, [eax+600h]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                call    sub_473AAC
                test    [ebp+arg_0], 4
                jz      short loc_482D0A
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+8ACh]
                dec     eax
                mov     edx, [ebp+var_4]
                mov     [edx+600h], eax
                jmp     short loc_482D66
; ---------------------------------------------------------------------------

loc_482D0A:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+1DD↑j
                mov     eax, [ebp+var_4]
                mov     edx, [eax+600h]
                mov     eax, [ebp+var_4]
                mov     ebx, [eax+2F8h]
                movsx   eax, word ptr [ebx+8B4h]
                add     edx, eax
                mov     eax, [ebx+8ACh]
                dec     eax
                call    sub_46F6EC
                mov     edx, [ebp+var_4]
                mov     [edx+600h], eax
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

loc_482D66:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+1F8↑j
                push    ebp
                call    sub_482A68
                pop     ecx
                jmp     def_482B43      ; jumptable 00482B43 default case, cases 37,39
; ---------------------------------------------------------------------------

loc_482D72:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000001_Edit1KeyDown:jpt_482B43↑o
                test    [ebp+arg_0], 4  ; jumptable 00482B43 case 36
                jz      def_482B43      ; jumptable 00482B43 default case, cases 37,39
                mov     word ptr [ecx], 0
                lea     edx, [ebp+var_18]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+568h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_18]
                mov     eax, [ebp+var_4]
                mov     edx, [eax+600h]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                call    sub_473AAC
                mov     eax, [ebp+var_4]
                xor     edx, edx
                mov     [eax+600h], edx
                push    ebp
                call    sub_482A68
                pop     ecx
                jmp     short def_482B43 ; jumptable 00482B43 default case, cases 37,39
; ---------------------------------------------------------------------------

loc_482DC0:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+33↑j
                                        ; DATA XREF: _TFormPerforator000001_Edit1KeyDown:jpt_482B43↑o
                test    [ebp+arg_0], 4  ; jumptable 00482B43 case 35
                jz      short def_482B43 ; jumptable 00482B43 default case, cases 37,39
                mov     word ptr [ecx], 0
                lea     edx, [ebp+var_1C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+568h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_1C]
                mov     eax, [ebp+var_4]
                mov     edx, [eax+600h]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                call    sub_473AAC
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+8ACh]
                dec     eax
                mov     edx, [ebp+var_4]
                mov     [edx+600h], eax
                push    ebp
                call    sub_482A68
                pop     ecx

def_482B43:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+2D↑j
                                        ; _TFormPerforator000001_Edit1KeyDown+33↑j ...
                xor     eax, eax        ; jumptable 00482B43 default case, cases 37,39
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_482E38

loc_482E23:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+326↓j
                lea     eax, [ebp+var_1C]

; __fastcall Ibdatabaseinfo::TIBDatabaseInfo::GetWrites(void)
@Ibdatabaseinfo@TIBDatabaseInfo@GetWrites$qqrv:
                mov     edx, 6
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_482E31:                             ; DATA XREF: _TFormPerforator000001_Edit1KeyDown+19↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_482E23
; ---------------------------------------------------------------------------

loc_482E38:                             ; CODE XREF: _TFormPerforator000001_Edit1KeyDown+320↑j
                                        ; DATA XREF: _TFormPerforator000001_Edit1KeyDown+30E↑o
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn    4
```

## `Edit1Exit` — `TFormPerforator000001` @ `0x482e40`

```asm
_TFormPerforator000001_Edit1Exit proc near ; DATA XREF: CODE:0047CC9E↑o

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
                push    offset loc_482EDC
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_4]
                mov     eax, [ebx+568h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     ecx, [ebp+var_4]
                mov     edx, [ebx+600h]
                mov     eax, [ebx+2F8h]
                call    sub_473AAC
                lea     ecx, [ebp+var_8]
                mov     edx, [ebx+604h]
                mov     eax, [ebx+2F8h]
                call    sub_473A54
                mov     edx, [ebp+var_8] ; System::AnsiString
                mov     eax, ebx        ; int
                call    sub_482EE8
                mov     eax, [ebx+604h]
                mov     [ebx+698h], eax
                mov     dl, 1           ; bool
                mov     eax, [ebx+4F0h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+4F4h] ; this
                call    @Menus@TMenuItem@SetEnabled$qqro ; Menus::TMenuItem::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_482EE3

loc_482ECB:                             ; CODE XREF: _TFormPerforator000001_Edit1Exit+A1↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_482EDC:                             ; DATA XREF: _TFormPerforator000001_Edit1Exit+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_482ECB
; ---------------------------------------------------------------------------

loc_482EE3:                             ; CODE XREF: _TFormPerforator000001_Edit1Exit+9B↑j
                                        ; DATA XREF: _TFormPerforator000001_Edit1Exit+86↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `HeaderControl2MouseDown` — `TFormPerforator000001` @ `0x482ffc`

```asm
_TFormPerforator000001_HeaderControl2MouseDown proc near
                                        ; DATA XREF: CODE:0047CD75↑o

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
var_8           = byte ptr -8
var_4           = dword ptr -4
arg_4           = dword ptr  0Ch

                push    ebp
                mov     ebp, esp
                push    ecx
                mov     ecx, 11h

loc_483005:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+E↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_483005
                push    ecx
                xchg    ecx, [ebp+var_4]
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], edx
                mov     ebx, eax
                mov     esi, [ebp+arg_4]
                xor     eax, eax
                push    ebp
                push    offset loc_483E3F
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebx+36Ch]
                mov     edi, [eax+0Ch]
                mov     eax, [ebx+368h]
                mov     eax, [eax+0Ch]
                mov     [ebp+var_10], eax
                cmp     esi, 145h
                jle     short loc_4830AD
                cmp     esi, 169h
                jge     short loc_4830AD
                test    edi, edi
                jnz     short loc_483066
                mov     edi, 1
                lea     eax, [ebp+var_8]
                mov     edx, offset _str_1_6.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short loc_483075
; ---------------------------------------------------------------------------

loc_483066:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+54↑j
                xor     edi, edi
                lea     eax, [ebp+var_8]
                mov     edx, offset _str_0_9.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)

loc_483075:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+68↑j
                xor     edx, edx        ; bool
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_C], 7
                lea     edx, [ebp+var_8]
                mov     eax, ds:dword_48CDC8
                mov     eax, [eax+2F8h] ; this
                mov     ecx, [ebp+var_C]
                call    sub_472C38
                mov     eax, [ebx+36Ch]
                mov     [eax+0Ch], edi
                jmp     loc_483D0B
; ---------------------------------------------------------------------------

loc_4830AD:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+48↑j
                                        ; _TFormPerforator000001_HeaderControl2MouseDown+50↑j
                cmp     esi, 168h
                jle     short loc_483126
                cmp     esi, 18Bh
                jge     short loc_483126
                cmp     [ebp+var_10], 0
                jnz     short loc_4830D9
                mov     [ebp+var_10], 1
                lea     eax, [ebp+var_8]
                mov     edx, offset _str_1_6.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short loc_4830EB
; ---------------------------------------------------------------------------

loc_4830D9:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+C5↑j
                xor     eax, eax
                mov     [ebp+var_10], eax
                lea     eax, [ebp+var_8]
                mov     edx, offset _str_0_9.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)

loc_4830EB:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+DB↑j
                xor     edx, edx        ; bool
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_C], 8
                lea     edx, [ebp+var_8]
                mov     eax, ds:dword_48CDC8
                mov     eax, [eax+2F8h] ; this
                mov     ecx, [ebp+var_C]
                call    sub_472C38
                mov     eax, [ebx+368h]
                mov     edx, [ebp+var_10]
                mov     [eax+0Ch], edx
                jmp     loc_483D0B
; ---------------------------------------------------------------------------

loc_483126:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+B7↑j
                                        ; _TFormPerforator000001_HeaderControl2MouseDown+BF↑j
                xor     edx, edx        ; bool
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; int
                mov     eax, [ebx+584h] ; this
                call    @Stdctrls@TCustomListBox@SetColumns$qqri ; Stdctrls::TCustomListBox::SetColumns(int)
                xor     edx, edx        ; bool
                mov     eax, [ebx+598h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     edx, edx        ; bool
                mov     eax, [ebx+59Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     eax, [ebx+584h]
                mov     edx, [eax]
                call    dword ptr [edx+0D8h]
                mov     eax, [ebx+5E8h]
                mov     edx, [eax]
                call    dword ptr [edx+0D8h]
                mov     eax, [ebx+36Ch]
                mov     edx, [eax+40h]
                add     edx, esi        ; int
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                cmp     esi, 6Eh ; 'n'
                jle     loc_4832A2
                cmp     esi, 97h
                jge     loc_4832A2
                mov     dl, 1           ; bool
                mov     eax, [ebx+584h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_C], 3
                mov     edx, offset _str_________________25.Text ; System::AnsiString
                mov     eax, [ebx+588h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_I2__I1_I0______.Text ; System::AnsiString
                mov     eax, [ebx+58Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0___0___0_____.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0___0___1_____.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0___1___0_____.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0___1___1_____.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1___0___0_____.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1___0___1_____.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1___1___0_____.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1___1___1_____.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     edx, 7Bh ; '{'  ; int
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)

loc_4832A2:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+193↑j
                                        ; _TFormPerforator000001_HeaderControl2MouseDown+19F↑j
                cmp     esi, 46h ; 'F'
                jle     loc_4833B5
                cmp     esi, 6Fh ; 'o'
                jge     loc_4833B5
                mov     dl, 1           ; bool
                mov     eax, [ebx+584h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_C], 2
                mov     edx, offset _str_________________26.Text ; System::AnsiString
                mov     eax, [ebx+588h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_I5__I4_I3______.Text ; System::AnsiString
                mov     eax, [ebx+58Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0___0___0______0.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0___0___1______0.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0___1___0______0.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0___1___1______0.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1___0___0______0.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1___0___1______0.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1___1___0______0.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1___1___1______0.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     edx, 86h        ; int
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)

loc_4833B5:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+2A9↑j
                                        ; _TFormPerforator000001_HeaderControl2MouseDown+2B2↑j
                cmp     esi, 1Eh
                jle     loc_4834C8
                cmp     esi, 47h ; 'G'
                jge     loc_4834C8
                mov     dl, 1           ; bool
                mov     eax, [ebx+584h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_C], 1
                mov     edx, offset _str_________________27.Text ; System::AnsiString
                mov     eax, [ebx+588h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_I8___I7__I6____.Text ; System::AnsiString
                mov     eax, [ebx+58Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0___0___0______1.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0___0___1______1.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0___1___0______1.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0___1___1______1.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1___0___0______1.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1___0___1______1.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1___1___0______1.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1___1___1______1.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     edx, 193h       ; int
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)

loc_4834C8:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+3BC↑j
                                        ; _TFormPerforator000001_HeaderControl2MouseDown+3C5↑j
                cmp     esi, 96h
                jle     loc_483555
                cmp     esi, 0E9h
                jge     short loc_483555
                mov     dl, 1           ; bool
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_C], 4
                mov     edx, offset _str_________________28.Text ; System::AnsiString
                mov     eax, [ebx+588h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str______0____255.Text ; System::AnsiString
                mov     eax, [ebx+58Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     dl, 1           ; bool
                mov     eax, [ebx+598h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     eax, [ebx+598h]
                mov     edx, [eax]
                call    dword ptr [edx+0C4h]
                xor     edx, edx        ; bool
                mov     eax, [ebx+584h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+59Ch] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     edx, 78h ; 'x'  ; int
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)

loc_483555:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+4D2↑j
                                        ; _TFormPerforator000001_HeaderControl2MouseDown+4DE↑j
                cmp     esi, 0E8h
                jle     loc_483B2F
                cmp     esi, 146h
                jge     loc_483B2F
                mov     edx, offset _str___________.Text ; System::AnsiString
                mov     eax, [ebx+588h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                xor     edx, edx        ; System::AnsiString
                mov     eax, [ebx+58Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                cmp     esi, 118h
                jge     short loc_48359B
                mov     [ebp+var_C], 5
                jmp     short loc_4835A2
; ---------------------------------------------------------------------------

loc_48359B:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+594↑j
                mov     [ebp+var_C], 6

loc_4835A2:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+59D↑j
                mov     eax, [ebx+3F0h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4835F4
                lea     edx, [ebp+var_18]
                mov     eax, [ebx+5A0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_18] ; System::AnsiString
                lea     edx, [ebp+var_14]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_14]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__0.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_4835F4:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+5B3↑j
                mov     eax, [ebx+3F4h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_483646
                lea     edx, [ebp+var_20]
                mov     eax, [ebx+5A8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_20] ; System::AnsiString
                lea     edx, [ebp+var_1C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_1C]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__1_0.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_483646:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+605↑j
                mov     eax, [ebx+3F8h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_483698
                lea     edx, [ebp+var_28]
                mov     eax, [ebx+5ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_28] ; System::AnsiString
                lea     edx, [ebp+var_24]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_24]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__2.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_483698:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+657↑j
                mov     eax, [ebx+3FCh]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4836EA
                lea     edx, [ebp+var_30]
                mov     eax, [ebx+5B0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_30] ; System::AnsiString
                lea     edx, [ebp+var_2C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_2C]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__3.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_4836EA:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+6A9↑j
                mov     eax, [ebx+400h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_48373C
                lea     edx, [ebp+var_38]
                mov     eax, [ebx+5B4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_38] ; System::AnsiString
                lea     edx, [ebp+var_34]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_34]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__4.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_48373C:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+6FB↑j
                mov     eax, [ebx+404h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_48378E
                lea     edx, [ebp+var_40]
                mov     eax, [ebx+5B8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_40] ; System::AnsiString
                lea     edx, [ebp+var_3C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_3C]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__5.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_48378E:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+74D↑j
                mov     eax, [ebx+408h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4837E0
                lea     edx, [ebp+var_48]
                mov     eax, [ebx+5BCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_48] ; System::AnsiString
                lea     edx, [ebp+var_44]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_44]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__6.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_4837E0:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+79F↑j
                mov     eax, [ebx+40Ch]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_483832
                lea     edx, [ebp+var_50]
                mov     eax, [ebx+5C0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_50] ; System::AnsiString
                lea     edx, [ebp+var_4C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_4C]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__7.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_483832:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+7F1↑j
                mov     eax, [ebx+418h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_483884
                lea     edx, [ebp+var_58]
                mov     eax, [ebx+5C4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_58] ; System::AnsiString
                lea     edx, [ebp+var_54]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_54]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__8.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_483884:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+843↑j
                mov     eax, [ebx+41Ch]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4838D6
                lea     edx, [ebp+var_60]
                mov     eax, [ebx+5C8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_60] ; System::AnsiString
                lea     edx, [ebp+var_5C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_5C]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__9.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_4838D6:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+895↑j
                mov     eax, [ebx+420h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_483928
                lea     edx, [ebp+var_68]
                mov     eax, [ebx+5CCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_68] ; System::AnsiString
                lea     edx, [ebp+var_64]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_64]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__10.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_483928:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+8E7↑j
                mov     eax, [ebx+424h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_48397A
                lea     edx, [ebp+var_70]
                mov     eax, [ebx+5D0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_70] ; System::AnsiString
                lea     edx, [ebp+var_6C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_6C]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__11.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_48397A:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+939↑j
                mov     eax, [ebx+428h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4839CC
                lea     edx, [ebp+var_78]
                mov     eax, [ebx+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_78] ; System::AnsiString
                lea     edx, [ebp+var_74]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_74]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__12.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_4839CC:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+98B↑j
                mov     eax, [ebx+42Ch]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_483A1E
                lea     edx, [ebp+var_80]
                mov     eax, [ebx+5D8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_80] ; System::AnsiString
                lea     edx, [ebp+var_7C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_7C]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__13.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_483A1E:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+9DD↑j
                mov     eax, [ebx+430h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_483A7C
                lea     edx, [ebp+var_88]
                mov     eax, [ebx+5DCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_88] ; System::AnsiString
                lea     edx, [ebp+var_84]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_84]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__14.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_483A7C:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+A2F↑j
                mov     eax, [ebx+434h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_483ADA
                lea     edx, [ebp+var_90]
                mov     eax, [ebx+5E0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_90] ; System::AnsiString
                lea     edx, [ebp+var_8C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_8C]
                mov     ecx, [ebp+var_4]
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str__15.Text
                mov     eax, [ebx+5E8h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]

loc_483ADA:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+A8D↑j
                mov     edx, 64h ; 'd'  ; int
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     eax, [ebx+584h]
                mov     edx, [eax]
                call    dword ptr [edx+0C8h]
                dec     eax
                jge     short loc_483B15
                push    0               ; uType
                mov     ecx, offset dword_484688 ; lpCaption
                mov     edx, offset dword_484694 ; lpText
                mov     eax, ds:off_48B450
                mov     eax, [eax]      ; this
                call    @Forms@TApplication@MessageBox$qqrpxct1i ; Forms::TApplication::MessageBox(char *,char *,int)
                jmp     short loc_483B2F
; ---------------------------------------------------------------------------

loc_483B15:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+AFD↑j
                mov     dl, 1           ; bool
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+584h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)

loc_483B2F:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+55F↑j
                                        ; _TFormPerforator000001_HeaderControl2MouseDown+56B↑j ...
                cmp     esi, 18Bh
                jle     loc_483C7A
                cmp     esi, 1E0h
                jge     loc_483C7A
                mov     dl, 1           ; bool
                mov     eax, [ebx+584h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     dl, 1           ; bool
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                mov     [ebp+var_C], 9
                mov     edx, offset _str_________________29.Text ; System::AnsiString
                mov     eax, [ebx+588h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, offset _str_I8_I7_SC1_SC0__.Text ; System::AnsiString
                mov     eax, [ebx+58Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___0____________.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___0____0___.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___0____0____0.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___0____1___.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___0____1____0.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___1____0___.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___1____0____0.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___1____1___.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     ecx, [ebp+var_4]
                mov     edx, offset _str___1___1____1____0.Text
                mov     eax, [ebx+584h]
                mov     edi, [eax]
                call    dword ptr [edi+0D4h]
                mov     edx, 124h       ; int
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)
                mov     eax, [ebx+36Ch]
                mov     edx, [eax+40h]
                add     edx, esi
                sub     edx, 124h       ; int
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)

loc_483C7A:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+B39↑j
                                        ; _TFormPerforator000001_HeaderControl2MouseDown+B45↑j
                mov     eax, [ebx+584h]
                mov     edx, [ebp+var_C]
                mov     [eax+0Ch], edx
                xor     edx, edx
                mov     ecx, [eax]
                call    dword ptr [ecx+0D0h]
                mov     edi, [ebx+584h]
                cmp     dword ptr [edi+22Ch], 0
                jz      short loc_483CB7
                mov     eax, edi        ; this
                call    @Stdctrls@TCustomListBox@GetItemHeight$qqrv ; Stdctrls::TCustomListBox::GetItemHeight(void)
                mov     edx, eax
                shl     edx, 3
                add     edx, 5          ; int
                mov     eax, edi        ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                jmp     short loc_483CDE
; ---------------------------------------------------------------------------

loc_483CB7:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+CA1↑j
                mov     eax, [ebx+584h]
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

loc_483CDE:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+CB9↑j
                mov     eax, [ebx+584h]
                mov     edx, [eax+4Ch]
                add     edx, 1Eh        ; int
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)
                cmp     [ebp+var_C], 4
                jnz     short loc_483D0B
                mov     edx, 3Ch ; '<'  ; int
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetHeight$qqri ; Controls::TControl::SetHeight(int)

loc_483D0B:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+AC↑j
                                        ; _TFormPerforator000001_HeaderControl2MouseDown+125↑j ...
                cmp     esi, 1Fh
                jge     short loc_483D1D
                xor     edx, edx        ; bool
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)

loc_483D1D:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+D12↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_483E49

loc_483D2A:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+E48↓j
                lea     eax, [ebp+var_90]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_8C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_88]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_84]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_80]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_7C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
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
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_3C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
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
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_483E3F:                             ; DATA XREF: _TFormPerforator000001_HeaderControl2MouseDown+22↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     loc_483D2A
; ---------------------------------------------------------------------------

loc_483E49:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseDown+E42↑j
                                        ; DATA XREF: _TFormPerforator000001_HeaderControl2MouseDown+D29↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn    0Ch
```

## `ListBox1DblClick` — `TFormPerforator000001` @ `0x484904`

```asm
_TFormPerforator000001_ListBox1DblClick proc near
                                        ; CODE XREF: _TFormPerforator000001_ListBox1KeyPress+A↓p
                                        ; _TFormPerforator000001_L11DblClick+11↓p ...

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
                mov     ecx, 5

loc_48490C:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_48490C
                push    ebx
                push    esi
                push    edi
                mov     ebx, eax
                xor     eax, eax
                push    ebp
                push    offset loc_484BFB
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [ebx+584h]
                mov     esi, [eax+0Ch]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                mov     edi, eax
                cmp     esi, 5
                jz      short loc_484947
                cmp     esi, 6
                jnz     def_484972      ; jumptable 00484972 default case

loc_484947:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+38↑j
                lea     ecx, [ebp+var_8]
                mov     eax, [ebx+5E8h]
                mov     eax, [eax+218h] ; this
                mov     edx, edi        ; int
                call    sub_41AF68
                mov     eax, [ebp+var_8] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                mov     edi, eax
                mov     eax, edi
                cmp     eax, 0Fh        ; switch 16 cases
                ja      def_484972      ; jumptable 00484972 default case
                jmp     jpt_484972[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_484972      dd offset loc_4849B9    ; DATA XREF: _TFormPerforator000001_ListBox1DblClick+6E↑r
                dd offset loc_4849CB    ; jump table for switch statement
                dd offset loc_4849DD
                dd offset loc_4849EF
                dd offset loc_484A01
                dd offset loc_484A13
                dd offset loc_484A25
                dd offset loc_484A37
                dd offset loc_484A46
                dd offset loc_484A55
                dd offset loc_484A64
                dd offset loc_484A73
                dd offset loc_484A82
                dd offset loc_484A91
                dd offset loc_484AA0
                dd offset loc_484AAF
; ---------------------------------------------------------------------------

loc_4849B9:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 0
                mov     edx, offset _str_0000.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_484972      ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_4849CB:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 1
                mov     edx, offset _str_0001.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_484972      ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_4849DD:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 2
                mov     edx, offset _str_0010.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_484972      ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_4849EF:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 3
                mov     edx, offset _str_0011.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_484972      ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_484A01:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 4
                mov     edx, offset _str_0100.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_484972      ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_484A13:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 5
                mov     edx, offset _str_0101.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_484972      ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_484A25:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 6
                mov     edx, offset _str_0110.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     def_484972      ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_484A37:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 7
                mov     edx, offset _str_0111.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_484972 ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_484A46:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 8
                mov     edx, offset _str_1000.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_484972 ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_484A55:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 9
                mov     edx, offset _str_1001.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_484972 ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_484A64:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 10
                mov     edx, offset _str_1010.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_484972 ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_484A73:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 11
                mov     edx, offset _str_1011.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_484972 ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_484A82:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 12
                mov     edx, offset _str_1100.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_484972 ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_484A91:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 13
                mov     edx, offset _str_1101.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_484972 ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_484AA0:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 14
                mov     edx, offset _str_1110.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                jmp     short def_484972 ; jumptable 00484972 default case
; ---------------------------------------------------------------------------

loc_484AAF:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+6E↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick:jpt_484972↑o
                lea     eax, [ebp+var_4] ; jumptable 00484972 case 15
                mov     edx, offset _str_1111.Text
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)

def_484972:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+3D↑j
                                        ; _TFormPerforator000001_ListBox1DblClick+68↑j ...
                mov     eax, esi        ; jumptable 00484972 default case
                dec     eax
                jz      short loc_484AD9
                dec     eax
                jz      short loc_484B15
                dec     eax
                jz      loc_484B4E
                sub     eax, 6
                jz      loc_484B87
                jmp     loc_484BBE
; ---------------------------------------------------------------------------

loc_484AD9:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+1BB↑j
                lea     eax, [ebp+var_4]
                push    eax
                lea     ecx, [ebp+var_10]
                mov     eax, [ebx+584h]
                mov     eax, [eax+218h] ; this
                mov     edx, edi        ; int
                call    sub_41AF68
                mov     eax, [ebp+var_10]
                lea     edx, [ebp+var_C]
                call    sub_482F38
                mov     eax, [ebp+var_C]
                mov     ecx, 3
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                jmp     loc_484BBE
; ---------------------------------------------------------------------------

loc_484B15:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+1BE↑j
                lea     eax, [ebp+var_4]
                push    eax
                lea     ecx, [ebp+var_18]
                mov     eax, [ebx+584h]
                mov     eax, [eax+218h] ; this
                mov     edx, edi        ; int
                call    sub_41AF68
                mov     eax, [ebp+var_18]
                lea     edx, [ebp+var_14]
                call    sub_482F38
                mov     eax, [ebp+var_14]
                mov     ecx, 3
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                jmp     short loc_484BBE
; ---------------------------------------------------------------------------

loc_484B4E:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+1C1↑j
                lea     eax, [ebp+var_4]
                push    eax
                lea     ecx, [ebp+var_20]
                mov     eax, [ebx+584h]
                mov     eax, [eax+218h] ; this
                mov     edx, edi        ; int
                call    sub_41AF68
                mov     eax, [ebp+var_20]
                lea     edx, [ebp+var_1C]
                call    sub_482F38
                mov     eax, [ebp+var_1C]
                mov     ecx, 3
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                jmp     short loc_484BBE
; ---------------------------------------------------------------------------

loc_484B87:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+1CA↑j
                lea     eax, [ebp+var_4]
                push    eax
                lea     ecx, [ebp+var_28]
                mov     eax, [ebx+584h]
                mov     eax, [eax+218h] ; this
                mov     edx, edi        ; int
                call    sub_41AF68
                mov     eax, [ebp+var_28]
                lea     edx, [ebp+var_24]
                call    sub_482F38
                mov     eax, [ebp+var_24]
                mov     ecx, 4
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)

loc_484BBE:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+1D0↑j
                                        ; _TFormPerforator000001_ListBox1DblClick+20C↑j ...
                lea     edx, [ebp+var_4]
                mov     eax, ds:dword_48CDC8
                mov     eax, [eax+2F8h] ; this
                mov     ecx, esi
                call    sub_472C38
                xor     edx, edx        ; bool
                mov     eax, [ebx+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_484C02

loc_484BED:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+2FC↓j
                lea     eax, [ebp+var_28]
                mov     edx, 0Ah
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                retn
; ---------------------------------------------------------------------------

loc_484BFB:                             ; DATA XREF: _TFormPerforator000001_ListBox1DblClick+17↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_484BED
; ---------------------------------------------------------------------------

loc_484C02:                             ; CODE XREF: _TFormPerforator000001_ListBox1DblClick+2F6↑j
                                        ; DATA XREF: _TFormPerforator000001_ListBox1DblClick+2E4↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `Action1Execute` — `TFormPerforator000001` @ `0x484d0c`

```asm
_TFormPerforator000001_Action1Execute proc near
                                        ; CODE XREF: _TFormPerforator000001_MenuReportClick+5↑p
                                        ; DATA XREF: CODE:0047CDAA↑o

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
var_10          = dword ptr -10h
var_C           = dword ptr -0Ch
var_8           = byte ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                mov     ecx, 0Bh

loc_484D14:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_484D14
                push    ecx
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], eax
                xor     eax, eax
                push    ebp
                push    offset loc_486512
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, ds:off_48B5CC
                mov     eax, [eax]      ; this
                mov     dx, 0FFF5h
                call    @Forms@TScreen@SetCursor$qqr16Controls@TCursor ; Forms::TScreen::SetCursor(Controls::TCursor)
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]      ; this
                call    @Forms@TCustomForm@Show$qqrv ; Forms::TCustomForm::Show(void)
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                xor     edx, edx        ; wParam
                call    @Comctrls@TProgressBar@SetPosition$qqri ; Comctrls::TProgressBar::SetPosition(int)
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                lea     edx, [ebp+var_24]
                mov     eax, offset _str_Word_Basic.Text ; System::AnsiString
                call    @Comobj@CreateOleObject$qqrx17System@AnsiString ; Comobj::CreateOleObject(System::AnsiString)
                mov     edx, [ebp+var_24]
                lea     eax, [ebp+pvarg] ; pvarg
                call    @Variants@@VarFromDisp$qqrr8TVarDatax36System@_DelphiInterface$t9IDispatch_ ; Variants::__linkproc__ VarFromDisp(TVarData &,System::DelphiInterface<IDispatch>)
                push    offset dword_486534
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_486548
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_486558
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Eh
                push    offset dword_486560
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_________________30.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset nullsub_3
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865F4
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_486624
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_486650
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_486688
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4866BC
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_4866CC
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4866E8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4866FC
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4866E8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_486720
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4866E8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________________31.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4866E8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_______________.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4866E8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str__230101__220100.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4866E8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_486558
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Dh
                push    offset dword_486560
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4867B8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str________________.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________________32.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str________________.Text ; str__._._________
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________________0.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________________33.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_______________.Text ; str__._.________
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Eh
                push    offset dword_486560
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_486548
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_______0.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_2006.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_4868C4
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4868D8
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, ds:off_48B42C
                mov     eax, [eax]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                inc     eax             ; int
                lea     edx, [ebp+var_28]
                call    @Sysutils@IntToStr$qqri ; Sysutils::IntToStr(int)
                mov     eax, [ebp+var_28]
                push    eax
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_486558
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4868EC
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_486558
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_48B42C
                mov     eax, [eax]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0CCh]
                cmp     eax, 0Eh        ; switch 15 cases
                ja      def_485502      ; jumptable 00485502 default case
                jmp     jpt_485502[eax*4] ; switch jump
; ---------------------------------------------------------------------------
jpt_485502      dd offset loc_485545    ; DATA XREF: _TFormPerforator000001_Action1Execute+7F6↑r
                dd offset loc_485562    ; jump table for switch statement
                dd offset loc_48557F
                dd offset loc_48559C
                dd offset loc_4855B9
                dd offset loc_4855D6
                dd offset loc_4855F3
                dd offset loc_485610
                dd offset loc_48562D
                dd offset loc_48564A
                dd offset loc_485667
                dd offset loc_485681
                dd offset loc_48569B
                dd offset loc_4856B5
                dd offset loc_4856CF
; ---------------------------------------------------------------------------

loc_485545:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset dword_486900 ; jumptable 00485502 case 0
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_485502      ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_485562:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset dword_48695C ; jumptable 00485502 case 1
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_485502      ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_48557F:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset dword_4869C8 ; jumptable 00485502 case 2
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_485502      ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_48559C:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset _str_________________34.Text ; jumptable 00485502 case 3
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_485502      ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_4855B9:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset _str_________________35.Text ; jumptable 00485502 case 4
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_485502      ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_4855D6:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset _str_________________36.Text ; jumptable 00485502 case 5
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_485502      ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_4855F3:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset _str_________________37.Text ; jumptable 00485502 case 6
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_485502      ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_485610:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset _str_________________38.Text ; jumptable 00485502 case 7
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_485502      ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_48562D:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset _str_________________39.Text ; jumptable 00485502 case 8
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_485502      ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_48564A:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset _str_________________40.Text ; jumptable 00485502 case 9
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     def_485502      ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_485667:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset _str_________________41.Text ; jumptable 00485502 case 10
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     short def_485502 ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_485681:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset _str_________________42.Text ; jumptable 00485502 case 11
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     short def_485502 ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_48569B:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset _str_________________43.Text ; jumptable 00485502 case 12
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     short def_485502 ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_4856B5:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset _str_________________44.Text ; jumptable 00485502 case 13
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                jmp     short def_485502 ; jumptable 00485502 default case
; ---------------------------------------------------------------------------

loc_4856CF:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F6↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute:jpt_485502↑o
                push    offset _str_________________45.Text ; jumptable 00485502 case 14
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h

def_485502:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+7F0↑j
                                        ; _TFormPerforator000001_Action1Execute+851↑j ...
                push    offset _str___9.Text ; jumptable 00485502 default case
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_486558
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_____.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_486558
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_486558
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_M____________a_.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_486558
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Ah
                push    2
                push    offset dword_487094
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 14h
                push    offset dword_4870AC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_486548
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    9
                push    offset dword_486560
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset byte_4870C8
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870DC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset aI86     ; "I8-6"
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_I5_3.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_I2_0.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_D.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_A_0.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_B.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_C0_0.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_OE.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_SC1_0.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                mov     eax, [ebp+var_4]
                mov     eax, [eax+2F8h]
                mov     bx, [eax+8ACh]
                dec     ebx
                test    bx, bx
                jb      short loc_485AB0
                inc     ebx
                xor     esi, esi

loc_485A79:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+DA2↓j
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
                call    unknown_libname_86 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                test    eax, eax
                jg      short loc_485AB0
                inc     esi
                dec     bx
                jnz     short loc_485A79

loc_485AB0:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+D68↑j
                                        ; _TFormPerforator000001_Action1Execute+D9C↑j
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_485B19
                inc     ebx
                xor     esi, esi

loc_485ABC:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+E0B↓j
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
                xor     edx, edx
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_485ABC

loc_485B19:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+DAB↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_485BAC
                inc     ebx
                xor     esi, esi

loc_485B4C:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+E9E↓j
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
                mov     ecx, 3
                mov     edx, 5
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_485B4C

loc_485BAC:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+E3B↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_485C3F
                inc     ebx
                xor     esi, esi

loc_485BDF:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+F31↓j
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
                mov     ecx, 3
                mov     edx, 9
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_485BDF

loc_485C3F:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+ECE↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_485CD2
                inc     ebx
                xor     esi, esi

loc_485C72:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+FC4↓j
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
                mov     ecx, 3
                mov     edx, 0Fh
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_485C72

loc_485CD2:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+F61↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_485D65
                inc     ebx
                xor     esi, esi

loc_485D05:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+1057↓j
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
                mov     ecx, 8
                mov     edx, 15h
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_485D05

loc_485D65:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+FF4↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_485DF8
                inc     ebx
                xor     esi, esi

loc_485D98:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+10EA↓j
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
                mov     ecx, 4
                mov     edx, 1Fh
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_485D98

loc_485DF8:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+1087↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_485E8B
                inc     ebx
                xor     esi, esi

loc_485E2B:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+117D↓j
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
                mov     ecx, 4
                mov     edx, 24h ; '$'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_485E2B

loc_485E8B:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+111A↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_485F1E
                inc     ebx
                xor     esi, esi

loc_485EBE:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+1210↓j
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
                mov     edx, 2Bh ; '+'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_485EBE

loc_485F1E:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+11AD↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_485FB1
                inc     ebx
                xor     esi, esi

loc_485F51:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+12A3↓j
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
                mov     edx, 2Fh ; '/'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_485F51

loc_485FB1:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+1240↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr [ebp+var_C]
                test    bx, bx
                jb      short loc_486044
                inc     ebx
                xor     esi, esi

loc_485FE4:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+1336↓j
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
                mov     ecx, 5
                mov     edx, 34h ; '4'
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_485FE4

loc_486044:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+12D3↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_48717C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_486558
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Eh
                push    offset dword_486560
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_487190
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_486558
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:dword_48CE10
                inc     eax
                push    eax
                push    2
                push    offset dword_487094
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 14h
                push    offset dword_4870AC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    9
                push    offset dword_486560
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset _str_MK.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     bx, word ptr ds:dword_48CE10
                test    bx, bx
                jbe     short loc_4861BB
                mov     esi, offset dword_48CDD4

loc_48618A:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+14AD↓j
                push    esi
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                add     esi, 4
                dec     bx
                jnz     short loc_48618A

loc_4861BB:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+1477↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                mov     eax, ds:off_48B55C
                mov     eax, [eax]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+218h]
                mov     edx, [eax]
                call    dword ptr [edx+14h]
                test    eax, eax
                jle     loc_486274
                mov     eax, ds:off_48B55C
                mov     eax, [eax]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+218h]
                mov     edx, [eax]
                call    dword ptr [edx+14h]
                mov     ebx, eax
                dec     ebx
                test    bx, bx
                jb      short loc_486274
                inc     ebx
                xor     esi, esi

loc_486210:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+1566↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_58]
                movzx   edx, si         ; int
                mov     eax, ds:off_48B55C
                mov     eax, [eax]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+218h] ; this
                call    sub_41AF68
                mov     eax, [ebp+var_58]
                mov     ecx, 2
                mov     edx, 1
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_486210

loc_486274:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+14DB↑j
                                        ; _TFormPerforator000001_Action1Execute+14FF↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                mov     eax, ds:dword_48CE10
                test    eax, eax
                jle     loc_48636C
                mov     [ebp+var_10], eax
                mov     edi, 1

loc_4862B0:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+165A↓j
                mov     eax, ds:off_48B55C
                mov     eax, [eax]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+218h]
                mov     edx, [eax]
                call    dword ptr [edx+14h]
                mov     ebx, eax
                dec     ebx
                test    bx, bx
                jb      short loc_48633B
                inc     ebx
                xor     esi, esi

loc_4862D3:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+162D↓j
                lea     eax, [ebp+var_8]
                push    eax
                lea     ecx, [ebp+var_5C]
                movzx   edx, si         ; int
                mov     eax, ds:off_48B55C
                mov     eax, [eax]
                mov     eax, [eax+2F8h]
                mov     eax, [eax+218h] ; this
                call    sub_41AF68
                mov     eax, [ebp+var_5C]
                mov     edx, edi
                dec     edx
                imul    edx, 0Dh
                add     edx, 9
                mov     ecx, 8
                call    @System@@LStrCopy$qqrv ; System::__linkproc__ LStrCopy(void)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                inc     esi
                dec     bx
                jnz     short loc_4862D3

loc_48633B:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+15C2↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    1
                push    offset dword_4870CC
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                inc     edi
                dec     [ebp+var_10]
                jnz     loc_4862B0

loc_48636C:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+1596↑j
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                push    offset dword_48717C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    0Eh
                push    offset dword_486560
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_486558
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset _str_________.Text
                push    offset dword_48659C
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_486558
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     si, 9
                mov     ebx, ds:off_48B43C
                mov     edi, ds:off_48B4F8

loc_48642D:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+1792↓j
                lea     eax, [ebp+var_8]
                mov     edx, [ebx]
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                lea     eax, [ebp+var_8]
                push    eax
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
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
                push    offset dword_487170
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 10h
                push    offset dword_4865A8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                add     edi, 4
                add     ebx, 4
                dec     si
                jnz     short loc_48642D
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]
                mov     eax, [eax+2F8h] ; this
                call    @Comctrls@TProgressBar@StepIt$qqrv ; Comctrls::TProgressBar::StepIt(void)
                mov     eax, ds:off_48B4C8
                mov     eax, [eax]      ; this
                call    @Forms@TCustomForm@Close$qqrv ; Forms::TCustomForm::Close(void)
                push    offset dword_4871C8
                lea     eax, [ebp+pvarg]
                push    eax
                push    0
                call    @Variants@@DispInvoke$qp8TVarDatarx8TVarDatap16System@TCallDescpv ; Variants::__linkproc__ DispInvoke(TVarData *,TVarData &,System::TCallDesc *,void *)
                add     esp, 0Ch
                mov     eax, ds:off_48B5CC
                mov     eax, [eax]      ; this
                xor     edx, edx
                call    @Forms@TScreen@SetCursor$qqr16Controls@TCursor ; Forms::TScreen::SetCursor(Controls::TCursor)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_486519

loc_4864EC:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+180B↓j
                lea     eax, [ebp+var_5C]
                mov     edx, 0Eh
                call    @System@@LStrArrayClr$qqrpvi ; System::__linkproc__ LStrArrayClr(void *,int)
                lea     eax, [ebp+var_24]
                call    @System@@IntfClear$qqrr45System@_DelphiInterface$t17System@IInterface_ ; System::__linkproc__ IntfClear(System::DelphiInterface<System::IInterface> &)
                lea     eax, [ebp+pvarg]
                call    sub_40F964
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_486512:                             ; DATA XREF: _TFormPerforator000001_Action1Execute+19↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_4864EC
; ---------------------------------------------------------------------------

loc_486519:                             ; CODE XREF: _TFormPerforator000001_Action1Execute+1805↑j
                                        ; DATA XREF: _TFormPerforator000001_Action1Execute+17DB↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `Panel7Exit` — `TFormPerforator000001` @ `0x4871d4`

```asm
_TFormPerforator000001_Panel7Exit proc near ; DATA XREF: CODE:0047CDBF↑o
                xor     edx, edx        ; bool
                mov     eax, [eax+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                retn
```

## `ListBox1KeyPress` — `TFormPerforator000001` @ `0x4871e4`

```asm
_TFormPerforator000001_ListBox1KeyPress proc near ; DATA XREF: CODE:0047CDD0↑o
                cmp     byte ptr [ecx], 0Dh
                jnz     short locret_4871F3
                mov     eax, ds:dword_48CDC8
                call    _TFormPerforator000001_ListBox1DblClick

locret_4871F3:                          ; CODE XREF: _TFormPerforator000001_ListBox1KeyPress+3↑j
                retn
```

## `Button2Click` — `TFormPerforator000001` @ `0x4871f4`

```asm
_TFormPerforator000001_Button2Click proc near ; DATA XREF: CODE:0047CDE7↑o
                xor     edx, edx        ; bool
                mov     eax, [eax+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                retn
```

## `MaskEdit1KeyPress` — `TFormPerforator000001` @ `0x487204`

```asm
_TFormPerforator000001_MaskEdit1KeyPress proc near ; DATA XREF: CODE:0047CDFA↑o
                cmp     byte ptr [ecx], 0Dh
                jnz     short locret_487213
                mov     eax, ds:dword_48CDC8
                call    _TFormPerforator000001_MaskEdit1DblClick

locret_487213:                          ; CODE XREF: _TFormPerforator000001_MaskEdit1KeyPress+3↑j
                retn
```

## `MaskEdit1DblClick` — `TFormPerforator000001` @ `0x487214`

```asm
_TFormPerforator000001_MaskEdit1DblClick proc near
                                        ; CODE XREF: _TFormPerforator000001_MaskEdit1KeyPress+A↑p
                                        ; _TFormPerforator000001_L11DblClick+1C↓p ...

var_C           = dword ptr -0Ch
var_8           = byte ptr -8
var_4           = dword ptr -4

                push    ebp
                mov     ebp, esp
                push    0
                push    0
                push    0
                push    ebx
                push    esi
                push    edi
                mov     [ebp+var_4], eax
                xor     eax, eax
                push    ebp
                push    offset loc_4872E5
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                xor     eax, eax
                push    ebp
                push    offset loc_487264
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_C]
                mov     eax, [ebp+var_4]
                mov     eax, [eax+598h] ; this
                call    @Mask@TCustomMaskEdit@GetText$qqrv ; Mask::TCustomMaskEdit::GetText(void)
                mov     eax, [ebp+var_C] ; System::AnsiString
                call    @Sysutils@StrToInt$qqrx17System@AnsiString ; Sysutils::StrToInt(System::AnsiString)
                mov     ebx, eax
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                jmp     short loc_487283
; ---------------------------------------------------------------------------

loc_487264:                             ; DATA XREF: _TFormPerforator000001_MaskEdit1DblClick+20↑o
                jmp     @System@@HandleAnyException$qqrv ; System::__linkproc__ HandleAnyException(void)
; ---------------------------------------------------------------------------
                xor     ebx, ebx
                mov     eax, [ebp+var_4]
                mov     eax, [eax+598h] ; this
                mov     edx, offset _str_0_10.Text ; System::AnsiString
                call    @Mask@TCustomMaskEdit@SetText$qqrx17System@AnsiString ; Mask::TCustomMaskEdit::SetText(System::AnsiString)
                call    @System@@DoneExcept$qqrv ; System::__linkproc__ DoneExcept(void)

loc_487283:                             ; CODE XREF: _TFormPerforator000001_MaskEdit1DblClick+4E↑j
                cmp     ebx, 0FFh
                jle     short loc_487290
                mov     ebx, 0FFh

loc_487290:                             ; CODE XREF: _TFormPerforator000001_MaskEdit1DblClick+75↑j
                lea     ecx, [ebp+var_8]
                mov     edx, 8
                mov     eax, ebx
                call    sub_46F840
                lea     edx, [ebp+var_8]
                mov     eax, ds:dword_48CDC8
                mov     eax, [eax+2F8h] ; this
                mov     ecx, 4
                call    sub_472C38
                mov     eax, [ebp+var_4]
                mov     eax, [eax+580h] ; this
                xor     edx, edx        ; bool
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_4872EC

loc_4872D4:                             ; CODE XREF: _TFormPerforator000001_MaskEdit1DblClick+D6↓j
                lea     eax, [ebp+var_C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_4872E5:                             ; DATA XREF: _TFormPerforator000001_MaskEdit1DblClick+12↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_4872D4
; ---------------------------------------------------------------------------

loc_4872EC:                             ; CODE XREF: _TFormPerforator000001_MaskEdit1DblClick+D0↑j
                                        ; DATA XREF: _TFormPerforator000001_MaskEdit1DblClick+BB↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `Label19DblClick` — `TFormPerforator000001` @ `0x487300`

```asm
_TFormPerforator000001_Label19DblClick proc near ; DATA XREF: CODE:0047CE2A↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5A0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+3F0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+618h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+658h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `RGd19Change` — `TFormPerforator000001` @ `0x487348`

```asm
_TFormPerforator000001_RGd19Change proc near ; DATA XREF: CODE:0047CE40↑o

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
                push    offset loc_4873D6
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5A0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____0.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+3F0h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+484h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+3F0h] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_4873DD

loc_4873C5:                             ; CODE XREF: _TFormPerforator000001_RGd19Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_4873D6:                             ; DATA XREF: _TFormPerforator000001_RGd19Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_4873C5
; ---------------------------------------------------------------------------

loc_4873DD:                             ; CODE XREF: _TFormPerforator000001_RGd19Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_RGd19Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `FormMouseDown` — `TFormPerforator000001` @ `0x4873f0`

```asm
_TFormPerforator000001_FormMouseDown proc near ; DATA XREF: CODE:0047CE52↑o
                push    ebp
                mov     ebp, esp
                xor     edx, edx        ; bool
                mov     eax, [eax+580h] ; this
                call    @Controls@TControl@SetVisible$qqro ; Controls::TControl::SetVisible(bool)
                pop     ebp
                retn    0Ch
```

## `Label20DblClick` — `TFormPerforator000001` @ `0x487404`

```asm
_TFormPerforator000001_Label20DblClick proc near ; DATA XREF: CODE:0047CE66↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5A8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+3F4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+61Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+65Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label21DblClick` — `TFormPerforator000001` @ `0x48744c`

```asm
_TFormPerforator000001_Label21DblClick proc near ; DATA XREF: CODE:0047CE7C↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5ACh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+3F8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+620h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+660h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label22DblClick` — `TFormPerforator000001` @ `0x487494`

```asm
_TFormPerforator000001_Label22DblClick proc near ; DATA XREF: CODE:0047CE92↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5B0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+3FCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+624h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+664h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label23DblClick` — `TFormPerforator000001` @ `0x4874dc`

```asm
_TFormPerforator000001_Label23DblClick proc near ; DATA XREF: CODE:0047CEA8↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5B4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+400h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+628h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+668h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label24DblClick` — `TFormPerforator000001` @ `0x487524`

```asm
_TFormPerforator000001_Label24DblClick proc near ; DATA XREF: CODE:0047CEBE↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5B8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+404h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+62Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+66Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label25DblClick` — `TFormPerforator000001` @ `0x48756c`

```asm
_TFormPerforator000001_Label25DblClick proc near ; DATA XREF: CODE:0047CED4↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5BCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+408h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+630h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+670h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label26DblClick` — `TFormPerforator000001` @ `0x4875b4`

```asm
_TFormPerforator000001_Label26DblClick proc near ; DATA XREF: CODE:0047CEEA↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5C0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+40Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+634h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+674h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label38DblClick` — `TFormPerforator000001` @ `0x4875fc`

```asm
_TFormPerforator000001_Label38DblClick proc near ; DATA XREF: CODE:0047CF00↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5C4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+418h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+638h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+678h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label39DblClick` — `TFormPerforator000001` @ `0x487644`

```asm
_TFormPerforator000001_Label39DblClick proc near ; DATA XREF: CODE:0047CF16↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5C8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+41Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+63Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+67Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label40DblClick` — `TFormPerforator000001` @ `0x48768c`

```asm
_TFormPerforator000001_Label40DblClick proc near ; DATA XREF: CODE:0047CF2C↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5CCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+420h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+640h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+680h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label41DblClick` — `TFormPerforator000001` @ `0x4876d4`

```asm
_TFormPerforator000001_Label41DblClick proc near ; DATA XREF: CODE:0047CF42↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5D0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+424h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+644h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+684h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label42DblClick` — `TFormPerforator000001` @ `0x48771c`

```asm
_TFormPerforator000001_Label42DblClick proc near ; DATA XREF: CODE:0047CF58↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5D4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+428h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+648h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+688h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label43DblClick` — `TFormPerforator000001` @ `0x487764`

```asm
_TFormPerforator000001_Label43DblClick proc near ; DATA XREF: CODE:0047CF6E↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5D8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+42Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+64Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+68Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label44DblClick` — `TFormPerforator000001` @ `0x4877ac`

```asm
_TFormPerforator000001_Label44DblClick proc near ; DATA XREF: CODE:0047CF84↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5DCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+430h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+650h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+690h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Label45DblClick` — `TFormPerforator000001` @ `0x4877f4`

```asm
_TFormPerforator000001_Label45DblClick proc near ; DATA XREF: CODE:0047CF9A↑o
                push    ebx
                mov     ebx, eax
                mov     dl, 1
                mov     eax, [ebx+5E0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+434h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+654h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1
                mov     eax, [ebx+694h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Rgd20Change` — `TFormPerforator000001` @ `0x48783c`

```asm
_TFormPerforator000001_Rgd20Change proc near ; DATA XREF: CODE:0047CFB0↑o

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
                push    offset loc_4878CA
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5A8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____1.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+3F4h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+484h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+3F4h] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_4878D1

loc_4878B9:                             ; CODE XREF: _TFormPerforator000001_Rgd20Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_4878CA:                             ; DATA XREF: _TFormPerforator000001_Rgd20Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_4878B9
; ---------------------------------------------------------------------------

loc_4878D1:                             ; CODE XREF: _TFormPerforator000001_Rgd20Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_Rgd20Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `Rgd21Change` — `TFormPerforator000001` @ `0x4878e4`

```asm
_TFormPerforator000001_Rgd21Change proc near ; DATA XREF: CODE:0047CFC2↑o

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
                push    offset loc_487972
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____2.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+3F8h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+484h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+3F8h] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_487979

loc_487961:                             ; CODE XREF: _TFormPerforator000001_Rgd21Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_487972:                             ; DATA XREF: _TFormPerforator000001_Rgd21Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_487961
; ---------------------------------------------------------------------------

loc_487979:                             ; CODE XREF: _TFormPerforator000001_Rgd21Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_Rgd21Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `Rgd22Change` — `TFormPerforator000001` @ `0x48798c`

```asm
_TFormPerforator000001_Rgd22Change proc near ; DATA XREF: CODE:0047CFD4↑o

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
                push    offset loc_487A1A
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5B0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____3.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+3FCh] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+484h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+3FCh] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_487A21

loc_487A09:                             ; CODE XREF: _TFormPerforator000001_Rgd22Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_487A1A:                             ; DATA XREF: _TFormPerforator000001_Rgd22Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_487A09
; ---------------------------------------------------------------------------

loc_487A21:                             ; CODE XREF: _TFormPerforator000001_Rgd22Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_Rgd22Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `Rgd23Change` — `TFormPerforator000001` @ `0x487a34`

```asm
_TFormPerforator000001_Rgd23Change proc near ; DATA XREF: CODE:0047CFE6↑o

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
                push    offset loc_487AC2
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5B4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____4.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+400h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+484h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+400h] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_487AC9

loc_487AB1:                             ; CODE XREF: _TFormPerforator000001_Rgd23Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_487AC2:                             ; DATA XREF: _TFormPerforator000001_Rgd23Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_487AB1
; ---------------------------------------------------------------------------

loc_487AC9:                             ; CODE XREF: _TFormPerforator000001_Rgd23Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_Rgd23Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `Rgd24Change` — `TFormPerforator000001` @ `0x487adc`

```asm
_TFormPerforator000001_Rgd24Change proc near ; DATA XREF: CODE:0047CFF8↑o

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
                push    offset loc_487B6A
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5B8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____5.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+404h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+484h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+404h] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_487B71

loc_487B59:                             ; CODE XREF: _TFormPerforator000001_Rgd24Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_487B6A:                             ; DATA XREF: _TFormPerforator000001_Rgd24Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_487B59
; ---------------------------------------------------------------------------

loc_487B71:                             ; CODE XREF: _TFormPerforator000001_Rgd24Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_Rgd24Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `Rgd25Change` — `TFormPerforator000001` @ `0x487b84`

```asm
_TFormPerforator000001_Rgd25Change proc near ; DATA XREF: CODE:0047D00A↑o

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
                push    offset loc_487C12
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5BCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____6.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+408h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+484h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+408h] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_487C19

loc_487C01:                             ; CODE XREF: _TFormPerforator000001_Rgd25Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_487C12:                             ; DATA XREF: _TFormPerforator000001_Rgd25Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_487C01
; ---------------------------------------------------------------------------

loc_487C19:                             ; CODE XREF: _TFormPerforator000001_Rgd25Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_Rgd25Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `Rgd26Change` — `TFormPerforator000001` @ `0x487c2c`

```asm
_TFormPerforator000001_Rgd26Change proc near ; DATA XREF: CODE:0047D01C↑o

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
                push    offset loc_487CBA
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5C0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____7.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+40Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+484h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+40Ch] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_487CC1

loc_487CA9:                             ; CODE XREF: _TFormPerforator000001_Rgd26Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_487CBA:                             ; DATA XREF: _TFormPerforator000001_Rgd26Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_487CA9
; ---------------------------------------------------------------------------

loc_487CC1:                             ; CODE XREF: _TFormPerforator000001_Rgd26Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_Rgd26Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `RGd38Change` — `TFormPerforator000001` @ `0x487cd4`

```asm
_TFormPerforator000001_RGd38Change proc near ; DATA XREF: CODE:0047D02E↑o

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
                push    offset loc_487D62
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5C4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____8.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+418h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+480h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+418h] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_487D69

loc_487D51:                             ; CODE XREF: _TFormPerforator000001_RGd38Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_487D62:                             ; DATA XREF: _TFormPerforator000001_RGd38Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_487D51
; ---------------------------------------------------------------------------

loc_487D69:                             ; CODE XREF: _TFormPerforator000001_RGd38Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_RGd38Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `RGd39Change` — `TFormPerforator000001` @ `0x487d7c`

```asm
_TFormPerforator000001_RGd39Change proc near ; DATA XREF: CODE:0047D040↑o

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
                push    offset loc_487E0A
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5C8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____9.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+41Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+480h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+41Ch] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_487E11

loc_487DF9:                             ; CODE XREF: _TFormPerforator000001_RGd39Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_487E0A:                             ; DATA XREF: _TFormPerforator000001_RGd39Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_487DF9
; ---------------------------------------------------------------------------

loc_487E11:                             ; CODE XREF: _TFormPerforator000001_RGd39Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_RGd39Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `RGd40Change` — `TFormPerforator000001` @ `0x487e24`

```asm
_TFormPerforator000001_RGd40Change proc near ; DATA XREF: CODE:0047D052↑o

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
                push    offset loc_487EB2
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5CCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____10.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+420h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+480h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+420h] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_487EB9

loc_487EA1:                             ; CODE XREF: _TFormPerforator000001_RGd40Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_487EB2:                             ; DATA XREF: _TFormPerforator000001_RGd40Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_487EA1
; ---------------------------------------------------------------------------

loc_487EB9:                             ; CODE XREF: _TFormPerforator000001_RGd40Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_RGd40Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `RGd41Change` — `TFormPerforator000001` @ `0x487ecc`

```asm
_TFormPerforator000001_RGd41Change proc near ; DATA XREF: CODE:0047D064↑o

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
                push    offset loc_487F5A
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5D0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____11.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+424h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+480h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+424h] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_487F61

loc_487F49:                             ; CODE XREF: _TFormPerforator000001_RGd41Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_487F5A:                             ; DATA XREF: _TFormPerforator000001_RGd41Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_487F49
; ---------------------------------------------------------------------------

loc_487F61:                             ; CODE XREF: _TFormPerforator000001_RGd41Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_RGd41Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `RGd42Change` — `TFormPerforator000001` @ `0x487f74`

```asm
_TFormPerforator000001_RGd42Change proc near ; DATA XREF: CODE:0047D076↑o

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
                push    offset loc_488002
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____12.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+428h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+480h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+428h] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_488009

loc_487FF1:                             ; CODE XREF: _TFormPerforator000001_RGd42Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_488002:                             ; DATA XREF: _TFormPerforator000001_RGd42Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_487FF1
; ---------------------------------------------------------------------------

loc_488009:                             ; CODE XREF: _TFormPerforator000001_RGd42Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_RGd42Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `RGd43Change` — `TFormPerforator000001` @ `0x48801c`

```asm
_TFormPerforator000001_RGd43Change proc near ; DATA XREF: CODE:0047D088↑o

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
                push    offset loc_4880AA
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5D8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____13.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+42Ch] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+480h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+42Ch] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_4880B1

loc_488099:                             ; CODE XREF: _TFormPerforator000001_RGd43Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_4880AA:                             ; DATA XREF: _TFormPerforator000001_RGd43Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_488099
; ---------------------------------------------------------------------------

loc_4880B1:                             ; CODE XREF: _TFormPerforator000001_RGd43Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_RGd43Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `RGd44Change` — `TFormPerforator000001` @ `0x4880c4`

```asm
_TFormPerforator000001_RGd44Change proc near ; DATA XREF: CODE:0047D09A↑o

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
                push    offset loc_488152
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5DCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____14.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+430h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+480h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+430h] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_488159

loc_488141:                             ; CODE XREF: _TFormPerforator000001_RGd44Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_488152:                             ; DATA XREF: _TFormPerforator000001_RGd44Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_488141
; ---------------------------------------------------------------------------

loc_488159:                             ; CODE XREF: _TFormPerforator000001_RGd44Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_RGd44Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `RGd45Change` — `TFormPerforator000001` @ `0x48816c`

```asm
_TFormPerforator000001_RGd45Change proc near ; DATA XREF: CODE:0047D0AC↑o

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
                push    offset loc_4881FA
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     edx, [ebp+var_8]
                mov     eax, [ebx+5E0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                lea     eax, [ebp+var_4] ; int
                mov     edx, offset _str____15.Text ; void *
                call    @System@@LStrCat$qqrv ; System::__linkproc__ LStrCat(void)
                mov     edx, [ebp+var_4] ; System::AnsiString
                mov     eax, [ebx+434h] ; this
                call    @Controls@TControl@SetText$qqrx17System@AnsiString ; Controls::TControl::SetText(System::AnsiString)
                mov     edx, [ebx+480h]
                mov     edx, [edx+40h]
                mov     eax, [ebx+434h] ; this
                sub     edx, [eax+48h]  ; int
                call    @Controls@TControl@SetLeft$qqri ; Controls::TControl::SetLeft(int)
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_488201

loc_4881E9:                             ; CODE XREF: _TFormPerforator000001_RGd45Change+93↓j
                lea     eax, [ebp+var_8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_4881FA:                             ; DATA XREF: _TFormPerforator000001_RGd45Change+D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_4881E9
; ---------------------------------------------------------------------------

loc_488201:                             ; CODE XREF: _TFormPerforator000001_RGd45Change+8D↑j
                                        ; DATA XREF: _TFormPerforator000001_RGd45Change+78↑o
                pop     ebx
                pop     ecx
                pop     ecx
                pop     ebp
                retn
```

## `RGd19DblClick` — `TFormPerforator000001` @ `0x488214`

```asm
_TFormPerforator000001_RGd19DblClick proc near ; DATA XREF: CODE:0047D0BE↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5A0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3F0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+618h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+658h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Rgd20DblClick` — `TFormPerforator000001` @ `0x48825c`

```asm
_TFormPerforator000001_Rgd20DblClick proc near ; DATA XREF: CODE:0047D0D2↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5A8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3F4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+61Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+65Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Rgd21DblClick` — `TFormPerforator000001` @ `0x4882a4`

```asm
_TFormPerforator000001_Rgd21DblClick proc near ; DATA XREF: CODE:0047D0E6↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5ACh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3F8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+620h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+660h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Rgd22DblClick` — `TFormPerforator000001` @ `0x4882ec`

```asm
_TFormPerforator000001_Rgd22DblClick proc near ; DATA XREF: CODE:0047D0FA↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5B0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+3FCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+624h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+664h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Rgd23DblClick` — `TFormPerforator000001` @ `0x488334`

```asm
_TFormPerforator000001_Rgd23DblClick proc near ; DATA XREF: CODE:0047D10E↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5B4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+400h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+628h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+668h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Rgd24DblClick` — `TFormPerforator000001` @ `0x48837c`

```asm
_TFormPerforator000001_Rgd24DblClick proc near ; DATA XREF: CODE:0047D122↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5B8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+404h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+62Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+66Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Rgd25DblClick` — `TFormPerforator000001` @ `0x4883c4`

```asm
_TFormPerforator000001_Rgd25DblClick proc near ; DATA XREF: CODE:0047D136↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5BCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+408h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+630h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+670h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `Rgd26DblClick` — `TFormPerforator000001` @ `0x48840c`

```asm
_TFormPerforator000001_Rgd26DblClick proc near ; DATA XREF: CODE:0047D14A↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5C0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+40Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+634h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+674h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `RGd38DblClick` — `TFormPerforator000001` @ `0x488454`

```asm
_TFormPerforator000001_RGd38DblClick proc near ; DATA XREF: CODE:0047D15E↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5C4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+418h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+638h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+678h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `RGd39DblClick` — `TFormPerforator000001` @ `0x48849c`

```asm
_TFormPerforator000001_RGd39DblClick proc near ; DATA XREF: CODE:0047D172↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5C8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+41Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+63Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+67Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `RGd40DblClick` — `TFormPerforator000001` @ `0x4884e4`

```asm
_TFormPerforator000001_RGd40DblClick proc near ; DATA XREF: CODE:0047D186↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5CCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+420h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+640h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+680h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `RGd41DblClick` — `TFormPerforator000001` @ `0x48852c`

```asm
_TFormPerforator000001_RGd41DblClick proc near ; DATA XREF: CODE:0047D19A↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5D0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+424h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+644h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+684h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `RGd42DblClick` — `TFormPerforator000001` @ `0x488574`

```asm
_TFormPerforator000001_RGd42DblClick proc near ; DATA XREF: CODE:0047D1AE↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5D4h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+428h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+648h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+688h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `RGd43DblClick` — `TFormPerforator000001` @ `0x4885bc`

```asm
_TFormPerforator000001_RGd43DblClick proc near ; DATA XREF: CODE:0047D1C2↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5D8h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+42Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+64Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+68Ch]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `RGd44DblClick` — `TFormPerforator000001` @ `0x488604`

```asm
_TFormPerforator000001_RGd44DblClick proc near ; DATA XREF: CODE:0047D1D6↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5DCh]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+430h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+650h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+690h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `RGd45DblClick` — `TFormPerforator000001` @ `0x48864c`

```asm
_TFormPerforator000001_RGd45DblClick proc near ; DATA XREF: CODE:0047D1EA↑o
                push    ebx
                mov     ebx, eax
                xor     edx, edx
                mov     eax, [ebx+5E0h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+434h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+654h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                xor     edx, edx
                mov     eax, [ebx+694h]
                mov     ecx, [eax]
                call    dword ptr [ecx+64h]
                mov     dl, 1           ; bool
                mov     eax, [ebx+5E4h] ; this
                call    @Actnlist@TCustomAction@SetEnabled$qqro ; Actnlist::TCustomAction::SetEnabled(bool)
                pop     ebx
                retn
```

## `N13Click` — `TFormPerforator000001` @ `0x488694`

```asm
_TFormPerforator000001_N13Click proc near ; DATA XREF: CODE:0047D1FE↑o
                mov     eax, ds:off_48B55C
                mov     eax, [eax]      ; this
                call    @Forms@TCustomForm@Show$qqrv ; Forms::TCustomForm::Show(void)
                retn
```

## `Action2Execute` — `TFormPerforator000001` @ `0x4886a4`

```asm
_TFormPerforator000001_Action2Execute proc near ; DATA XREF: CODE:0047D20D↑o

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
                mov     ecx, 20h

loc_4886AC:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+D↓j
                push    0
                push    0
                dec     ecx
                jnz     short loc_4886AC
                push    ebx
                push    esi
                push    edi
                mov     esi, eax
                mov     edi, ds:off_48B55C
                xor     eax, eax
                push    ebp
                push    offset loc_489150
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                mov     eax, [edi]
                mov     eax, [eax+2F8h]
                mov     edx, [eax]
                call    dword ptr [edx+0D8h]
                mov     ebx, 1

loc_4886E1:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+5D↓j
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                xor     edx, edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                inc     ebx
                cmp     ebx, 11h
                jnz     short loc_4886E1
                mov     ebx, 1
                mov     eax, [esi+3F0h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488778
                lea     edx, [ebp+var_8]
                mov     eax, [esi+5A0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_8] ; System::AnsiString
                lea     edx, [ebp+var_4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_4]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_10]
                mov     eax, [esi+5A0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_10] ; System::AnsiString
                lea     edx, [ebp+var_C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_C]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488778:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+71↑j
                mov     eax, [esi+3F4h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4887E8
                lea     edx, [ebp+var_18]
                mov     eax, [esi+5A8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_18] ; System::AnsiString
                lea     edx, [ebp+var_14]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_14]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_20]
                mov     eax, [esi+5A8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_20] ; System::AnsiString
                lea     edx, [ebp+var_1C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_1C]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_4887E8:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+E1↑j
                mov     eax, [esi+3F8h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488858
                lea     edx, [ebp+var_28]
                mov     eax, [esi+5ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_28] ; System::AnsiString
                lea     edx, [ebp+var_24]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_24]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_30]
                mov     eax, [esi+5ACh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_30] ; System::AnsiString
                lea     edx, [ebp+var_2C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_2C]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488858:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+151↑j
                mov     eax, [esi+3FCh]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4888C8
                lea     edx, [ebp+var_38]
                mov     eax, [esi+5B0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_38] ; System::AnsiString
                lea     edx, [ebp+var_34]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_34]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_40]
                mov     eax, [esi+5B0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_40] ; System::AnsiString
                lea     edx, [ebp+var_3C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_3C]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_4888C8:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+1C1↑j
                mov     eax, [esi+400h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488938
                lea     edx, [ebp+var_48]
                mov     eax, [esi+5B4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_48] ; System::AnsiString
                lea     edx, [ebp+var_44]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_44]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_50]
                mov     eax, [esi+5B4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_50] ; System::AnsiString
                lea     edx, [ebp+var_4C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_4C]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488938:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+231↑j
                mov     eax, [esi+404h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_4889A8
                lea     edx, [ebp+var_58]
                mov     eax, [esi+5B8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_58] ; System::AnsiString
                lea     edx, [ebp+var_54]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_54]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_60]
                mov     eax, [esi+5B8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_60] ; System::AnsiString
                lea     edx, [ebp+var_5C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_5C]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_4889A8:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+2A1↑j
                mov     eax, [esi+408h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488A18
                lea     edx, [ebp+var_68]
                mov     eax, [esi+5BCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_68] ; System::AnsiString
                lea     edx, [ebp+var_64]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_64]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_70]
                mov     eax, [esi+5BCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_70] ; System::AnsiString
                lea     edx, [ebp+var_6C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_6C]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488A18:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+311↑j
                mov     eax, [esi+40Ch]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488A88
                lea     edx, [ebp+var_78]
                mov     eax, [esi+5C0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_78] ; System::AnsiString
                lea     edx, [ebp+var_74]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_74]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_80]
                mov     eax, [esi+5C0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_80] ; System::AnsiString
                lea     edx, [ebp+var_7C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_7C]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488A88:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+381↑j
                mov     eax, [esi+418h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488B10
                lea     edx, [ebp+var_88]
                mov     eax, [esi+5C4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_88] ; System::AnsiString
                lea     edx, [ebp+var_84]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_84]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_90]
                mov     eax, [esi+5C4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_90] ; System::AnsiString
                lea     edx, [ebp+var_8C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_8C]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488B10:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+3F1↑j
                mov     eax, [esi+41Ch]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488B98
                lea     edx, [ebp+var_98]
                mov     eax, [esi+5C8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_98] ; System::AnsiString
                lea     edx, [ebp+var_94]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_94]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_A0]
                mov     eax, [esi+5C8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_A0] ; System::AnsiString
                lea     edx, [ebp+var_9C]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_9C]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488B98:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+479↑j
                mov     eax, [esi+420h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488C20
                lea     edx, [ebp+var_A8]
                mov     eax, [esi+5CCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_A8] ; System::AnsiString
                lea     edx, [ebp+var_A4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_A4]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_B0]
                mov     eax, [esi+5CCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_B0] ; System::AnsiString
                lea     edx, [ebp+var_AC]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_AC]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488C20:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+501↑j
                mov     eax, [esi+424h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488CA8
                lea     edx, [ebp+var_B8]
                mov     eax, [esi+5D0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_B8] ; System::AnsiString
                lea     edx, [ebp+var_B4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_B4]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_C0]
                mov     eax, [esi+5D0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C0] ; System::AnsiString
                lea     edx, [ebp+var_BC]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_BC]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488CA8:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+589↑j
                mov     eax, [esi+428h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488D30
                lea     edx, [ebp+var_C8]
                mov     eax, [esi+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_C8] ; System::AnsiString
                lea     edx, [ebp+var_C4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_C4]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_D0]
                mov     eax, [esi+5D4h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_D0] ; System::AnsiString
                lea     edx, [ebp+var_CC]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_CC]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488D30:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+611↑j
                mov     eax, [esi+42Ch]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488DB8
                lea     edx, [ebp+var_D8]
                mov     eax, [esi+5D8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_D8] ; System::AnsiString
                lea     edx, [ebp+var_D4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_D4]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_E0]
                mov     eax, [esi+5D8h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_E0] ; System::AnsiString
                lea     edx, [ebp+var_DC]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_DC]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488DB8:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+699↑j
                mov     eax, [esi+430h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488E40
                lea     edx, [ebp+var_E8]
                mov     eax, [esi+5DCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_E8] ; System::AnsiString
                lea     edx, [ebp+var_E4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_E4]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_F0]
                mov     eax, [esi+5DCh] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_F0] ; System::AnsiString
                lea     edx, [ebp+var_EC]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_EC]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488E40:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+721↑j
                mov     eax, [esi+434h]
                mov     edx, [eax]
                call    dword ptr [edx+50h]
                cmp     al, 1
                jnz     short loc_488EC8
                lea     edx, [ebp+var_F8]
                mov     eax, [esi+5E0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_F8] ; System::AnsiString
                lea     edx, [ebp+var_F4]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     eax, [ebp+var_F4]
                push    eax
                mov     eax, [edi]
                mov     eax, [eax+2FCh]
                mov     eax, [eax+208h] ; this
                mov     edx, ebx        ; int
                call    sub_43A168
                pop     edx
                call    unknown_libname_632 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                lea     edx, [ebp+var_100]
                mov     eax, [esi+5E0h] ; this
                call    @Controls@TControl@GetText$qqrv ; Controls::TControl::GetText(void)
                mov     eax, [ebp+var_100] ; System::AnsiString
                lea     edx, [ebp+var_FC]
                call    @Sysutils@Trim$qqrx17System@AnsiString ; Sysutils::Trim(System::AnsiString)
                mov     edx, [ebp+var_FC]
                lea     eax, dword_48CDD0[ebx*4]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                inc     ebx

loc_488EC8:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+7A9↑j
                mov     eax, ebx
                dec     eax
                mov     ds:dword_48CE10, eax
                cmp     ebx, 5
                jle     short loc_488EE2
                imul    edx, eax, 3Eh ; '>'
                add     edx, 28h ; '('  ; int
                mov     eax, [edi]      ; this
                call    @Controls@TControl@SetWidth$qqri ; Controls::TControl::SetWidth(int)

loc_488EE2:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+82F↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_48915A

loc_488EEF:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+AB1↓j
                lea     eax, [ebp+var_100]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_FC]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_F8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_F4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_F0]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_EC]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_E8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_E4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_E0]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_DC]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_D8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_D4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_D0]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_CC]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_C8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_C4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_C0]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_BC]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_B8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_B4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_B0]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_AC]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_A8]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_A4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_A0]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_9C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_98]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_94]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_90]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_8C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_88]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_84]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_80]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_7C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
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
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                lea     eax, [ebp+var_3C]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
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

loc_489150:                             ; DATA XREF: _TFormPerforator000001_Action2Execute+1D↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     loc_488EEF
; ---------------------------------------------------------------------------

loc_48915A:                             ; CODE XREF: _TFormPerforator000001_Action2Execute+AAB↑j
                                        ; DATA XREF: _TFormPerforator000001_Action2Execute+846↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn
```

## `Button1Click` — `TFormPerforator000001` @ `0x489164`

```asm
_TFormPerforator000001_Button1Click proc near ; DATA XREF: CODE:0047D222↑o
                push    esi
                mov     edx, [eax+5E4h]
                mov     si, 0FFF3h
                call    @System@@CallDynaInst$qqrv ; System::__linkproc__ CallDynaInst(void)
                pop     esi
                retn
```

## `N18Click` — `TFormPerforator000001` @ `0x489178`

```asm
_TFormPerforator000001_N18Click proc near ; DATA XREF: CODE:0047D235↑o
                mov     eax, ds:off_48B42C
                mov     eax, [eax]      ; this
                call    @Forms@TCustomForm@Show$qqrv ; Forms::TCustomForm::Show(void)
                retn
```

## `HeaderControl2MouseMove` — `TFormPerforator000001` @ `0x489188`

```asm
_TFormPerforator000001_HeaderControl2MouseMove proc near
                                        ; DATA XREF: CODE:0047D244↑o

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
                push    offset loc_4892CA
                push    dword ptr fs:[eax]
                mov     fs:[eax], esp
                lea     eax, [ebp+var_4]
                mov     edx, [ebx+6A8h]
                call    @System@@LStrLAsg$qqrpvpxv ; System::__linkproc__ LStrLAsg(void *,void *)
                mov     eax, [ebx+36Ch]
                mov     eax, [eax+208h]
                call    sub_419E38
                mov     edi, eax
                dec     edi
                test    edi, edi
                jl      loc_489289
                inc     edi
                xor     esi, esi

loc_4891D3:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseMove+FB↓j
                mov     eax, [ebx+36Ch]
                mov     eax, [eax+208h]
                call    sub_419E38
                mov     edx, eax
                dec     edx             ; int
                mov     eax, [ebx+36Ch]
                mov     eax, [eax+208h] ; this
                call    sub_43A168
                call    @Comctrls@THeaderSection@GetLeft$qqrv ; Comctrls::THeaderSection::GetLeft(void)
                cmp     eax, [ebp+arg_4]
                jge     short loc_489225
                mov     eax, [ebx+36Ch]
                mov     eax, [eax+208h] ; this
                mov     edx, esi        ; int
                call    sub_43A168
                mov     edx, [eax+0Ch]
                lea     eax, [ebx+6A8h]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)
                jmp     short loc_489281
; ---------------------------------------------------------------------------

loc_489225:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseMove+78↑j
                mov     eax, [ebx+36Ch]
                mov     eax, [eax+208h] ; this
                mov     edx, esi        ; int
                call    sub_43A168
                call    @Comctrls@THeaderSection@GetLeft$qqrv ; Comctrls::THeaderSection::GetLeft(void)
                cmp     eax, [ebp+arg_4]
                jge     short loc_489281
                lea     edx, [esi+1]    ; int
                mov     eax, [ebx+36Ch]
                mov     eax, [eax+208h] ; this
                call    sub_43A168
                call    @Comctrls@THeaderSection@GetLeft$qqrv ; Comctrls::THeaderSection::GetLeft(void)
                cmp     eax, [ebp+arg_4]
                jle     short loc_489281
                mov     eax, [ebx+36Ch]
                mov     eax, [eax+208h] ; this
                mov     edx, esi        ; int
                call    sub_43A168
                mov     edx, [eax+0Ch]
                lea     eax, [ebx+6A8h]
                call    @System@@LStrAsg$qqrpvpxv ; System::__linkproc__ LStrAsg(void *,void *)

loc_489281:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseMove+9B↑j
                                        ; _TFormPerforator000001_HeaderControl2MouseMove+B8↑j ...
                inc     esi
                dec     edi
                jnz     loc_4891D3

loc_489289:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseMove+42↑j
                mov     eax, [ebp+arg_4]
                mov     [ebp+var_C], eax
                mov     eax, [ebp+arg_0]
                mov     [ebp+var_8], eax
                mov     eax, [ebp+var_4]
                mov     edx, [ebx+6A8h]
                call    @System@@LStrCmp$qqrv ; System::__linkproc__ LStrCmp(void)
                jz      short loc_4892B4
                mov     eax, ds:off_48B450
                mov     eax, [eax]
                lea     edx, [ebp+var_C]
                call    @Forms@TApplication@ActivateHint$qqrrx12Types@TPoint ; Forms::TApplication::ActivateHint(Types::TPoint &)

loc_4892B4:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseMove+11B↑j
                xor     eax, eax
                pop     edx
                pop     ecx
                pop     ecx
                mov     fs:[eax], edx
                push    offset loc_4892D1

loc_4892C1:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseMove+147↓j
                lea     eax, [ebp+var_4]
                call    @System@@LStrClr$qqrpv ; System::__linkproc__ LStrClr(void *)
                retn
; ---------------------------------------------------------------------------

loc_4892CA:                             ; DATA XREF: _TFormPerforator000001_HeaderControl2MouseMove+13↑o
                jmp     unknown_libname_69 ; BDS 2005-2007 and Delphi6-7 Visual Component Library
; ---------------------------------------------------------------------------
                jmp     short loc_4892C1
; ---------------------------------------------------------------------------

loc_4892D1:                             ; CODE XREF: _TFormPerforator000001_HeaderControl2MouseMove+141↑j
                                        ; DATA XREF: _TFormPerforator000001_HeaderControl2MouseMove+134↑o
                pop     edi
                pop     esi
                pop     ebx
                mov     esp, ebp
                pop     ebp
                retn    8
```

## `N16Click` — `TFormPerforator000001` @ `0x4892dc`

```asm
_TFormPerforator000001_N16Click proc near ; DATA XREF: CODE:0047D262↑o
                push    1               ; nShowCmd
                push    0               ; lpDirectory
                push    0               ; lpParameters
                push    offset File     ; "help.chm"
                push    0               ; lpOperation
                mov     eax, ds:off_48B450
                mov     eax, [eax]
                mov     eax, [eax+44h]  ; this
                call    @Controls@TWinControl@GetHandle$qqrv ; Controls::TWinControl::GetHandle(void)
                push    eax             ; hwnd
                call    ShellExecuteA
                retn
```

## `L11DblClick` — `TFormPerforator000001` @ `0x48930c`

```asm
_TFormPerforator000001_L11DblClick proc near ; DATA XREF: CODE:0047D286↑o
                mov     eax, [eax+598h]
                cmp     byte ptr [eax+57h], 0
                jnz     short loc_489323
                mov     eax, ds:dword_48CDC8
                call    _TFormPerforator000001_ListBox1DblClick
                retn
; ---------------------------------------------------------------------------

loc_489323:                             ; CODE XREF: _TFormPerforator000001_L11DblClick+A↑j
                mov     eax, ds:dword_48CDC8
                call    _TFormPerforator000001_MaskEdit1DblClick
                retn
```

## `Panel7DblClick` — `TFormPerforator000001` @ `0x489330`

```asm
_TFormPerforator000001_Panel7DblClick proc near ; DATA XREF: CODE:0047D271↑o
                mov     eax, [eax+598h]
                cmp     byte ptr [eax+57h], 0
                jnz     short loc_489347
                mov     eax, ds:dword_48CDC8
                call    _TFormPerforator000001_ListBox1DblClick
                retn
; ---------------------------------------------------------------------------

loc_489347:                             ; CODE XREF: _TFormPerforator000001_Panel7DblClick+A↑j
                mov     eax, ds:dword_48CDC8
                call    _TFormPerforator000001_MaskEdit1DblClick
                retn
```

## `L1DblClick` — `TFormPerforator000001` @ `0x489354`

```asm
_TFormPerforator000001_L1DblClick proc near ; DATA XREF: CODE:0047D298↑o
                mov     eax, [eax+598h]
                cmp     byte ptr [eax+57h], 0
                jnz     short loc_48936B
                mov     eax, ds:dword_48CDC8
                call    _TFormPerforator000001_ListBox1DblClick
                retn
; ---------------------------------------------------------------------------

loc_48936B:                             ; CODE XREF: _TFormPerforator000001_L1DblClick+A↑j
                mov     eax, ds:dword_48CDC8
                call    _TFormPerforator000001_MaskEdit1DblClick
                retn
```

## `SpeedButton1Click` — `TFormPerforator000001` @ `0x489378`

```asm
_TFormPerforator000001_SpeedButton1Click proc near ; DATA XREF: CODE:0047D2A9↑o
                call    _TFormPerforator000001_MenuResetClick
                retn
```

## `SBBreakPointClick` — `TFormPerforator000001` @ `0x489380`

```asm
_TFormPerforator000001_SBBreakPointClick proc near ; DATA XREF: CODE:0047D2C1↑o
                call    _TFormPerforator000001_MenuSetBreakpointClick
                retn
```

## `N10Click` — `TFormPerforator000001` @ `0x489388`

```asm
_TFormPerforator000001_N10Click proc near ; DATA XREF: CODE:0047D2D9↑o
                mov     eax, ds:off_48B59C
                mov     eax, [eax]

unknown_libname_1140:                   ; BDS 2005-2007 and Delphi6-7 Visual Component Library
                mov     edx, [eax]
                call    dword ptr [edx+0ECh]
                retn
```
