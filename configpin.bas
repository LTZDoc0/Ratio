#ifndef SCI_INSERTTEXT
#define SCI_INSERTTEXT 2003
#endif

Const CP_W = 1700
Const CP_H = 960
Const CP_DX = 1170
Const CP_DW = 518
Const CP_DIS_W = 1144
Const CP_DIS_H = 650

Const IDC_CP_MICRO = 7601
Const IDC_CP_CONT = 7602
Const IDC_CP_SCHEDA = 7603
Const IDC_CP_FCPU = 7604
Const IDC_CP_DIS = 7605
Const IDC_CP_AVVISI = 7606
Const IDC_CP_PININFO = 7607
Const IDC_CP_FUNZ = 7608
Const IDC_CP_ELEM = 7609
Const IDC_CP_NOME = 7610
Const IDC_CP_TIPO = 7611
Const IDC_CP_OPZ_ET0 = 7612
Const IDC_CP_OPZ_L0 = 7616
Const IDC_CP_OPZ_E0 = 7620
Const IDC_CP_RUOLI = 7624
Const IDC_CP_AUTO = 7625
Const IDC_CP_ELIMINA = 7626
Const IDC_CP_AGG_TIPO = 7627
Const IDC_CP_AGG = 7628
Const IDC_CP_NOTA = 7629
Const IDC_CP_ARD = 7630
Const IDC_CP_AVR = 7631
Const IDC_CP_GENERA = 7632
Const IDC_CP_CHIUDI = 7633
Const IDC_CP_ESITO = 7634

Dim Shared cpHwnd As HWND
Dim Shared cpClassiFatte As Boolean
Dim Shared cpClasseFin As ZString * 32 = "RatioConfigPin"
Dim Shared cpClasseDis As ZString * 32 = "RatioConfigPinDisegno"
Dim Shared cpClasseLista As ZString * 32 = "RatioConfigPinLista"
Dim Shared cpFontPin As HFONT
Dim Shared cpFontSu As HFONT
Dim Shared cpFontGiu As HFONT
Dim Shared cpFontTitolo As HFONT
Dim Shared cpFontGrassetto As HFONT
Dim Shared cpPadSel As String
Dim Shared cpBloccoSel As Long = -1
Dim Shared cpAggiornando As Boolean
Dim Shared cpMcuRichiesto As String
Dim Shared cpMicroElenco() As String
Dim Shared cpMicroN As Long
Dim Shared cpSchedeElenco() As Long
Dim Shared cpSchedeN As Long
Dim Shared cpFunzCod() As String
Dim Shared cpFunzN As Long
Dim Shared cpAggCod() As String
Dim Shared cpAggN As Long
Dim Shared cpHitN As Long
Dim Shared cpHitPad() As String
Dim Shared cpHitRc() As RECT
Dim Shared cpLAvvTesto() As String
Dim Shared cpLAvvColore() As Long
Dim Shared cpLAvvN As Long
Dim Shared cpLRuoTesto() As String
Dim Shared cpLRuoColore() As Long
Dim Shared cpLRuoN As Long
Dim Shared cpEsito As String
Dim Shared cpArmSoloNativo As Boolean

Declare Sub CpAggiornaTutto()
Declare Sub CpAggiornaElemento()
Declare Sub CpAggiornaPin()

Function CpNomeNativo() As String
    Select Case cpFam
        Case "rp"
            Return TX("cp.codice_sdk", "Pico SDK nativo")
        Case "stm32"
            Return TX("cp.codice_hal", "HAL STM32 nativo")
        Case "teensy"
            Return TX("cp.codice_nativo", "Nativo")
    End Select
    Return TX("cp.codice_avr", "avr-libc nativo")
End Function

Function CpVarianteRp2350b() As Boolean
    Dim testo As String
    If LeggiFileBinario(ValoreProprieta("build.variant.path") & "\pins_arduino.h", testo) = False Then
        Return False
    End If
    Return CBool(InStr(testo, "PICO_RP2350A 0") > 0)
End Function

Function CpRilevaArm(ByRef fam As String, ByRef mcu As String, ByRef arduino As Boolean, ByRef fcpu As LongInt, ByRef errore As String) As Boolean
    fam = ""
    mcu = ""
    errore = ""
    cpMpy = False
    If ProgettoMicroPython() Then
        cpMpy = True
        arduino = False
        fam = MpyFamiglia(mpyScheda)
        Dim serieP As String = MpySerie(mpyScheda)
        Select Case fam
            Case "rp"
                mcu = IIf(serieP = "rp2350", "rp2350a", "rp2040")
                fcpu = IIf(serieP = "rp2350", 150000000, 125000000)
            Case "teensy"
                mcu = LCase(mpyScheda)
                fcpu = 600000000
            Case Else
                fam = "stm32"
                Dim prefisso As String = UCase(serieP)
                If Left(UCase(mpyScheda), 7) = "NUCLEO_" Then
                    prefisso = "STM32" & Left(Mid(UCase(mpyScheda), 8), 6)
                ElseIf Right(prefisso, 2) = "XX" OrElse Right(prefisso, 3) = "XXQ" Then
                    prefisso = Left(prefisso, 9)
                Else
                    prefisso = Left(prefisso, 9)
                End If
                Dim elenco As String = LeggiFileTesto(ExePath() & "\schede_db\pin\stm32\elenco.txt")
                Dim righe() As String
                Dim nr As Long = DividiRighe(elenco, righe())
                For k As Long = 0 To nr - 1
                    Dim id As String = Left(righe(k), InStr(righe(k) & "=", "=") - 1)
                    If Left(UCase(id), Len(prefisso)) = prefisso Then
                        If mcu = "" OrElse (Right(id, 2) = "Tx" AndAlso Right(mcu, 2) <> "Tx") Then
                            mcu = id
                        End If
                    End If
                Next
                If mcu = "" Then
                    errore = TX("cp.stm_scheda", "Non riconosco il microcontrollore della scheda STM32 scelta.")
                    Return False
                End If
                fcpu = 0
        End Select
        Return True
    End If
    If ProgettoPico() Then
        fam = "rp"
        arduino = False
        If PicoPiattaforma(picoScheda) = "rp2040" Then
            mcu = "rp2040"
            fcpu = 125000000
        Else
            mcu = "rp2350a"
            fcpu = 150000000
        End If
        Return True
    End If
    If ProgettoStm() Then
        LeggiConfigStm()
        fam = "stm32"
        arduino = False
        mcu = stmMcu
        fcpu = CLngInt(stmMhz) * 1000000
        Return True
    End If
    If ProgettoTeensy() Then
        errore = TX("cp.teensy_nativo", "Per i Teensy il configuratore genera codice Arduino: apri uno sketch Teensyduino.")
        Return False
    End If
    If ProgettoMMBasic() OrElse ProgettoPic() OrElse ProgettoAvrC() Then
        Return False
    End If
    Dim f As String = LCase(schedaFqbn)
    If Left(f, 14) = "rp2040:rp2040:" Then
        fam = "rp"
        arduino = True
        Dim cursorePrima As HCURSOR = SetCursor(LoadCursor(NULL, IDC_WAIT))
        LeggiProprietaScheda()
        SetCursor(cursorePrima)
        If LCase(ValoreProprieta("build.chip")) = "rp2040" Then
            mcu = "rp2040"
        ElseIf CpVarianteRp2350b() Then
            mcu = "rp2350b"
        Else
            mcu = "rp2350a"
        End If
        fcpu = ValLng(CpSostituisci(UCase(ValoreProprieta("build.f_cpu")), "L", ""))
        Return True
    End If
    If SchedaStmArduino() Then
        fam = "stm32"
        arduino = True
        Dim i As Long = StmIndiceMcuArduino()
        If i < 0 Then
            errore = TX("cp.stm_scheda", "Non riconosco il microcontrollore della scheda STM32 scelta.")
            Return False
        End If
        mcu = smR(i).nome
        fcpu = CLngInt(smR(i).mhz) * 1000000
        Return True
    End If
    If SchedaTeensyArduino() Then
        fam = "teensy"
        arduino = True
        Dim k As Long = InStrRev(f, ":")
        Dim s As String = Mid(f, k + 1)
        If InStr(f, "teensy:avr:teensy4") = 0 Then
            k = InStr(f, "teensy:avr:")
            s = Mid(f, k + 11)
        Else
            s = Mid(f, 12)
        End If
        If InStr(s, ":") > 0 Then
            s = Left(s, InStr(s, ":") - 1)
        End If
        If s <> "teensy40" AndAlso s <> "teensy41" Then
            errore = TX("cp.teensy_solo4", "Il configuratore conosce i Teensy 4.0 e 4.1.")
            Return False
        End If
        mcu = s
        fcpu = 600000000
        Return True
    End If
    Return False
End Function

Function ProgettoConfigurabilePin() As Boolean
    If ProgettoSimulabileAvr() Then
        Return True
    End If
    If inizioAttivo Then
        Return False
    End If
    If ProgettoPico() OrElse ProgettoStm() OrElse ProgettoMicroPython() Then
        Return True
    End If
    If ProgettoMMBasic() OrElse ProgettoPic() OrElse ProgettoAvrC() OrElse ProgettoTeensy() Then
        Return False
    End If
    Dim f As String = LCase(schedaFqbn)
    Return CBool(Left(f, 14) = "rp2040:rp2040:" OrElse Left(f, 25) = "stmicroelectronics:stm32:" OrElse InStr(f, "teensy:avr:teensy4") > 0)
End Function

Sub CpAggiornaCMake()
    If cpgLib = "" Then
        Exit Sub
    End If
    Dim percorso As String = CartellaProgetto() & "\CMakeLists.txt"
    Dim testo As String
    If LeggiFileBinario(percorso, testo) = False Then
        Exit Sub
    End If
    Dim k As Long = InStr(testo, "target_link_libraries(")
    If k = 0 Then
        Exit Sub
    End If
    Dim f As Long = InStr(k, testo, ")")
    If f = 0 Then
        Exit Sub
    End If
    Dim dentro As String = Mid(testo, k, f - k)
    Dim l() As String
    Dim n As Long = CpCampi(cpgLib, " ", l())
    Dim aggiunte As String = ""
    For i As Long = 0 To n - 1
        If l(i) <> "" AndAlso InStr(dentro & " ", " " & l(i) & " ") = 0 AndAlso InStr(dentro & ")", " " & l(i) & ")") = 0 Then
            aggiunte &= " " & l(i)
        End If
    Next
    If aggiunte = "" Then
        Exit Sub
    End If
    testo = Left(testo, f - 1) & aggiunte & Mid(testo, f)
    ScriviFileBinario(percorso, testo)
End Sub

Function CpColoreTipo(ByVal t As Long) As Long
    Select Case t
        Case CPT_IN, CPT_INPU
            Return Colore(80, 130, 230)
        Case CPT_OUT
            Return Colore(40, 170, 80)
        Case CPT_PWM
            Return Colore(240, 140, 30)
        Case CPT_ADC
            Return Colore(150, 200, 40)
        Case CPT_INT, CPT_PCINT
            Return Colore(235, 205, 0)
        Case CPT_UART, CPT_SUART
            Return Colore(160, 90, 210)
        Case CPT_SPI, CPT_SSPI
            Return Colore(30, 150, 220)
        Case CPT_I2C, CPT_SI2C
            Return Colore(0, 200, 190)
        Case CPT_OW
            Return Colore(160, 105, 60)
        Case CPT_GPIB
            Return Colore(225, 60, 165)
        Case CPT_DIGI
            Return Colore(110, 110, 200)
    End Select
    Return Colore(215, 215, 215)
End Function

Function CpColorePad(ByRef pad As String) As Long
    If CpUsi(pad) > 1 Then
        Return Colore(230, 30, 30)
    End If
    Dim b As Long = CpBloccoDi(pad)
    If b >= 0 Then
        Return CpColoreTipo(cpB(b).tipo)
    End If
    If CpIndicePin(pad) < 0 Then
        Return Colore(90, 90, 90)
    End If
    Return Colore(215, 215, 215)
End Function

Function CpNomeCorto(ByRef s As String, ByVal n As Long) As String
    If Len(s) <= n Then
        Return s
    End If
    Return Left(s, n - 1) & "."
End Function

Function CpEtichettaChip(ByRef pad As String, ByVal corta As Boolean) As String
    Dim t As String = pad
    Dim et As String = CpArdEtichetta(pad)
    If et <> "" Then
        t &= " " & et
    End If
    Dim b As Long = CpBloccoDi(pad)
    If b >= 0 Then
        t &= "  " & CpNomeCorto(cpB(b).nome, IIf(corta, 12, 22))
    End If
    Return t
End Function

Sub CpAggiungiHit(ByRef pad As String, ByVal x1 As Long, ByVal y1 As Long, ByVal x2 As Long, ByVal y2 As Long)
    ReDim Preserve cpHitPad(0 To cpHitN)
    ReDim Preserve cpHitRc(0 To cpHitN)
    cpHitPad(cpHitN) = pad
    cpHitRc(cpHitN).left = x1
    cpHitRc(cpHitN).top = y1
    cpHitRc(cpHitN).right = x2
    cpHitRc(cpHitN).bottom = y2
    cpHitN += 1
End Sub

Sub CpRettangolo(ByVal dc As HDC, ByVal x1 As Long, ByVal y1 As Long, ByVal x2 As Long, ByVal y2 As Long, ByVal riemp As Long, ByVal bordo As Long, ByVal spessore As Long)
    Dim pn As HPEN = CreatePen(PS_SOLID, spessore, bordo)
    Dim br As HBRUSH = CreateSolidBrush(riemp)
    Dim vp As HGDIOBJ = SelectObject(dc, pn)
    Dim vb As HGDIOBJ = SelectObject(dc, br)
    Rectangle(dc, x1, y1, x2, y2)
    SelectObject(dc, vp)
    SelectObject(dc, vb)
    DeleteObject(pn)
    DeleteObject(br)
End Sub

Sub CpTesto(ByVal dc As HDC, ByVal x As Long, ByVal y As Long, ByRef t As String, ByVal tinta As Long)
    SetTextColor(dc, tinta)
    TextOut(dc, x, y, StrPtr(t), Len(t))
End Sub

Function CpLarghezzaTesto(ByVal dc As HDC, ByRef t As String) As Long
    Dim sz As SIZE
    GetTextExtentPoint32(dc, StrPtr(t), Len(t), @sz)
    Return sz.cx
End Function

Sub CpDisegnaPinChip(ByVal dc As HDC, ByRef pad As String, ByVal x1 As Long, ByVal y1 As Long, ByVal x2 As Long, ByVal y2 As Long)
    Dim sel As Boolean = CBool(pad = cpPadSel)
    Dim delBlocco As Boolean = False
    If cpBloccoSel >= 0 AndAlso cpBloccoSel < cpBN Then
        delBlocco = CBool(CpRuoloDi(cpBloccoSel, pad) >= 0)
    End If
    Dim bordo As Long = IIf(sel, Colore(0, 0, 0), IIf(delBlocco, Colore(255, 255, 255), Colore(70, 70, 70)))
    CpRettangolo(dc, x1, y1, x2, y2, CpColorePad(pad), bordo, IIf(sel OrElse delBlocco, 2, 1))
    CpAggiungiHit(pad, x1 - 2, y1 - 2, x2 + 2, y2 + 2)
End Sub

Function CpNomeContenitore(ByVal i As Long) As String
    If i < 0 OrElse i >= cpContN Then
        Return ""
    End If
    Dim t As String = cpContNome(i)
    If Right(t, 1) = "*" Then
        Return Left(t, Len(t) - 1) & " - " & TX("cp.solo_gpio", "elenco dei GPIO, non la disposizione dei piedini")
    End If
    Return t
End Function

Sub CpDisegnaChip(ByVal dc As HDC, ByVal ax As Long, ByVal ay As Long, ByVal aw As Long, ByVal ah As Long)
    If cpCont < 0 OrElse cpCont >= cpContN Then
        Exit Sub
    End If
    Dim p() As String
    Dim n As Long = CpCampi(cpContPad(cpCont), ",", p())
    If n = 0 Then
        Exit Sub
    End If
    Dim nomeC As String = UCase(cpContNome(cpCont))
    Dim duale As Boolean = CBool(InStr(nomeC, "DIP") > 0 OrElse InStr(nomeC, "SOIC") > 0 OrElse InStr(nomeC, "SOP") > 0 OrElse Left(nomeC, 2) = "SO")
    If cpFam = "rp" OrElse cpFam = "teensy" Then
        duale = True
    End If
    SetBkMode(dc, TRANSPARENT)
    Dim stub As Long = 14
    If duale Then
        Dim m As Long = n \ 2
        Dim passo As Long = (ah - 60) \ m
        If passo > 34 Then
            passo = 34
        End If
        Dim bw As Long = 120
        Dim bh As Long = passo * m + 16
        Dim bx As Long = ax + (aw - bw) \ 2
        Dim by As Long = ay + (ah - bh) \ 2
        CpRettangolo(dc, bx, by, bx + bw, by + bh, Colore(45, 45, 45), Colore(20, 20, 20), 1)
        Dim tacca As HBRUSH = CreateSolidBrush(Colore(90, 90, 90))
        Dim vb As HGDIOBJ = SelectObject(dc, tacca)
        Ellipse(dc, bx + bw \ 2 - 10, by - 10, bx + bw \ 2 + 10, by + 10)
        SelectObject(dc, vb)
        DeleteObject(tacca)
        SelectObject(dc, cpFontPin)
        For i As Long = 0 To n - 1
            Dim y As Long
            Dim t As String = CpEtichettaChip(p(i), False)
            Dim num As String = CpN(i + 1)
            If i < m Then
                y = by + 8 + passo \ 2 + i * passo
                CpDisegnaPinChip(dc, p(i), bx - stub, y - 5, bx, y + 5)
                CpTesto(dc, bx - stub - 6 - CpLarghezzaTesto(dc, t), y - 8, t, Colore(0, 0, 0))
                CpTesto(dc, bx + 4, y - 8, num, Colore(200, 200, 200))
            Else
                y = by + 8 + passo \ 2 + (n - 1 - i) * passo
                CpDisegnaPinChip(dc, p(i), bx + bw, y - 5, bx + bw + stub, y + 5)
                CpTesto(dc, bx + bw + stub + 6, y - 8, t, Colore(0, 0, 0))
                CpTesto(dc, bx + bw - 4 - CpLarghezzaTesto(dc, num), y - 8, num, Colore(200, 200, 200))
            End If
        Next
        SelectObject(dc, cpFontGrassetto)
        Dim tn As String = cpNomeMcu
        Dim tc As String = CpNomeContenitore(cpCont)
        SetTextColor(dc, Colore(255, 255, 255))
        Dim rc As RECT
        rc.left = bx
        rc.right = bx + bw
        rc.top = by + bh \ 2 - 24
        rc.bottom = by + bh \ 2
        DrawText(dc, StrPtr(tn), Len(tn), @rc, DT_CENTER Or DT_SINGLELINE Or DT_VCENTER)
        rc.top = by + bh \ 2
        rc.bottom = by + bh \ 2 + 24
        DrawText(dc, StrPtr(tc), Len(tc), @rc, DT_CENTER Or DT_SINGLELINE Or DT_VCENTER)
        Exit Sub
    End If
    Dim m As Long = n \ 4
    Dim lato As Long = IIf(aw < ah, aw, ah)
    Dim spazio As Long = IIf(m > 16, 120, 150)
    Dim b As Long = lato - 2 * (spazio + stub)
    If b < 120 Then
        b = 120
    End If
    Dim passo As Double = b / m
    Dim bx As Long = ax + (aw - b) \ 2
    Dim by As Long = ay + (ah - b) \ 2
    CpRettangolo(dc, bx, by, bx + b, by + b, Colore(45, 45, 45), Colore(20, 20, 20), 1)
    Dim punto As HBRUSH = CreateSolidBrush(Colore(110, 110, 110))
    Dim vb2 As HGDIOBJ = SelectObject(dc, punto)
    Ellipse(dc, bx + 8, by + 8, bx + 20, by + 20)
    SelectObject(dc, vb2)
    DeleteObject(punto)
    Dim mezzo As Long = CLng(passo * 0.3)
    If mezzo < 3 Then
        mezzo = 3
    End If
    If mezzo > 6 Then
        mezzo = 6
    End If
    For i As Long = 0 To n - 1
        Dim lt As Long = i \ m
        Dim k As Long = i Mod m
        Dim t As String = CpEtichettaChip(p(i), True)
        Select Case lt
            Case 0
                Dim y As Long = by + CLng(passo / 2 + k * passo)
                CpDisegnaPinChip(dc, p(i), bx - stub, y - mezzo, bx, y + mezzo)
                SelectObject(dc, cpFontPin)
                CpTesto(dc, bx - stub - 4 - CpLarghezzaTesto(dc, t), y - 7, t, Colore(0, 0, 0))
            Case 1
                Dim x As Long = bx + CLng(passo / 2 + k * passo)
                CpDisegnaPinChip(dc, p(i), x - mezzo, by + b, x + mezzo, by + b + stub)
                SelectObject(dc, cpFontGiu)
                CpTesto(dc, x + 7, by + b + stub + 4, t, Colore(0, 0, 0))
            Case 2
                Dim y As Long = by + b - CLng(passo / 2 + k * passo)
                CpDisegnaPinChip(dc, p(i), bx + b, y - mezzo, bx + b + stub, y + mezzo)
                SelectObject(dc, cpFontPin)
                CpTesto(dc, bx + b + stub + 4, y - 7, t, Colore(0, 0, 0))
            Case Else
                Dim x As Long = bx + b - CLng(passo / 2 + k * passo)
                CpDisegnaPinChip(dc, p(i), x - mezzo, by - stub, x + mezzo, by)
                SelectObject(dc, cpFontSu)
                CpTesto(dc, x - 7, by - stub - 4, t, Colore(0, 0, 0))
        End Select
    Next
    SelectObject(dc, cpFontGrassetto)
    SetTextColor(dc, Colore(255, 255, 255))
    Dim tn As String = cpNomeMcu
    Dim tc As String = CpNomeContenitore(cpCont)
    Dim rc As RECT
    rc.left = bx
    rc.right = bx + b
    rc.top = by + b \ 2 - 24
    rc.bottom = by + b \ 2
    DrawText(dc, StrPtr(tn), Len(tn), @rc, DT_CENTER Or DT_SINGLELINE Or DT_VCENTER)
    rc.top = by + b \ 2
    rc.bottom = by + b \ 2 + 24
    DrawText(dc, StrPtr(tc), Len(tc), @rc, DT_CENTER Or DT_SINGLELINE Or DT_VCENTER)
End Sub

Sub CpDisegnaPiedinoScheda(ByVal dc As HDC, ByRef et As String, ByVal x As Long, ByVal y As Long, ByVal s As Long)
    Dim pad As String = CpPadEtichetta(et)
    If pad = "" Then
        CpRettangolo(dc, x, y, x + s, y + s, Colore(60, 60, 60), Colore(20, 20, 20), 1)
        Exit Sub
    End If
    Dim sel As Boolean = CBool(pad = cpPadSel)
    Dim delBlocco As Boolean = False
    If cpBloccoSel >= 0 AndAlso cpBloccoSel < cpBN Then
        delBlocco = CBool(CpRuoloDi(cpBloccoSel, pad) >= 0)
    End If
    CpRettangolo(dc, x, y, x + s, y + s, CpColorePad(pad), IIf(sel, Colore(255, 255, 0), IIf(delBlocco, Colore(255, 255, 255), Colore(20, 20, 20))), IIf(sel OrElse delBlocco, 3, 1))
    CpAggiungiHit(pad, x - 2, y - 2, x + s + 2, y + s + 2)
End Sub

Function CpEtichettaScheda(ByRef et As String) As String
    Dim pad As String = CpPadEtichetta(et)
    If pad = "" Then
        Return et
    End If
    Dim b As Long = CpBloccoDi(pad)
    If b >= 0 Then
        Return et & " " & CpNomeCorto(cpB(b).nome, 11)
    End If
    Return et
End Function

Sub CpDisegnaScheda(ByVal dc As HDC, ByVal ax As Long, ByVal ay As Long, ByVal aw As Long, ByVal ah As Long)
    If cpScheda < 0 OrElse cpScheda >= cpSchN Then
        Exit Sub
    End If
    Dim f() As String
    Dim nf As Long = CpCampi(cpSchFile(cpScheda), Chr(10), f())
    Dim conRighe As Boolean = False
    Dim conColonne As Boolean = False
    Dim maxR As Long = 0
    Dim maxC As Long = 0
    For i As Long = 0 To nf - 1
        Dim pz() As String
        Dim np As Long = CpCampi(f(i), "|", pz())
        Dim conta As Long = 0
        For g As Long = 1 To np - 1
            Dim e() As String
            conta += CpCampi(pz(g), ",", e())
        Next
        conta += np - 2
        Select Case pz(0)
            Case "alto", "basso"
                conRighe = True
                If conta > maxR Then
                    maxR = conta
                End If
            Case "destra2"
                conColonne = True
                If (conta + 1) \ 2 > maxC Then
                    maxC = (conta + 1) \ 2
                End If
            Case Else
                conColonne = True
                If conta > maxC Then
                    maxC = conta
                End If
        End Select
    Next
    Dim conDoppia As Boolean = CBool(InStr(cpSchFile(cpScheda), "destra2|") > 0)
    Dim bw As Long = IIf(conRighe, aw - 30, 330)
    If conDoppia Then
        bw = aw - 100
    End If
    Dim bh As Long = IIf(conColonne, ah - 40, 380)
    If conRighe AndAlso conColonne = False Then
        bh = 400
    End If
    Dim bx As Long = ax + (aw - bw) \ 2
    If conDoppia Then
        bx = ax + 10
    End If
    Dim by As Long = ay + (ah - bh) \ 2
    CpRettangolo(dc, bx, by, bx + bw, by + bh, Colore(0, 95, 125), Colore(0, 60, 80), 2)
    SetBkMode(dc, TRANSPARENT)
    SelectObject(dc, cpFontTitolo)
    Dim nome As String = cpSchNome(cpScheda)
    Dim rc As RECT
    rc.left = bx
    rc.right = bx + bw
    rc.top = by + bh \ 2 - 14
    rc.bottom = by + bh \ 2 + 14
    SetTextColor(dc, Colore(255, 255, 255))
    DrawText(dc, StrPtr(nome), Len(nome), @rc, DT_CENTER Or DT_SINGLELINE Or DT_VCENTER)
    Dim s As Long = 12
    Dim bianco As Long = Colore(255, 255, 255)
    For i As Long = 0 To nf - 1
        Dim pz() As String
        Dim np As Long = CpCampi(f(i), "|", pz())
        Dim tutte() As String
        Dim nt As Long = 0
        For g As Long = 1 To np - 1
            If g > 1 Then
                ReDim Preserve tutte(0 To nt)
                tutte(nt) = ""
                nt += 1
            End If
            Dim e() As String
            Dim ne As Long = CpCampi(pz(g), ",", e())
            For k As Long = 0 To ne - 1
                ReDim Preserve tutte(0 To nt)
                tutte(nt) = e(k)
                nt += 1
            Next
        Next
        Select Case pz(0)
            Case "alto", "basso"
                Dim largo As Long = bw - 40 - IIf(conDoppia, 60, 0)
                Dim passo As Double = largo / IIf(nt > 0, nt, 1)
                If passo > 20 Then
                    passo = 20
                End If
                Dim x0 As Long = bx + 20 + (largo - CLng(passo * nt)) \ 2
                For k As Long = 0 To nt - 1
                    If tutte(k) = "" Then
                        Continue For
                    End If
                    Dim x As Long = x0 + CLng(k * passo)
                    If pz(0) = "alto" Then
                        CpDisegnaPiedinoScheda(dc, tutte(k), x, by + 10, s)
                        SelectObject(dc, cpFontGiu)
                        CpTesto(dc, x + s \ 2 + 7, by + 10 + s + 4, CpEtichettaScheda(tutte(k)), bianco)
                    Else
                        CpDisegnaPiedinoScheda(dc, tutte(k), x, by + bh - 10 - s, s)
                        SelectObject(dc, cpFontSu)
                        CpTesto(dc, x + s \ 2 - 7, by + bh - 10 - s - 4, CpEtichettaScheda(tutte(k)), bianco)
                    End If
                Next
            Case "sinistra", "destra"
                Dim passo As Double = (bh - 40) / IIf(nt > 0, nt, 1)
                If passo > 24 Then
                    passo = 24
                End If
                Dim y0 As Long = by + (bh - CLng(passo * nt)) \ 2
                SelectObject(dc, cpFontPin)
                For k As Long = 0 To nt - 1
                    If tutte(k) = "" Then
                        Continue For
                    End If
                    Dim y As Long = y0 + CLng(k * passo)
                    Dim t As String = CpEtichettaScheda(tutte(k))
                    If pz(0) = "sinistra" Then
                        CpDisegnaPiedinoScheda(dc, tutte(k), bx + 12, y, s)
                        CpTesto(dc, bx + 12 + s + 6, y - 2, t, bianco)
                    Else
                        CpDisegnaPiedinoScheda(dc, tutte(k), bx + bw - 12 - s, y, s)
                        CpTesto(dc, bx + bw - 12 - s - 6 - CpLarghezzaTesto(dc, t), y - 2, t, bianco)
                    End If
                Next
            Case "destra2"
                Dim righe As Long = (nt + 1) \ 2
                Dim passo As Double = (bh - 60) / IIf(righe > 0, righe, 1)
                If passo > 20 Then
                    passo = 20
                End If
                Dim y0 As Long = by + (bh - CLng(passo * righe)) \ 2
                Dim xe As Long = bx + bw - 4 - s
                Dim xi As Long = xe - s - 6
                SelectObject(dc, cpFontPin)
                For k As Long = 0 To nt - 1
                    Dim y As Long = y0 + CLng((k \ 2) * passo)
                    Dim t As String = CpEtichettaScheda(tutte(k))
                    If k Mod 2 = 0 Then
                        CpDisegnaPiedinoScheda(dc, tutte(k), xi, y, s)
                        CpTesto(dc, xi - 6 - CpLarghezzaTesto(dc, t), y - 2, t, bianco)
                    Else
                        CpDisegnaPiedinoScheda(dc, tutte(k), xe, y, s)
                        CpTesto(dc, bx + bw + 6, y - 2, CpEtichettaScheda(tutte(k)), Colore(0, 0, 0))
                    End If
                Next
        End Select
    Next
End Sub

Sub CpDisegnaLegenda(ByVal dc As HDC, ByVal x As Long, ByVal y As Long)
    Dim tipi(0 To 11) As Long = {0, CPT_IN, CPT_OUT, CPT_PWM, CPT_ADC, CPT_INT, CPT_UART, CPT_SPI, CPT_I2C, CPT_OW, CPT_GPIB, CPT_DIGI}
    Dim nomi(0 To 11) As String
    nomi(0) = TX("cp.leg_libero", "libero")
    nomi(1) = TX("cp.leg_in", "ingresso")
    nomi(2) = TX("cp.leg_out", "uscita")
    nomi(3) = "PWM"
    nomi(4) = TX("cp.leg_adc", "analogico")
    nomi(5) = TX("cp.leg_int", "interrupt")
    nomi(6) = "UART"
    nomi(7) = "SPI"
    nomi(8) = "I2C"
    nomi(9) = "1-Wire"
    nomi(10) = "GPIB"
    nomi(11) = "Digimatic"
    SelectObject(dc, cpFontPin)
    SetBkMode(dc, TRANSPARENT)
    For k As Long = 0 To 11
        CpRettangolo(dc, x, y + 2, x + 12, y + 14, CpColoreTipo(tipi(k)), Colore(60, 60, 60), 1)
        CpTesto(dc, x + 16, y, nomi(k), Colore(0, 0, 0))
        x += 16 + CpLarghezzaTesto(dc, nomi(k)) + 14
    Next
    CpRettangolo(dc, x, y + 2, x + 12, y + 14, Colore(230, 30, 30), Colore(60, 60, 60), 1)
    Dim tc As String = TX("cp.leg_conflitto", "conflitto")
    CpTesto(dc, x + 16, y, tc, Colore(0, 0, 0))
End Sub

Function WndProcCpDis(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_PAINT
            Dim ps As PAINTSTRUCT
            Dim dcF As HDC = BeginPaint(hWin, @ps)
            Dim rc As RECT
            GetClientRect(hWin, @rc)
            Dim dc As HDC = CreateCompatibleDC(dcF)
            Dim bm As HBITMAP = CreateCompatibleBitmap(dcF, rc.right, rc.bottom)
            Dim vb As HGDIOBJ = SelectObject(dc, bm)
            Dim fondo As HBRUSH = CreateSolidBrush(Colore(250, 250, 247))
            FillRect(dc, @rc, fondo)
            DeleteObject(fondo)
            cpHitN = 0
            Erase cpHitPad, cpHitRc
            Dim hDis As Long = rc.bottom - 26
            If cpScheda >= 0 Then
                CpDisegnaChip(dc, 0, 0, 560, hDis)
                CpDisegnaScheda(dc, 570, 0, rc.right - 570, hDis)
            Else
                CpDisegnaChip(dc, 0, 0, rc.right, hDis)
            End If
            CpDisegnaLegenda(dc, 10, rc.bottom - 20)
            BitBlt(dcF, 0, 0, rc.right, rc.bottom, dc, 0, 0, SRCCOPY)
            SelectObject(dc, vb)
            DeleteObject(bm)
            DeleteDC(dc)
            EndPaint(hWin, @ps)
            Return 0
        Case WM_ERASEBKGND
            Return 1
        Case WM_LBUTTONDOWN
            Dim x As Long = CShort(LoWord(lParam))
            Dim y As Long = CShort(HiWord(lParam))
            For i As Long = cpHitN - 1 To 0 Step -1
                If x >= cpHitRc(i).left AndAlso x <= cpHitRc(i).right AndAlso y >= cpHitRc(i).top AndAlso y <= cpHitRc(i).bottom Then
                    cpPadSel = cpHitPad(i)
                    Dim b As Long = CpBloccoDi(cpPadSel)
                    If b >= 0 Then
                        cpBloccoSel = b
                    End If
                    CpAggiornaTutto()
                    Exit For
                End If
            Next
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Function WndProcCpLista(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_PAINT
            Dim ps As PAINTSTRUCT
            Dim dcF As HDC = BeginPaint(hWin, @ps)
            Dim rc As RECT
            GetClientRect(hWin, @rc)
            Dim dc As HDC = CreateCompatibleDC(dcF)
            Dim bm As HBITMAP = CreateCompatibleBitmap(dcF, rc.right, rc.bottom)
            Dim vb As HGDIOBJ = SelectObject(dc, bm)
            Dim fondo As HBRUSH = CreateSolidBrush(Colore(255, 255, 255))
            FillRect(dc, @rc, fondo)
            DeleteObject(fondo)
            SelectObject(dc, hFontUI)
            SetBkMode(dc, TRANSPARENT)
            Dim alt As Long = 17
            If GetDlgCtrlID(hWin) = IDC_CP_AVVISI Then
                Dim massimo As Long = (rc.bottom - 6) \ alt
                For i As Long = 0 To cpLAvvN - 1
                    If i = massimo - 1 AndAlso cpLAvvN > massimo Then
                        Dim t As String = TX("cp.altri", "... e altri avvisi:") & " " & CpN(cpLAvvN - i)
                        CpTesto(dc, 6, 3 + i * alt, t, Colore(0, 0, 0))
                        Exit For
                    End If
                    CpTesto(dc, 6, 3 + i * alt, cpLAvvTesto(i), cpLAvvColore(i))
                Next
            Else
                Dim righe As Long = (rc.bottom - 6) \ alt
                Dim colonne As Long = 1
                If cpLRuoN > righe Then
                    colonne = (cpLRuoN + righe - 1) \ righe
                End If
                Dim wc As Long = rc.right \ colonne
                For i As Long = 0 To cpLRuoN - 1
                    Dim c As Long = i \ righe
                    Dim r As Long = i Mod righe
                    CpTesto(dc, 6 + c * wc, 3 + r * alt, cpLRuoTesto(i), cpLRuoColore(i))
                Next
            End If
            BitBlt(dcF, 0, 0, rc.right, rc.bottom, dc, 0, 0, SRCCOPY)
            SelectObject(dc, vb)
            DeleteObject(bm)
            DeleteDC(dc)
            EndPaint(hWin, @ps)
            Return 0
        Case WM_ERASEBKGND
            Return 1
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Function CpOpzione(ByVal t As Long, ByVal k As Long, ByRef etichetta As String, ByRef elenco As String, ByRef modificabile As Boolean) As Boolean
    modificabile = False
    Dim no As String = TX("cp.o_no", "No")
    Dim si As String = TX("cp.o_si", "Sì")
    Dim baud As String = "1200|2400|4800|9600|19200|38400|57600|115200"
    Dim modi As String = TX("cp.o_modo0", "Modo 0 (CPOL 0, CPHA 0)") & "|" & TX("cp.o_modo1", "Modo 1 (CPOL 0, CPHA 1)") & "|" & _
                         TX("cp.o_modo2", "Modo 2 (CPOL 1, CPHA 0)") & "|" & TX("cp.o_modo3", "Modo 3 (CPOL 1, CPHA 1)")
    Dim ordine As String = TX("cp.o_msb", "Prima il bit più significativo (MSB)") & "|" & TX("cp.o_lsb", "Prima il bit meno significativo (LSB)")
    Dim uso As String = TX("cp.o_uso0", "Trasmissione e ricezione") & "|" & TX("cp.o_uso1", "Solo trasmissione") & "|" & TX("cp.o_uso2", "Solo ricezione")
    Select Case t
        Case CPT_OUT
            If k = 0 Then
                etichetta = TX("cp.o_livello", "Livello all'avvio:")
                elenco = TX("cp.o_basso", "Basso") & "|" & TX("cp.o_alto", "Alto")
                Return True
            End If
        Case CPT_PWM
            If k = 0 Then
                etichetta = IIf(cpArduino, TX("cp.o_freq_ard", "Frequenza (Hz, vuoto = Arduino):"), TX("cp.o_freq", "Frequenza (Hz):"))
                elenco = "100|490|1000|4000|20000"
                modificabile = True
                Return True
            ElseIf k = 1 Then
                etichetta = TX("cp.o_duty", "Duty all'avvio (%):")
                elenco = "0|25|50|75|100"
                modificabile = True
                Return True
            End If
        Case CPT_ADC
            If k = 0 AndAlso cpFam = "" Then
                etichetta = TX("cp.o_rif", "Riferimento:")
                elenco = TX("cp.o_rif0", "Alimentazione (AVCC)") & "|" & TX("cp.o_rif1", "Interno (1,1 V o 2,56 V secondo il micro)") & "|" & TX("cp.o_rif2", "Esterno sul pin AREF")
                Return True
            End If
        Case CPT_INT
            If k = 0 Then
                etichetta = TX("cp.o_fronte", "Scatta con:")
                elenco = TX("cp.o_f0", "Livello basso") & "|" & TX("cp.o_f1", "Ogni cambio") & "|" & TX("cp.o_f2", "Fronte di discesa") & "|" & TX("cp.o_f3", "Fronte di salita")
                Return True
            ElseIf k = 1 Then
                etichetta = TX("cp.o_pullup", "Pull-up interno:")
                elenco = no & "|" & si
                Return True
            End If
        Case CPT_PCINT
            If k = 1 Then
                etichetta = TX("cp.o_pullup", "Pull-up interno:")
                elenco = no & "|" & si
                Return True
            End If
        Case CPT_UART
            If k = 1 Then
                etichetta = TX("cp.o_baud", "Baud rate:")
                elenco = baud
                modificabile = True
                Return True
            ElseIf k = 2 Then
                etichetta = TX("cp.o_uso", "Uso:")
                elenco = uso
                Return True
            End If
        Case CPT_SUART
            If k = 0 Then
                etichetta = TX("cp.o_baud", "Baud rate:")
                elenco = baud
                modificabile = True
                Return True
            ElseIf k = 1 Then
                etichetta = TX("cp.o_uso", "Uso:")
                elenco = uso
                Return True
            End If
        Case CPT_SPI
            If k = 0 AndAlso cpFam <> "" Then
                etichetta = TX("cp.o_clock_hz", "Clock SPI (Hz):")
                elenco = "125000|500000|1000000|4000000|8000000|10000000|16000000|20000000"
                modificabile = True
                Return True
            End If
            If k = 0 Then
                etichetta = TX("cp.o_clock", "Clock SPI:")
                Dim d(0 To 6) As Long = {2, 4, 8, 16, 32, 64, 128}
                elenco = ""
                For j As Long = 0 To 6
                    Dim hz As LongInt = cpFcpu \ d(j)
                    Dim tz As String
                    If hz >= 1000000 Then
                        tz = CpN(hz \ 1000) & " kHz"
                    Else
                        tz = CpN(hz \ 1000) & " kHz"
                    End If
                    elenco &= IIf(j > 0, "|", "") & "F_CPU/" & CpN(d(j)) & " = " & tz
                Next
                Return True
            ElseIf k = 1 Then
                etichetta = TX("cp.o_modo", "Modo:")
                elenco = modi
                Return True
            ElseIf k = 2 Then
                etichetta = TX("cp.o_ordine", "Ordine dei bit:")
                elenco = ordine
                Return True
            End If
        Case CPT_SSPI
            If k = 0 Then
                etichetta = TX("cp.o_modo", "Modo:")
                elenco = modi
                Return True
            ElseIf k = 1 Then
                etichetta = TX("cp.o_ordine", "Ordine dei bit:")
                elenco = ordine
                Return True
            ElseIf k = 2 Then
                etichetta = TX("cp.o_linee", "Linee:")
                elenco = TX("cp.o_linee0", "MOSI, MISO e SCK") & "|" & TX("cp.o_linee1", "Solo MOSI e SCK (solo scrittura)")
                Return True
            End If
        Case CPT_I2C
            If k = 0 Then
                etichetta = TX("cp.o_freq_i2c", "Frequenza del bus:")
                elenco = "100 kHz|400 kHz"
                Return True
            End If
        Case CPT_SI2C
            If k = 0 Then
                etichetta = TX("cp.o_freq_i2c", "Frequenza del bus:")
                elenco = TX("cp.o_circa100", "Circa 100 kHz") & "|" & TX("cp.o_circa400", "Circa 400 kHz")
                Return True
            ElseIf k = 1 Then
                etichetta = TX("cp.o_pullup2", "Pull-up interni:")
                elenco = TX("cp.o_pu_no", "No (resistenze esterne)") & "|" & TX("cp.o_pu_si", "Sì (deboli, solo per prove)")
                Return True
            End If
        Case CPT_OW
            If k = 0 Then
                etichetta = TX("cp.o_pullup", "Pull-up interno:")
                elenco = TX("cp.o_pu_no", "No (resistenze esterne)") & "|" & TX("cp.o_pu_si", "Sì (deboli, solo per prove)")
                Return True
            End If
        Case CPT_GPIB
            Select Case k
                Case 0
                    etichetta = TX("cp.o_gmodo", "Modo di funzionamento:")
                    elenco = TX("cp.o_g0", "Controller") & "|" & TX("cp.o_g1", "Dispositivo (ascolta e risponde)") & "|" & TX("cp.o_g2", "Solo ascolto (strumento in talk-only)")
                Case 1
                    etichetta = TX("cp.o_gcoll", "Collegamento:")
                    elenco = TX("cp.o_c0", "Diretto ai pin del micro") & "|" & TX("cp.o_c1", "SN75160B + SN75161B") & "|" & _
                             TX("cp.o_c2", "Driver open-collector invertenti (7406)") & "|" & TX("cp.o_c3", "Driver open-collector non invertenti (7407)")
                Case 2
                    etichetta = TX("cp.o_gind", "Indirizzo GPIB del micro:")
                    elenco = "0|1|2|3|4|5|6|7|8|9|10"
                    modificabile = True
                Case 3
                    etichetta = TX("cp.o_gterm", "Fine dei messaggi inviati:")
                    elenco = TX("cp.o_t0", "Solo EOI") & "|" & TX("cp.o_t1", "LF con EOI") & "|" & TX("cp.o_t2", "CR LF con EOI") & "|" & TX("cp.o_t3", "Solo LF")
            End Select
            Return True
        Case CPT_DIGI
            If k = 0 Then
                etichetta = TX("cp.o_req", "Pilotaggio di REQ:")
                elenco = TX("cp.o_req0", "Transistor NPN (pin del micro attivo alto)") & "|" & TX("cp.o_req1", "Diretto (open-drain)")
                Return True
            ElseIf k = 1 Then
                etichetta = TX("cp.o_clkdata", "CLK e DATA:")
                elenco = TX("cp.o_cd0", "Diretti con pull-up") & "|" & TX("cp.o_cd1", "Tramite transistor (invertiti)")
                Return True
            End If
    End Select
    Return False
End Function

Function CpTestoApi(ByVal b As Long) As String
    Dim n As String = cpB(b).nome
    Dim t As String
    Select Case cpB(b).tipo
        Case CPT_IN, CPT_INPU
            t = n & "_leggi()"
        Case CPT_OUT
            t = n & "_alto(), " & n & "_basso(), " & n & "_scrivi(valore), " & n & "_inverti()"
        Case CPT_PWM
            t = n & "_imposta(valore), " & TX("cp.a_pwm", "con valore da 0 a") & " " & n & "_MASSIMO"
            If CpPwmArduino(b) = False AndAlso cpFam = "" Then
                Dim cs As Long
                Dim top As Long
                Dim reale As Double
                CpCalcolaPwm(CpTimerPwm(cpB(b).opz(3)), CpFrequenzaPwm(b), cs, top, reale)
                t &= NL() & TX("cp.a_pwm_reale", "Frequenza ottenuta:") & " " & CpN(CLng(reale)) & " Hz, " & n & "_MASSIMO = " & CpN(top)
            End If
        Case CPT_ADC
            If cpFam <> "" Then
                t = n & "_leggi() " & TX("cp.a_adc2", "restituisce un valore da 0 a") & " " & CpN(CpAdcMassimo())
            Else
                t = n & "_leggi() " & TX("cp.a_adc", "restituisce un valore da 0 a 1023")
            End If
        Case CPT_INT, CPT_PCINT
            t = TX("cp.a_int", "Il tuo codice deve contenere la funzione") & " void " & n & "_interrupt(void): " & TX("cp.a_int2", "Ratio la aggiunge vuota se manca.") & NL() & n & "_leggi()"
        Case CPT_UART
            t = n & "_invia(testo), " & n & "_invia_byte(c), " & n & "_disponibile(), " & n & "_ricevi_byte()"
            Dim ub As Long
            Dim u2 As Boolean
            Dim e As Double = CpBaudUart(Val(cpB(b).opz(1)), ub, u2)
            If Val(cpB(b).opz(1)) > 0 AndAlso cpFam = "" Then
                t &= NL() & TX("cp.a_errore_baud", "Errore sul baud rate:") & " " & CpFormato1(e * 100) & "%"
            End If
        Case CPT_SPI, CPT_SSPI
            t = n & "_inizio(), " & n & "_trasferisci(valore), " & n & "_fine(). " & TX("cp.a_spi", "Il pin di chip select lo gestisci tu con un'uscita.")
        Case CPT_I2C, CPT_SI2C
            t = n & "_scrivi(indirizzo, dati, quanti), " & n & "_leggi(indirizzo, dati, quanti)" & NL() & _
                TX("cp.a_i2c", "Esito: 0 riuscito, 1 nessuna risposta, 2 dato rifiutato, 3 bus bloccato")
        Case CPT_SUART
            t = n & "_invia(testo), " & n & "_invia_byte(c), " & n & "_ricevi_byte(attesa_ms) " & TX("cp.a_suart", "(-1 se il tempo scade)")
        Case CPT_OW
            t = n & "_reset(), " & n & "_scrivi_byte(c), " & n & "_leggi_byte(), " & n & "_crc8(dati, quanti)"
        Case CPT_GPIB
            Select Case Val(cpB(b).opz(0))
                Case 0
                    t = n & "_invia(indirizzo, testo), " & n & "_ricevi(indirizzo, buffer, massimo), " & n & "_clear(indirizzo), " & n & "_locale(indirizzo), " & _
                        n & "_trigger(indirizzo), " & n & "_serial_poll(indirizzo), " & n & "_srq_attivo()"
                Case 1
                    t = n & "_servizio(buffer, massimo) " & TX("cp.a_gdev", "va chiamata nel ciclo principale e restituisce la lunghezza del messaggio ricevuto;") & " " & _
                        n & "_risposta(testo), " & n & "_srq(stato)"
                Case Else
                    t = n & "_leggi_riga(buffer, massimo) " & TX("cp.a_glo", "restituisce la lunghezza della lettura, -1 se non arriva niente")
            End Select
        Case CPT_DIGI
            t = n & "_leggi(&valore, &decimali, &pollici) " & TX("cp.a_digi", "restituisce 0 se la lettura è riuscita, -1 se lo strumento non risponde, -2 se i dati non sono validi")
    End Select
    Return TX("cp.a_funzioni", "Funzioni generate:") & " " & t
End Function

Sub CpRiempiCombo(ByVal h As HWND, ByRef elenco As String, ByVal scelta As Long)
    SendMessage(h, CB_RESETCONTENT, 0, 0)
    Dim v() As String
    Dim n As Long = CpCampi(elenco, "|", v())
    For k As Long = 0 To n - 1
        SendMessage(h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(v(k))))
    Next
    SendMessage(h, CB_SETMINVISIBLE, IIf(n > 0, n, 1), 0)
    If scelta >= 0 AndAlso scelta < n Then
        SendMessage(h, CB_SETCURSEL, scelta, 0)
    End If
End Sub

Function CpTestoCombo(ByVal h As HWND) As String
    Dim n As Long = GetWindowTextLength(h)
    Dim s As String = Space(n + 1)
    GetWindowText(h, StrPtr(s), n + 1)
    Return Trim(Left(s, n))
End Function

Function CpTestoVoce(ByVal h As HWND, ByVal i As Long) As String
    Dim n As Long = SendMessage(h, CB_GETLBTEXTLEN, i, 0)
    If n <= 0 Then
        Return ""
    End If
    Dim s As String = Space(n + 1)
    SendMessage(h, CB_GETLBTEXT, i, Cast(LPARAM, StrPtr(s)))
    Return Left(s, n)
End Function

Function CpNomeMicroVisibile(ByRef id As String) As String
    If Left(id, 6) = "atmega" Then
        Return "ATmega" & UCase(Mid(id, 7))
    End If
    If Left(id, 6) = "attiny" Then
        Return "ATtiny" & UCase(Mid(id, 7))
    End If
    Return UCase(id)
End Function

Sub CpRiempiMicro()
    cpMicroN = 0
    Erase cpMicroElenco
    If cpFam <> "" Then
        Dim hm As HWND = GetDlgItem(cpHwnd, IDC_CP_MICRO)
        SendMessage(hm, CB_RESETCONTENT, 0, 0)
        Dim selA As Long = -1
        For i As Long = 0 To cpElencoN - 1
            ReDim Preserve cpMicroElenco(0 To cpMicroN)
            cpMicroElenco(cpMicroN) = cpElencoId(i)
            cpMicroN += 1
            SendMessage(hm, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(cpElencoNome(i))))
            If UCase(cpElencoId(i)) = UCase(cpMcuRichiesto) Then
                selA = i
            End If
        Next
        SendMessage(hm, CB_SETMINVISIBLE, 30, 0)
        SendMessage(hm, CB_SETCURSEL, selA, 0)
        Exit Sub
    End If
    Dim fd As WIN32_FIND_DATA
    Dim schema As String = cpCartella & "\*.txt"
    Dim h As HANDLE = FindFirstFile(StrPtr(schema), @fd)
    If h <> INVALID_HANDLE_VALUE Then
        Do
            Dim nome As String = LCase(fd.cFileName)
            nome = Left(nome, Len(nome) - 4)
            If nome <> "schede" AndAlso nome <> "modelli" Then
                ReDim Preserve cpMicroElenco(0 To cpMicroN)
                cpMicroElenco(cpMicroN) = nome
                cpMicroN += 1
            End If
        Loop While FindNextFile(h, @fd) <> 0
        FindClose(h)
    End If
    For i As Long = 1 To cpMicroN - 1
        Dim t As String = cpMicroElenco(i)
        Dim j As Long = i - 1
        Do While j >= 0 AndAlso ChiaveOrdineAvr(cpMicroElenco(j)) > ChiaveOrdineAvr(t)
            cpMicroElenco(j + 1) = cpMicroElenco(j)
            j -= 1
        Loop
        cpMicroElenco(j + 1) = t
    Next
    Dim hc As HWND = GetDlgItem(cpHwnd, IDC_CP_MICRO)
    SendMessage(hc, CB_RESETCONTENT, 0, 0)
    Dim sel As Long = -1
    For i As Long = 0 To cpMicroN - 1
        Dim t As String = CpNomeMicroVisibile(cpMicroElenco(i))
        SendMessage(hc, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(t)))
        If cpMicroElenco(i) = cpMcuRichiesto Then
            sel = i
        End If
    Next
    SendMessage(hc, CB_SETMINVISIBLE, 30, 0)
    SendMessage(hc, CB_SETCURSEL, sel, 0)
End Sub

Sub CpRiempiContenitori()
    Dim hc As HWND = GetDlgItem(cpHwnd, IDC_CP_CONT)
    SendMessage(hc, CB_RESETCONTENT, 0, 0)
    For i As Long = 0 To cpContN - 1
        Dim t As String = CpNomeContenitore(i)
        SendMessage(hc, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(t)))
    Next
    SendMessage(hc, CB_SETMINVISIBLE, IIf(cpContN > 0, cpContN, 1), 0)
    SendMessage(hc, CB_SETCURSEL, cpCont, 0)
End Sub

Function CpSchedaCompatibile(ByVal i As Long) As Boolean
    If cpFam <> "" Then
        Return False
    End If
    Select Case cpSchVar(i)
        Case "standard"
            Return CBool(cpMcu = "atmega328p" OrElse cpMcu = "atmega168" OrElse cpMcu = "atmega88p" OrElse cpMcu = "atmega48p" OrElse cpMcu = "atmega8")
        Case "mega"
            Return CBool(cpMcu = "atmega2560" OrElse cpMcu = "atmega1280")
        Case "leonardo"
            Return CBool(cpMcu = "atmega32u4")
    End Select
    Return False
End Function

Sub CpRiempiSchede()
    Dim hc As HWND = GetDlgItem(cpHwnd, IDC_CP_SCHEDA)
    SendMessage(hc, CB_RESETCONTENT, 0, 0)
    Dim t As String = TX("cp.nessuna_scheda", "Nessuna: solo il chip")
    SendMessage(hc, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(t)))
    cpSchedeN = 0
    Erase cpSchedeElenco
    Dim sel As Long = 0
    For i As Long = 0 To cpSchN - 1
        If CpSchedaCompatibile(i) Then
            ReDim Preserve cpSchedeElenco(0 To cpSchedeN)
            cpSchedeElenco(cpSchedeN) = i
            cpSchedeN += 1
            SendMessage(hc, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(cpSchNome(i))))
            If i = cpScheda Then
                sel = cpSchedeN
            End If
        End If
    Next
    If sel = 0 Then
        cpScheda = -1
    End If
    SendMessage(hc, CB_SETMINVISIBLE, cpSchedeN + 1, 0)
    SendMessage(hc, CB_SETCURSEL, sel, 0)
End Sub

Sub CpScegliContenitore(ByRef nome As String)
    cpCont = 0
    For i As Long = 0 To cpContN - 1
        If UCase(cpContNome(i)) = UCase(nome) Then
            cpCont = i
            Exit Sub
        End If
    Next
    For i As Long = 0 To cpContN - 1
        If InStr(UCase(cpContNome(i)), "DIP") > 0 OrElse InStr(UCase(cpContNome(i)), "SOIC") > 0 Then
            cpCont = i
            Exit Sub
        End If
    Next
    For i As Long = 0 To cpContN - 1
        If InStr(UCase(cpContNome(i)), "TQFP") > 0 Then
            cpCont = i
            Exit Sub
        End If
    Next
End Sub

Function CpPosizionePin(ByRef pad As String) As Long
    If cpCont < 0 OrElse cpCont >= cpContN Then
        Return 0
    End If
    If Right(cpContNome(cpCont), 1) = "*" Then
        Return 0
    End If
    Dim p() As String
    Dim n As Long = CpCampi(cpContPad(cpCont), ",", p())
    For i As Long = 0 To n - 1
        If p(i) = pad Then
            Return i + 1
        End If
    Next
    Return 0
End Function

Sub CpAggiornaAvvisi()
    CpVerifica()
    cpLAvvN = 0
    Erase cpLAvvTesto, cpLAvvColore
    For liv As Long = 2 To 0 Step -1
        For i As Long = 0 To cpAvvN - 1
            If cpAvvLiv(i) <> liv Then
                Continue For
            End If
            ReDim Preserve cpLAvvTesto(0 To cpLAvvN)
            ReDim Preserve cpLAvvColore(0 To cpLAvvN)
            Select Case liv
                Case 2
                    cpLAvvTesto(cpLAvvN) = TX("cp.errore", "Errore:") & " " & cpAvvTesto(i)
                    cpLAvvColore(cpLAvvN) = Colore(200, 0, 0)
                Case 1
                    cpLAvvTesto(cpLAvvN) = TX("cp.attenzione", "Attenzione:") & " " & cpAvvTesto(i)
                    cpLAvvColore(cpLAvvN) = Colore(190, 100, 0)
                Case Else
                    cpLAvvTesto(cpLAvvN) = TX("cp.nota", "Nota:") & " " & cpAvvTesto(i)
                    cpLAvvColore(cpLAvvN) = Colore(60, 60, 60)
            End Select
            cpLAvvN += 1
        Next
    Next
    If cpLAvvN = 0 Then
        ReDim cpLAvvTesto(0 To 0)
        ReDim cpLAvvColore(0 To 0)
        cpLAvvTesto(0) = TX("cp.tutto_ok", "Nessun conflitto: il codice si può generare.")
        cpLAvvColore(0) = Colore(0, 130, 0)
        cpLAvvN = 1
    End If
    InvalidateRect(GetDlgItem(cpHwnd, IDC_CP_AVVISI), NULL, FALSE)
End Sub

Sub CpAggiornaPin()
    Dim hInfo As HWND = GetDlgItem(cpHwnd, IDC_CP_PININFO)
    Dim hf As HWND = GetDlgItem(cpHwnd, IDC_CP_FUNZ)
    If cpPadSel = "" Then
        Dim t As String = TX("cp.clic_pin", "Fai clic su un pin del chip o della scheda.")
        SetWindowText(hInfo, StrPtr(t))
        SendMessage(hf, CB_RESETCONTENT, 0, 0)
        EnableWindow(hf, FALSE)
        Exit Sub
    End If
    Dim t As String = cpPadSel
    Dim posP As Long = CpPosizionePin(cpPadSel)
    If posP > 0 Then
        t &= "   " & TX("cp.piedino", "piedino") & " " & CpN(posP)
    End If
    Dim et As String = CpArdEtichetta(cpPadSel)
    If et <> "" Then
        t &= "   Arduino " & et
    End If
    Dim f As String = CpFunzioni(cpPadSel)
    t &= NL() & TX("cp.funzioni_pin", "Funzioni del pin:") & " " & IIf(f <> "", CpSostituisci(f, ",", ", "), TX("cp.nessuna", "nessuna"))
    SetWindowText(hInfo, StrPtr(t))
    Dim testi() As String
    cpFunzN = CpScelte(cpPadSel, cpFunzCod(), testi())
    SendMessage(hf, CB_RESETCONTENT, 0, 0)
    Dim attuale As String = CpCodiceAttuale(cpPadSel)
    Dim sel As Long = 0
    For i As Long = 0 To cpFunzN - 1
        SendMessage(hf, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(testi(i))))
        If cpFunzCod(i) = attuale Then
            sel = i
        End If
    Next
    SendMessage(hf, CB_SETMINVISIBLE, IIf(cpFunzN > 0, cpFunzN, 1), 0)
    SendMessage(hf, CB_SETCURSEL, sel, 0)
    EnableWindow(hf, IIf(CpIndicePin(cpPadSel) >= 0, TRUE, FALSE))
End Sub

Function CpDescriviBlocco(ByVal b As Long) As String
    Dim t As String = cpB(b).nome & "  -  " & CpNomeTipo(cpB(b).tipo)
    Dim pads As String
    Dim conta As Long = 0
    For r As Long = 0 To CpNumRuoli(cpB(b).tipo) - 1
        If cpB(b).pad(r) <> "" Then
            conta += 1
            If conta <= 3 Then
                pads &= IIf(pads <> "", ", ", "") & cpB(b).pad(r)
            End If
        End If
    Next
    If conta > 3 Then
        pads &= ", ..."
    End If
    If pads <> "" Then
        t &= "  (" & pads & ")"
    End If
    Return t
End Function

Sub CpAggiornaElemento()
    Dim he As HWND = GetDlgItem(cpHwnd, IDC_CP_ELEM)
    SendMessage(he, CB_RESETCONTENT, 0, 0)
    For i As Long = 0 To cpBN - 1
        Dim t As String = CpDescriviBlocco(i)
        SendMessage(he, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(t)))
    Next
    SendMessage(he, CB_SETMINVISIBLE, IIf(cpBN > 0, IIf(cpBN > 30, 30, cpBN), 1), 0)
    If cpBloccoSel >= cpBN Then
        cpBloccoSel = cpBN - 1
    End If
    SendMessage(he, CB_SETCURSEL, cpBloccoSel, 0)
    Dim attivo As Boolean = CBool(cpBloccoSel >= 0)
    Dim hn As HWND = GetDlgItem(cpHwnd, IDC_CP_NOME)
    Dim abil As Long = IIf(attivo, TRUE, FALSE)
    EnableWindow(hn, abil)
    EnableWindow(GetDlgItem(cpHwnd, IDC_CP_AUTO), abil)
    EnableWindow(GetDlgItem(cpHwnd, IDC_CP_ELIMINA), abil)
    cpLRuoN = 0
    Erase cpLRuoTesto, cpLRuoColore
    If attivo = False Then
        Dim vuoto As String = ""
        SetWindowText(hn, StrPtr(vuoto))
        SetWindowText(GetDlgItem(cpHwnd, IDC_CP_TIPO), StrPtr(vuoto))
        SetWindowText(GetDlgItem(cpHwnd, IDC_CP_NOTA), StrPtr(vuoto))
        For k As Long = 0 To CP_OPZ - 1
            ShowWindow(GetDlgItem(cpHwnd, IDC_CP_OPZ_ET0 + k), SW_HIDE)
            ShowWindow(GetDlgItem(cpHwnd, IDC_CP_OPZ_L0 + k), SW_HIDE)
            ShowWindow(GetDlgItem(cpHwnd, IDC_CP_OPZ_E0 + k), SW_HIDE)
        Next
        InvalidateRect(GetDlgItem(cpHwnd, IDC_CP_RUOLI), NULL, FALSE)
        Exit Sub
    End If
    Dim b As Long = cpBloccoSel
    If CpTestoCombo(hn) <> cpB(b).nome Then
        SetWindowText(hn, StrPtr(cpB(b).nome))
    End If
    Dim tt As String = CpNomeTipo(cpB(b).tipo)
    If cpB(b).tipo = CPT_UART Then
        tt &= " " & CpN(Val(cpB(b).opz(0)))
    End If
    SetWindowText(GetDlgItem(cpHwnd, IDC_CP_TIPO), StrPtr(tt))
    For k As Long = 0 To CP_OPZ - 1
        Dim et As String
        Dim el As String
        Dim md As Boolean
        Dim hEt As HWND = GetDlgItem(cpHwnd, IDC_CP_OPZ_ET0 + k)
        Dim hL As HWND = GetDlgItem(cpHwnd, IDC_CP_OPZ_L0 + k)
        Dim hE As HWND = GetDlgItem(cpHwnd, IDC_CP_OPZ_E0 + k)
        If CpOpzione(cpB(b).tipo, k, et, el, md) Then
            SetWindowText(hEt, StrPtr(et))
            ShowWindow(hEt, SW_SHOW)
            If md Then
                CpRiempiCombo(hE, el, -1)
                SetWindowText(hE, StrPtr(cpB(b).opz(k)))
                ShowWindow(hE, SW_SHOW)
                ShowWindow(hL, SW_HIDE)
            Else
                CpRiempiCombo(hL, el, Val(cpB(b).opz(k)))
                ShowWindow(hL, SW_SHOW)
                ShowWindow(hE, SW_HIDE)
            End If
        Else
            ShowWindow(hEt, SW_HIDE)
            ShowWindow(hL, SW_HIDE)
            ShowWindow(hE, SW_HIDE)
        End If
    Next
    For r As Long = 0 To CpNumRuoli(cpB(b).tipo) - 1
        Dim pad As String = cpB(b).pad(r)
        If pad = "" AndAlso CpRichiesto(b, r) = False Then
            Continue For
        End If
        ReDim Preserve cpLRuoTesto(0 To cpLRuoN)
        ReDim Preserve cpLRuoColore(0 To cpLRuoN)
        If pad = "" Then
            cpLRuoTesto(cpLRuoN) = CpNomeRuolo(cpB(b).tipo, r) & ":  " & TX("cp.manca", "manca")
            cpLRuoColore(cpLRuoN) = Colore(200, 0, 0)
        Else
            cpLRuoTesto(cpLRuoN) = CpNomeRuolo(cpB(b).tipo, r) & ":  " & CpEtPad(pad)
            cpLRuoColore(cpLRuoN) = IIf(CpUsi(pad) > 1, Colore(200, 0, 0), Colore(0, 0, 0))
        End If
        cpLRuoN += 1
    Next
    InvalidateRect(GetDlgItem(cpHwnd, IDC_CP_RUOLI), NULL, FALSE)
    Dim nota As String = CpTestoApi(b)
    SetWindowText(GetDlgItem(cpHwnd, IDC_CP_NOTA), StrPtr(nota))
End Sub

Sub CpAggiornaTutto()
    If cpHwnd = NULL Then
        Exit Sub
    End If
    cpAggiornando = True
    CpAggiornaPin()
    CpAggiornaElemento()
    CpAggiornaAvvisi()
    InvalidateRect(GetDlgItem(cpHwnd, IDC_CP_DIS), NULL, FALSE)
    cpAggiornando = False
End Sub

Sub CpRiempiAggiungi()
    Dim testi() As String
    cpAggN = CpTipiDisponibili(cpAggCod(), testi())
    Dim h As HWND = GetDlgItem(cpHwnd, IDC_CP_AGG_TIPO)
    SendMessage(h, CB_RESETCONTENT, 0, 0)
    For i As Long = 0 To cpAggN - 1
        SendMessage(h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(testi(i))))
    Next
    SendMessage(h, CB_SETMINVISIBLE, IIf(cpAggN > 0, cpAggN, 1), 0)
    SendMessage(h, CB_SETCURSEL, 0, 0)
End Sub

Sub CpCambiaMicro(ByRef mcu As String)
    If CpCaricaMicro(mcu) = False Then
        Exit Sub
    End If
    cpMcuRichiesto = IIf(cpFam <> "", mcu, LCase(mcu))
    CpPulisciPadInesistenti()
    If cpScheda >= 0 AndAlso CpSchedaCompatibile(cpScheda) = False Then
        cpScheda = -1
    End If
    CpScegliContenitore(IIf(cpScheda >= 0, cpSchCont(cpScheda), ""))
    If CpIndicePin(cpPadSel) < 0 Then
        cpPadSel = ""
    End If
    cpAggiornando = True
    CpRiempiContenitori()
    CpRiempiSchede()
    CpRiempiAggiungi()
    cpAggiornando = False
    CpAggiornaTutto()
End Sub

Function CpPercorsoConfig() As String
    Return CartellaProgetto() & "\pin_config.ini"
End Function

Sub CpSalvaConfig()
    Dim c As String = CartellaProgetto()
    If c = "" Then
        Exit Sub
    End If
    Dim t As String = CpSostituisci(CpTestoConfig(), Chr(10), Chr(13, 10))
    ScriviFileBinario(CpPercorsoConfig(), t)
End Sub

Function CpInserisciNelProgetto(ByRef errore As String) As Boolean
    MostraDocumento(0)
    Dim testo As String = TestoEditor()
    Dim conInclude As Boolean = CBool(InStr(testo, "#include ""pin_config.h""") > 0)
    Dim posInclude As LongInt = 0
    If conInclude = False Then
        Dim righe() As String
        Dim nr As Long = CpCampi(testo, Chr(10), righe())
        Dim posR As LongInt = 0
        For i As Long = 0 To nr - 1
            Dim l As String = Trim(righe(i), Any " " & Chr(9) & Chr(13))
            If Left(l, 8) = "#include" Then
                posInclude = posR + Len(righe(i)) + 1
            End If
            posR += Len(righe(i)) + 1
        Next
        If posInclude > Len(testo) Then
            posInclude = Len(testo)
        End If
    End If
    Dim cerca As String = IIf(cpArduino, "void setup(", "int main(")
    Dim posInit As LongInt = -1
    If InStr(testo, "pin_config_init();") = 0 Then
        Dim k As Long = InStr(testo, cerca)
        If k = 0 AndAlso cpArduino = False Then
            k = InStr(testo, "void main(")
        End If
        If k > 0 Then
            Dim g As Long = InStr(k, testo, "{")
            If g > 0 Then
                Dim fineRiga As Long = InStr(g, testo, Chr(10))
                posInit = IIf(fineRiga > 0, fineRiga, Len(testo))
            End If
        End If
        If posInit < 0 Then
            errore = TX("cp.no_main", "Non ho trovato") & " " & cerca & "...): " & TX("cp.no_main2", "aggiungi tu la chiamata pin_config_init(); all'inizio.")
        End If
    End If
    Dim fondo As String = ""
    Dim cb() As String
    Dim ncb As Long = CpCampi(CpFunzioniCallback(), Chr(10), cb())
    For i As Long = 0 To ncb - 1
        If InStr(testo, "void " & cb(i) & "(void)" & Chr(13)) = 0 AndAlso InStr(testo, "void " & cb(i) & "(void)" & Chr(10)) = 0 AndAlso _
           InStr(testo, "void " & cb(i) & "()") = 0 Then
            fondo &= Chr(13, 10) & "void " & cb(i) & "(void)" & Chr(13, 10) & "{" & Chr(13, 10) & "}" & Chr(13, 10)
        End If
    Next
    If conInclude AndAlso posInit < 0 AndAlso fondo = "" Then
        Return True
    End If
    Sci(SCI_BEGINUNDOACTION)
    If fondo <> "" Then
        Dim fine As LRESULT = Sci(SCI_GETLENGTH)
        SciS(SCI_INSERTTEXT, fine, fondo)
    End If
    If posInit >= 0 Then
        Dim r As String = "    pin_config_init();" & Chr(13, 10)
        SciS(SCI_INSERTTEXT, posInit, r)
    End If
    If conInclude = False Then
        Dim r As String = "#include ""pin_config.h""" & Chr(13, 10)
        If posInclude = 0 Then
            r &= Chr(13, 10)
        End If
        SciS(SCI_INSERTTEXT, posInclude, r)
    End If
    Sci(SCI_ENDUNDOACTION)
    Return True
End Function

Sub CpInserisciMpy()
    MostraDocumento(0)
    Dim testo As String = TestoEditor()
    If InStr(testo, "from pin_config import") > 0 OrElse InStr(testo, "import pin_config") > 0 Then
        Exit Sub
    End If
    Dim righe() As String
    Dim nr As Long = CpCampi(testo, Chr(10), righe())
    Dim posR As LongInt = 0
    For i As Long = 0 To nr - 1
        Dim l As String = Trim(righe(i), Any " " & Chr(9) & Chr(13))
        If Left(l, 1) <> "#" Then
            Exit For
        End If
        posR += Len(righe(i)) + 1
    Next
    If posR > Len(testo) Then
        posR = Len(testo)
    End If
    Dim riga As String = "from pin_config import *" & Chr(13, 10)
    SciS(SCI_INSERTTEXT, posR, riga)
End Sub

Sub CpGeneraFile()
    CpVerifica()
    Dim errori As String
    Dim ne As Long = 0
    For i As Long = 0 To cpAvvN - 1
        If cpAvvLiv(i) = 2 Then
            ne += 1
            If ne <= 8 Then
                errori &= "- " & cpAvvTesto(i) & NL()
            End If
        End If
    Next
    If ne > 0 Then
        Dim t As String = TX("cp.prima_correggi", "Prima di generare il codice correggi questi errori:") & NL() & NL() & errori
        MessaggioVoce(cpHwnd, StrPtr(t), NOME_APP, MB_ICONWARNING)
        Exit Sub
    End If
    Dim c As String = CartellaProgetto()
    If c = "" Then
        Dim t As String = TX("cp.no_progetto", "Il file aperto non è dentro la cartella di un progetto.")
        MessaggioVoce(cpHwnd, StrPtr(t), NOME_APP, MB_ICONWARNING)
        Exit Sub
    End If
    Dim codice As String = CpGenera()
    If cpErrore <> "" Then
        Dim t As String = TX("cp.modelli_mancano", "Il file dei modelli del codice è incompleto:") & " " & cpErrore
        MessaggioVoce(cpHwnd, StrPtr(t), NOME_APP, MB_ICONERROR)
        Exit Sub
    End If
    codice = CpSostituisci(codice, Chr(10), Chr(13, 10))
    Dim percorso As String = c & IIf(cpMpy, "\pin_config.py", "\pin_config.h")
    If ScriviFileBinario(percorso, codice) = False Then
        Dim t As String = TX("msg.non_sono_riuscito_a_salvare_il_file", "Non sono riuscito a salvare il file:") & NL() & percorso
        MessaggioVoce(cpHwnd, StrPtr(t), NOME_APP, MB_ICONERROR)
        Exit Sub
    End If
    CpSalvaConfig()
    If CBool(cpFam = "rp") AndAlso cpArduino = False AndAlso cpMpy = False Then
        CpAggiornaCMake()
    End If
    Dim d As Long = DocPerPercorso(percorso)
    If d > 0 Then
        MostraDocumento(d)
        cambioDocumento = True
        SciS(SCI_SETTEXT, 0, codice)
        Sci(SCI_EMPTYUNDOBUFFER)
        Sci(SCI_SETSAVEPOINT)
        cambioDocumento = False
        AggiornaEtichettaScheda(d)
    End If
    Dim errore As String
    If cpMpy Then
        CpInserisciMpy()
    Else
        CpInserisciNelProgetto(errore)
    End If
    AggiornaEsplora()
    cpEsito = IIf(cpMpy, TX("cp.scritto_mpy", "Ho scritto pin_config.py nella cartella del progetto alle"), TX("cp.scritto", "Ho scritto pin_config.h nella cartella del progetto alle")) & " " & Left(Time, 5) & "."
    If errore <> "" Then
        cpEsito &= " " & errore
    End If
    SetWindowText(GetDlgItem(cpHwnd, IDC_CP_ESITO), StrPtr(cpEsito))
    ScriviStato(TX("cp.stato_scritto", "Configuratore pin: pin_config.h generato"))
End Sub

Sub CpComandoOpzione(ByVal k As Long, ByVal modificabile As Boolean, ByVal notifica As Long)
    If cpBloccoSel < 0 OrElse cpBloccoSel >= cpBN Then
        Exit Sub
    End If
    If modificabile Then
        Dim h As HWND = GetDlgItem(cpHwnd, IDC_CP_OPZ_E0 + k)
        If notifica = CBN_SELCHANGE Then
            Dim i As Long = SendMessage(h, CB_GETCURSEL, 0, 0)
            If i >= 0 Then
                cpB(cpBloccoSel).opz(k) = CpTestoVoce(h, i)
            End If
        ElseIf notifica = CBN_EDITCHANGE Then
            cpB(cpBloccoSel).opz(k) = CpTestoCombo(h)
        Else
            Exit Sub
        End If
        cpAggiornando = True
        CpAggiornaAvvisi()
        Dim b As Long = cpBloccoSel
        Dim nota As String = CpTestoApi(b)
        SetWindowText(GetDlgItem(cpHwnd, IDC_CP_NOTA), StrPtr(nota))
        cpAggiornando = False
        Exit Sub
    End If
    If notifica <> CBN_SELCHANGE Then
        Exit Sub
    End If
    Dim h As HWND = GetDlgItem(cpHwnd, IDC_CP_OPZ_L0 + k)
    cpB(cpBloccoSel).opz(k) = CpN(SendMessage(h, CB_GETCURSEL, 0, 0))
    CpAggiornaTutto()
End Sub

Function WndProcCp(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_CREATE
            cpHwnd = hWin
            cpAggiornando = True
            hGenitoreControlli = hWin
            CreaControllo("STATIC", TX("cp.micro", "Microcontrollore:"), SS_LEFT Or SS_NOPREFIX, 12, 16, 112, 20, 0)
            CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP Or WS_VSCROLL, 126, 12, 170, 600, IDC_CP_MICRO)
            CreaControllo("STATIC", TX("cp.contenitore", "Contenitore:"), SS_LEFT Or SS_NOPREFIX, 310, 16, 84, 20, 0)
            CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, 396, 12, 150, 300, IDC_CP_CONT)
            CreaControllo("STATIC", TX("cp.scheda", "Scheda:"), SS_LEFT Or SS_NOPREFIX, 560, 16, 56, 20, 0)
            CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, 618, 12, 250, 300, IDC_CP_SCHEDA)
            CreaControllo("STATIC", TX("cp.clock", "Clock (Hz):"), SS_LEFT Or SS_NOPREFIX, 884, 16, 76, 20, 0)
            CreaControllo("EDIT", CpN(cpFcpu), ES_AUTOHSCROLL Or WS_TABSTOP Or ES_NUMBER, 962, 12, 110, 24, IDC_CP_FCPU, WS_EX_CLIENTEDGE)
            CreateWindowEx(WS_EX_CLIENTEDGE, @cpClasseDis, NULL, WS_CHILD Or WS_VISIBLE, 12, 46, CP_DIS_W, CP_DIS_H, hWin, Cast(HMENU, IDC_CP_DIS), hIst, NULL)
            CreaControllo("STATIC", TX("cp.avvisi", "Conflitti e avvisi:"), SS_LEFT Or SS_NOPREFIX, 12, 702, 400, 18, 0)
            CreateWindowEx(WS_EX_CLIENTEDGE, @cpClasseLista, NULL, WS_CHILD Or WS_VISIBLE, 12, 722, CP_DIS_W, 180, hWin, Cast(HMENU, IDC_CP_AVVISI), hIst, NULL)
            Dim ht As HWND = CreaControllo("STATIC", TX("cp.pin_sel", "Pin selezionato"), SS_LEFT Or SS_NOPREFIX, CP_DX, 46, CP_DW, 20, 0)
            SendMessage(ht, WM_SETFONT, Cast(WPARAM, cpFontTitolo), TRUE)
            CreaControllo("STATIC", "", SS_LEFT Or SS_NOPREFIX, CP_DX, 70, CP_DW, 36, IDC_CP_PININFO)
            CreaControllo("STATIC", TX("cp.funzione", "Funzione:"), SS_LEFT Or SS_NOPREFIX, CP_DX, 114, 80, 20, 0)
            CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, CP_DX + 84, 110, CP_DW - 84, 400, IDC_CP_FUNZ)
            ht = CreaControllo("STATIC", TX("cp.elemento_sel", "Elemento selezionato"), SS_LEFT Or SS_NOPREFIX, CP_DX, 150, CP_DW, 20, 0)
            SendMessage(ht, WM_SETFONT, Cast(WPARAM, cpFontTitolo), TRUE)
            CreaControllo("STATIC", TX("cp.elemento", "Elemento:"), SS_LEFT Or SS_NOPREFIX, CP_DX, 178, 80, 20, 0)
            CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, CP_DX + 84, 174, CP_DW - 84, 400, IDC_CP_ELEM)
            CreaControllo("STATIC", TX("cp.nome", "Nome:"), SS_LEFT Or SS_NOPREFIX, CP_DX, 212, 80, 20, 0)
            CreaControllo("EDIT", "", ES_AUTOHSCROLL Or WS_TABSTOP, CP_DX + 84, 208, CP_DW - 84, 24, IDC_CP_NOME, WS_EX_CLIENTEDGE)
            CreaControllo("STATIC", TX("cp.tipo", "Tipo:"), SS_LEFT Or SS_NOPREFIX, CP_DX, 242, 80, 20, 0)
            CreaControllo("STATIC", "", SS_LEFT Or SS_NOPREFIX, CP_DX + 84, 242, CP_DW - 84, 20, IDC_CP_TIPO)
            For k As Long = 0 To CP_OPZ - 1
                Dim y As Long = 270 + k * 32
                CreaControllo("STATIC", "", SS_LEFT Or SS_NOPREFIX, CP_DX, y + 4, 196, 20, IDC_CP_OPZ_ET0 + k)
                CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, CP_DX + 200, y, CP_DW - 200, 300, IDC_CP_OPZ_L0 + k)
                CreaControllo("COMBOBOX", "", CBS_DROPDOWN Or WS_TABSTOP, CP_DX + 200, y, CP_DW - 200, 300, IDC_CP_OPZ_E0 + k)
            Next
            CreaControllo("STATIC", TX("cp.pin_elemento", "Pin dell'elemento:"), SS_LEFT Or SS_NOPREFIX, CP_DX, 400, CP_DW, 18, 0)
            CreateWindowEx(WS_EX_CLIENTEDGE, @cpClasseLista, NULL, WS_CHILD Or WS_VISIBLE, CP_DX, 420, CP_DW, 248, hWin, Cast(HMENU, IDC_CP_RUOLI), hIst, NULL)
            Dim wb As Long = (CP_DW - 8) \ 2
            CreaControllo("BUTTON", TX("cp.auto", "Assegna i pin mancanti"), BS_PUSHBUTTON Or WS_TABSTOP, CP_DX, 676, wb, 30, IDC_CP_AUTO)
            CreaControllo("BUTTON", TX("cp.elimina", "Elimina l'elemento"), BS_PUSHBUTTON Or WS_TABSTOP, CP_DX + wb + 8, 676, wb, 30, IDC_CP_ELIMINA)
            ht = CreaControllo("STATIC", TX("cp.aggiungi_titolo", "Aggiungi un elemento"), SS_LEFT Or SS_NOPREFIX, CP_DX, 718, CP_DW, 20, 0)
            SendMessage(ht, WM_SETFONT, Cast(WPARAM, cpFontTitolo), TRUE)
            CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, CP_DX, 742, CP_DW - 138, 400, IDC_CP_AGG_TIPO)
            CreaControllo("BUTTON", TX("cp.aggiungi", "Aggiungi"), BS_PUSHBUTTON Or WS_TABSTOP, CP_DX + CP_DW - 130, 740, 130, 28, IDC_CP_AGG)
            CreaControllo("STATIC", "", SS_LEFT Or SS_NOPREFIX, CP_DX, 782, CP_DW, 120, IDC_CP_NOTA)
            CreaControllo("STATIC", TX("cp.codice", "Codice generato:"), SS_LEFT Or SS_NOPREFIX, 12, 920, 120, 20, 0)
            CreaControllo("BUTTON", TX("cp.codice_ard", "Arduino"), BS_AUTORADIOBUTTON Or WS_TABSTOP Or WS_GROUP, 134, 918, 100, 24, IDC_CP_ARD)
            CreaControllo("BUTTON", CpNomeNativo(), BS_AUTORADIOBUTTON, 238, 918, 160, 24, IDC_CP_AVR)
            CreaControllo("STATIC", "", SS_LEFT Or SS_NOPREFIX Or SS_ENDELLIPSIS, 410, 920, 1000, 20, IDC_CP_ESITO)
            CreaControllo("BUTTON", TX("cp.genera", "Genera"), BS_DEFPUSHBUTTON Or WS_TABSTOP, CP_W - 12 - 120 - 8 - 140, 914, 140, 32, IDC_CP_GENERA)
            CreaControllo("BUTTON", TX("cp.chiudi", "Chiudi"), BS_PUSHBUTTON Or WS_TABSTOP, CP_W - 12 - 120, 914, 120, 32, IDC_CP_CHIUDI)
            SendMessage(GetDlgItem(hWin, IIf(cpArduino, IDC_CP_ARD, IDC_CP_AVR)), BM_SETCHECK, BST_CHECKED, 0)
            If cpFam <> "" Then
                EnableWindow(GetDlgItem(hWin, IDC_CP_SCHEDA), FALSE)
                If cpFam = "teensy" OrElse cpFam = "stm32" OrElse (cpFam = "rp" AndAlso cpArmSoloNativo) Then
                    EnableWindow(GetDlgItem(hWin, IIf(cpArduino, IDC_CP_AVR, IDC_CP_ARD)), FALSE)
                End If
            End If
            cpAggiornando = True
            CpRiempiMicro()
            CpRiempiContenitori()
            CpRiempiSchede()
            CpRiempiAggiungi()
            cpAggiornando = False
            CpAggiornaTutto()
            Return 0
        Case WM_COMMAND
            If cpAggiornando Then
                Return 0
            End If
            Dim id As Long = LoWord(wParam)
            Dim nt As Long = HiWord(wParam)
            Select Case id
                Case IDC_CP_MICRO
                    If nt = CBN_SELCHANGE Then
                        Dim i As Long = SendMessage(GetDlgItem(hWin, IDC_CP_MICRO), CB_GETCURSEL, 0, 0)
                        If i >= 0 AndAlso i < cpMicroN Then
                            CpCambiaMicro(cpMicroElenco(i))
                        End If
                    End If
                Case IDC_CP_CONT
                    If nt = CBN_SELCHANGE Then
                        cpCont = SendMessage(GetDlgItem(hWin, IDC_CP_CONT), CB_GETCURSEL, 0, 0)
                        CpAggiornaTutto()
                    End If
                Case IDC_CP_SCHEDA
                    If nt = CBN_SELCHANGE Then
                        Dim i As Long = SendMessage(GetDlgItem(hWin, IDC_CP_SCHEDA), CB_GETCURSEL, 0, 0)
                        If i <= 0 OrElse i > cpSchedeN Then
                            cpScheda = -1
                        Else
                            cpScheda = cpSchedeElenco(i - 1)
                            CpScegliContenitore(cpSchCont(cpScheda))
                            cpAggiornando = True
                            CpRiempiContenitori()
                            cpAggiornando = False
                        End If
                        CpAggiornaTutto()
                    End If
                Case IDC_CP_FCPU
                    If nt = EN_CHANGE Then
                        Dim v As LongInt = ValLng(CpTestoCombo(GetDlgItem(hWin, IDC_CP_FCPU)))
                        If v > 0 Then
                            cpFcpu = v
                            cpAggiornando = True
                            CpAggiornaAvvisi()
                            If cpBloccoSel >= 0 Then
                                Dim nota As String = CpTestoApi(cpBloccoSel)
                                SetWindowText(GetDlgItem(hWin, IDC_CP_NOTA), StrPtr(nota))
                            End If
                            cpAggiornando = False
                        End If
                    End If
                Case IDC_CP_FUNZ
                    If nt = CBN_SELCHANGE AndAlso cpPadSel <> "" Then
                        Dim i As Long = SendMessage(GetDlgItem(hWin, IDC_CP_FUNZ), CB_GETCURSEL, 0, 0)
                        If i >= 0 AndAlso i < cpFunzN Then
                            Dim b As Long = CpAssegna(cpPadSel, cpFunzCod(i), cpBloccoSel)
                            cpBloccoSel = IIf(b >= 0, b, CpBloccoDi(cpPadSel))
                            CpAggiornaTutto()
                        End If
                    End If
                Case IDC_CP_ELEM
                    If nt = CBN_SELCHANGE Then
                        cpBloccoSel = SendMessage(GetDlgItem(hWin, IDC_CP_ELEM), CB_GETCURSEL, 0, 0)
                        CpAggiornaTutto()
                    End If
                Case IDC_CP_NOME
                    If nt = EN_CHANGE AndAlso cpBloccoSel >= 0 AndAlso cpBloccoSel < cpBN Then
                        cpB(cpBloccoSel).nome = CpTestoCombo(GetDlgItem(hWin, IDC_CP_NOME))
                        cpAggiornando = True
                        Dim he As HWND = GetDlgItem(hWin, IDC_CP_ELEM)
                        Dim t As String = CpDescriviBlocco(cpBloccoSel)
                        SendMessage(he, CB_DELETESTRING, cpBloccoSel, 0)
                        SendMessage(he, CB_INSERTSTRING, cpBloccoSel, Cast(LPARAM, StrPtr(t)))
                        SendMessage(he, CB_SETCURSEL, cpBloccoSel, 0)
                        CpAggiornaAvvisi()
                        Dim nota As String = CpTestoApi(cpBloccoSel)
                        SetWindowText(GetDlgItem(hWin, IDC_CP_NOTA), StrPtr(nota))
                        InvalidateRect(GetDlgItem(hWin, IDC_CP_DIS), NULL, FALSE)
                        cpAggiornando = False
                    End If
                Case IDC_CP_OPZ_L0 To IDC_CP_OPZ_L0 + CP_OPZ - 1
                    CpComandoOpzione(id - IDC_CP_OPZ_L0, False, nt)
                Case IDC_CP_OPZ_E0 To IDC_CP_OPZ_E0 + CP_OPZ - 1
                    CpComandoOpzione(id - IDC_CP_OPZ_E0, True, nt)
                Case IDC_CP_AUTO
                    CpAutoAssegna(cpBloccoSel)
                    CpAggiornaTutto()
                Case IDC_CP_ELIMINA
                    If cpBloccoSel >= 0 Then
                        CpTogliBlocco(cpBloccoSel)
                        cpBloccoSel = CpBloccoDi(cpPadSel)
                        CpAggiornaTutto()
                    End If
                Case IDC_CP_AGG
                    Dim i As Long = SendMessage(GetDlgItem(hWin, IDC_CP_AGG_TIPO), CB_GETCURSEL, 0, 0)
                    If i >= 0 AndAlso i < cpAggN Then
                        cpBloccoSel = CpAggiungiTipo(cpAggCod(i))
                        If cpBloccoSel >= 0 AndAlso cpB(cpBloccoSel).pad(0) <> "" Then
                            cpPadSel = cpB(cpBloccoSel).pad(0)
                        End If
                        CpAggiornaTutto()
                    End If
                Case IDC_CP_ARD, IDC_CP_AVR
                    If nt = BN_CLICKED Then
                        cpArduino = CBool(SendMessage(GetDlgItem(hWin, IDC_CP_ARD), BM_GETCHECK, 0, 0) = BST_CHECKED)
                        cpAggiornando = True
                        CpRiempiAggiungi()
                        cpAggiornando = False
                        CpAggiornaTutto()
                    End If
                Case IDC_CP_GENERA
                    CpGeneraFile()
                Case IDC_CP_CHIUDI, IDCANCEL
                    SendMessage(hWin, WM_CLOSE, 0, 0)
            End Select
            Return 0
        Case WM_CLOSE
            CpSalvaConfig()
            DestroyWindow(hWin)
            Return 0
        Case WM_DESTROY
            cpHwnd = NULL
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Sub CpRegistraClassi()
    If cpClassiFatte Then
        Exit Sub
    End If
    cpClassiFatte = True
    Dim wc As WNDCLASSEX
    wc.cbSize = SizeOf(WNDCLASSEX)
    wc.style = CS_HREDRAW Or CS_VREDRAW
    wc.lpfnWndProc = @WndProcCp
    wc.hInstance = hIst
    wc.hCursor = LoadCursor(NULL, IDC_ARROW)
    wc.hbrBackground = Cast(HBRUSH, COLOR_BTNFACE + 1)
    wc.lpszClassName = @cpClasseFin
    RegisterClassEx(@wc)
    wc.style = 0
    wc.lpfnWndProc = @WndProcCpDis
    wc.hCursor = LoadCursor(NULL, IDC_HAND)
    wc.hbrBackground = NULL
    wc.lpszClassName = @cpClasseDis
    RegisterClassEx(@wc)
    wc.lpfnWndProc = @WndProcCpLista
    wc.hCursor = LoadCursor(NULL, IDC_ARROW)
    wc.lpszClassName = @cpClasseLista
    RegisterClassEx(@wc)
    cpFontPin = CreateFont(-12, 0, 0, 0, FW_NORMAL, 0, 0, 0, DEFAULT_CHARSET, 0, 0, 5, 0, "Segoe UI")
    cpFontSu = CreateFont(-12, 0, 900, 900, FW_NORMAL, 0, 0, 0, DEFAULT_CHARSET, 0, 0, 5, 0, "Segoe UI")
    cpFontGiu = CreateFont(-12, 0, 2700, 2700, FW_NORMAL, 0, 0, 0, DEFAULT_CHARSET, 0, 0, 5, 0, "Segoe UI")
    cpFontTitolo = CreateFont(-15, 0, 0, 0, FW_SEMIBOLD, 0, 0, 0, DEFAULT_CHARSET, 0, 0, 5, 0, "Segoe UI")
    cpFontGrassetto = CreateFont(-14, 0, 0, 0, FW_SEMIBOLD, 0, 0, 0, DEFAULT_CHARSET, 0, 0, 5, 0, "Segoe UI")
End Sub

Function CpSchedaDaFqbn(ByRef fqbn As String) As Long
    Dim f As String = LCase(fqbn)
    For i As Long = 0 To cpSchN - 1
        Dim s As String = LCase(cpSchFqbn(i))
        If Left(f, Len(s)) = s AndAlso (Len(f) = Len(s) OrElse Mid(f, Len(s) + 1, 1) = ":") Then
            Return i
        End If
    Next
    Return -1
End Function

Sub ComandoConfiguratorePin()
    If cpHwnd <> NULL Then
        SetForegroundWindow(cpHwnd)
        Exit Sub
    End If
    Dim famA As String = ""
    Dim mcuA As String = ""
    Dim ardA As Boolean = False
    Dim fcpuA As LongInt = 0
    If ProgettoSimulabileAvr() = False Then
        Dim errA As String
        If CpRilevaArm(famA, mcuA, ardA, fcpuA, errA) = False Then
            Dim t As String = IIf(errA <> "", errA, TX("cp.solo_avr2", "Il configuratore pin e periferiche funziona con i progetti AVR (Arduino e AVR C), Raspberry Pi Pico (RP2040 e RP2350), STM32 e Teensy 4."))
            MessaggioVoce(hFinestra, StrPtr(t), NOME_APP, MB_ICONINFORMATION)
            Exit Sub
        End If
    End If
    cpFam = famA
    cpArmSoloNativo = CBool(famA <> "" AndAlso ardA = False)
    cpElencoN = 0
    cpCartella = SelCartellaBase() & "\pin"
    If CartellaEsiste(cpCartella) = False Then
        cpCartella = ExePath() & "\schede_db\pin"
    End If
    If CpLeggiFile(cpCartella & "\modelli.txt", cpModelli) = False Then
        Dim t As String = TX("cp.dati_mancano", "Mancano i dati del configuratore nella cartella:") & NL() & cpCartella
        MessaggioVoce(hFinestra, StrPtr(t), NOME_APP, MB_ICONERROR)
        Exit Sub
    End If
    cpModelli = Chr(10) & CpSostituisci(cpModelli, Chr(13), "")
    Dim mcu As String
    Dim schedaProg As Long = -1
    If cpFam <> "" Then
        cpCartella &= "\" & cpFam
        CpCaricaElenco()
        cpSchN = 0
        cpVarN = 0
        mcu = mcuA
        cpArduino = ardA
        cpFcpu = fcpuA
    ElseIf ProgettoAvrC() Then
        CpCaricaSchede()
        LeggiConfigAvr()
        mcu = LCase(avrMcu)
        cpFcpu = ValLng(avrFcpu)
        cpArduino = False
    Else
        CpCaricaSchede()
        Dim cursorePrima As HCURSOR = SetCursor(LoadCursor(NULL, IDC_WAIT))
        LeggiProprietaScheda()
        SetCursor(cursorePrima)
        mcu = LCase(ValoreProprieta("build.mcu"))
        cpFcpu = ValLng(CpSostituisci(UCase(ValoreProprieta("build.f_cpu")), "L", ""))
        cpArduino = True
        schedaProg = CpSchedaDaFqbn(schedaFqbn)
    End If
    If cpFcpu <= 0 Then
        cpFcpu = 16000000
    End If
    Dim mcuS As String
    Dim schS As String
    Dim contS As String
    Dim codS As String
    Dim cfg As String
    cpBN = 0
    Erase cpB
    If CpLeggiFile(CpPercorsoConfig(), cfg) Then
        CpLeggiConfig(cfg, mcuS, schS, contS, codS)
        If cpFam = "" OrElse cpFam = "rp" Then
            If codS = "arduino" AndAlso cpArmSoloNativo = False Then
                cpArduino = True
            ElseIf codS = "avr" OrElse codS = "nativo" Then
                cpArduino = False
            End If
        End If
    End If
    If mcu = "" Then
        mcu = mcuS
    End If
    If cpFam = "rp" AndAlso mcuS <> "" AndAlso CpElencoIndice(mcuS) >= 0 AndAlso Left(mcuS, 6) = Left(mcu, 6) Then
        mcu = mcuS
    End If
    If CpCaricaMicro(mcu) = False Then
        Dim t As String = TX("cp.micro_sconosciuto", "Il configuratore non ha ancora i dati di questo microcontrollore:") & " " & mcu
        MessaggioVoce(hFinestra, StrPtr(t), NOME_APP, MB_ICONINFORMATION)
        Exit Sub
    End If
    cpMcuRichiesto = mcu
    cpScheda = schedaProg
    If schS <> "" Then
        For i As Long = 0 To cpSchN - 1
            If cpSchId(i) = schS Then
                cpScheda = i
            End If
        Next
    End If
    If cpScheda >= 0 AndAlso CpSchedaCompatibile(cpScheda) = False Then
        cpScheda = -1
    End If
    CpPulisciPadInesistenti()
    CpScegliContenitore(IIf(contS <> "", contS, IIf(cpScheda >= 0, cpSchCont(cpScheda), "")))
    cpPadSel = ""
    cpBloccoSel = IIf(cpBN > 0, 0, -1)
    cpEsito = ""
    CpRegistraClassi()
    Dim titolo As String = TX("cp.titolo", "Configuratore pin e periferiche") & " - " & SoloNomeFile(CartellaProgetto())
    Dim h As HWND = SelCreaFinestra(hFinestra, cpClasseFin, titolo, CP_W, CP_H)
    If h = NULL Then
        Exit Sub
    End If
    SelCicloModale(hFinestra, cpHwnd)
End Sub
