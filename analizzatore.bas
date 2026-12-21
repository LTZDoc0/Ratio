

Dim Shared laPorta As String
Dim Shared laFreq As Long = 1000000
Dim Shared laCanali As Long = 16
Dim Shared laCampioni As Long = 50000
Dim Shared laPre As Long = 10
Dim Shared laTrig As Long = 1
Dim Shared laPin As Long = 0
Dim Shared laPattern As String
Dim Shared laThread As Any Ptr
Dim Shared laFermare As Boolean
Dim Shared laInCorso As Boolean
Dim Shared laDati As String
Dim Shared laN As Long
Dim Shared laDim As Long
Dim Shared laTrigPos As Long
Dim Shared laFreqReale As Double
Dim Shared laErrore As String
Dim Shared laStatoTesto As String
Dim Shared laMutex As Any Ptr

Function LaFrequenze(v() As Long) As Long
    Dim t(0 To 19) As Long = {2000, 5000, 10000, 20000, 50000, 100000, 200000, 500000, 1000000, 2000000, 5000000, _
                             10000000, 20000000, 25000000, 50000000, 100000000, 0, 0, 0, 0}
    ReDim v(0 To 15)
    For i As Long = 0 To 15
        v(i) = t(i)
    Next
    Return 16
End Function

Function LaTestoFreq(ByVal f As Double) As String
    If f >= 1000000 Then
        Return SimNum(f / 1000000, IIf(f Mod 1000000 = 0, 0, 2)) & " MHz"
    End If
    If f >= 1000 Then
        Return SimNum(f / 1000, IIf(CLng(f) Mod 1000 = 0, 0, 2)) & " kHz"
    End If
    Return SimNum(f, 0) & " Hz"
End Function

Sub LaImpostaStato(ByRef t As String)
    MutexLock(laMutex)
    laStatoTesto = t
    MutexUnlock(laMutex)
    If hSim <> NULL Then
        PostMessage(hSim, LA_MSG_STATO, 0, 0)
    End If
End Sub

Sub LaMostraStato()
    If hSim = NULL Then
        Exit Sub
    End If
    MutexLock(laMutex)
    Dim t As String = laStatoTesto
    MutexUnlock(laMutex)
    SetWindowText(GetDlgItem(hSim, IDC_LA_STATO), StrPtr(t))
End Sub

Sub LaRiempiPorte()
    If hSim = NULL Then
        Exit Sub
    End If
    Dim combo As HWND = GetDlgItem(hSim, IDC_LA_PORTA)
    SendMessage(combo, CB_RESETCONTENT, 0, 0)
    Dim porte() As String
    Dim n As Long = ElencaPorteSerie(porte())
    Dim scelta As Long = -1
    For i As Long = 0 To n - 1
        SendMessage(combo, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(porte(i))))
        If UCase(porte(i)) = UCase(laPorta) Then
            scelta = i
        End If
    Next
    If scelta < 0 AndAlso n > 0 Then
        scelta = n - 1
    End If
    SendMessage(combo, CB_SETCURSEL, scelta, 0)
End Sub

Function LaEtichetta(ByRef t As String, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal id As Long) As HWND
    Return CreaControllo("STATIC", t, SS_LEFT Or SS_NOPREFIX, x, y + 4, w, 20, id)
End Function

Sub LaPreparaFinestra(ByVal hWin As HWND)
    Dim nascondi(0 To 17) As Long = {IDC_SM_RICARICA, IDC_SM_PAUSA, IDC_SM_RESET, IDC_SM_PASSO, IDC_SM_PASSON, IDC_SM_N, IDC_SM_NCICLI, _
                                     IDC_SM_FINO, IDC_SM_PINOSS, IDC_SM_VEL, IDC_SM_VELTXT, IDC_SM_VSCHEDA, IDC_SM_VMICRO, IDC_SM_ARM, _
                                     IDC_SM_RISCV, IDC_SM_TAB0, IDC_SM_TAB1, IDC_SM_TAB2}
    For k As Long = 0 To 17
        ShowWindow(GetDlgItem(hWin, nascondi(k)), SW_HIDE)
    Next
    ShowWindow(GetDlgItem(hWin, IDC_SM_VELET), SW_HIDE)
    ShowWindow(hSimPalette, SW_HIDE)
    ShowWindow(hSimSchema, SW_HIDE)
    Dim sotto(0 To 5) As Long = {IDC_SM_MODO, IDC_SM_TRPIN, IDC_SM_TRFRONTE, IDC_SM_TRPOS, IDC_SM_RIARMA, IDC_SM_TRPAUSA}
    For k As Long = 0 To 5
        ShowWindow(GetDlgItem(hSimAn, sotto(k)), SW_HIDE)
    Next
    Dim t As String = TX("la.acquisisci", "Acquisisci")
    SetWindowText(GetDlgItem(hWin, IDC_SM_AVVIA), StrPtr(t))
    Dim vecchio As HWND = hGenitoreControlli
    hGenitoreControlli = hWin
    Dim x As Long = 112
    LaEtichetta(TX("la.porta", "Porta:"), x, 8, 46, IDC_LA_ET0)
    x += 48
    CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_VSCROLL Or WS_TABSTOP, x, 10, 96, 300, IDC_LA_PORTA)
    x += 100
    CreaControllo("BUTTON", TX("la.aggiorna", "Aggiorna"), BS_PUSHBUTTON Or WS_TABSTOP, x, 8, 80, 28, IDC_LA_AGGIORNA)
    x += 92
    LaEtichetta(TX("la.freq", "Campionamento:"), x, 8, 112, IDC_LA_ET0 + 1)
    x += 114
    Dim hF As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_VSCROLL Or WS_TABSTOP, x, 10, 110, 400, IDC_LA_FREQ)
    Dim fv() As Long
    Dim nf As Long = LaFrequenze(fv())
    Dim sf As Long = 0
    For i As Long = 0 To nf - 1
        Dim tf As String = LaTestoFreq(fv(i))
        SendMessage(hF, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(tf)))
        If fv(i) = laFreq Then
            sf = i
        End If
    Next
    SendMessage(hF, CB_SETMINVISIBLE, nf, 0)
    SendMessage(hF, CB_SETCURSEL, sf, 0)
    x += 122
    LaEtichetta(TX("la.canali", "Canali:"), x, 8, 54, IDC_LA_ET0 + 2)
    x += 56
    Dim hC As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, x, 10, 136, 200, IDC_LA_CANALI)
    Dim tc As String = TX("la.c8", "8 (GP0-GP7)")
    SendMessage(hC, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(tc)))
    tc = TX("la.c16", "16 (GP0-GP15)")
    SendMessage(hC, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(tc)))
    SendMessage(hC, CB_SETCURSEL, IIf(laCanali = 8, 0, 1), 0)
    x += 146
    LaEtichetta(TX("la.campioni", "Campioni:"), x, 8, 70, IDC_LA_ET0 + 3)
    x += 72
    Dim hN As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWN Or WS_VSCROLL Or WS_TABSTOP, x, 10, 100, 300, IDC_LA_CAMPIONI)
    Dim campioni(0 To 6) As String = {"1000", "5000", "10000", "50000", "100000", "200000", "450000"}
    For i As Long = 0 To 6
        SendMessage(hN, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(campioni(i))))
    Next
    Dim tn As String = LTrim(Str(laCampioni))
    SetWindowText(hN, StrPtr(tn))
    x += 110
    LaEtichetta(TX("la.pre", "Prima del trigger:"), x, 8, 120, IDC_LA_ET0 + 4)
    x += 122
    Dim hP As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, x, 10, 70, 300, IDC_LA_PRE)
    Dim pre(0 To 5) As Long = {0, 10, 25, 50, 75, 90}
    Dim sp As Long = 1
    For i As Long = 0 To 5
        Dim tp As String = LTrim(Str(pre(i))) & " %"
        SendMessage(hP, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(tp)))
        If pre(i) = laPre Then
            sp = i
        End If
    Next
    SendMessage(hP, CB_SETCURSEL, sp, 0)
    x += 80
    LaEtichetta(TX("la.trigger", "Trigger:"), x, 8, 60, IDC_LA_ET0 + 5)
    x += 62
    Dim hT As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, x, 10, 190, 300, IDC_LA_TRIG)
    Dim tt(0 To 3) As String = {TX("la.t0", "Nessuno (subito)"), TX("la.t1", "Fronte di salita"), TX("la.t2", "Fronte di discesa"), TX("la.t3", "Combinazione dei livelli")}
    For i As Long = 0 To 3
        SendMessage(hT, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(tt(i))))
    Next
    SendMessage(hT, CB_SETCURSEL, laTrig, 0)
    x += 196
    LaEtichetta(TX("la.pin", "Pin:"), x, 8, 30, IDC_LA_ET0 + 6)
    x += 32
    Dim hPi As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_VSCROLL Or WS_TABSTOP, x, 10, 80, 400, IDC_LA_PIN)
    For i As Long = 0 To 15
        Dim tg As String = "GP" & LTrim(Str(i))
        SendMessage(hPi, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(tg)))
    Next
    SendMessage(hPi, CB_SETMINVISIBLE, 16, 0)
    SendMessage(hPi, CB_SETCURSEL, laPin, 0)
    LaEtichetta(TX("la.combinazione", "Combinazione (GP15 ... GP0, con 0, 1 o X):"), 8, 44, 290, IDC_LA_ET0 + 7)
    CreaControllo("EDIT", laPattern, ES_AUTOHSCROLL Or WS_TABSTOP Or ES_UPPERCASE, 300, 46, 170, 24, IDC_LA_PATTERN, WS_EX_CLIENTEDGE)
    CreaControllo("BUTTON", TX("la.programma", "Programma il Pico..."), BS_PUSHBUTTON Or WS_TABSTOP, 482, 44, 170, 28, IDC_LA_PROGRAMMA)
    CreaControllo("STATIC", "", SS_LEFT Or SS_NOPREFIX Or SS_ENDELLIPSIS, 664, 50, 1200, 20, IDC_LA_STATO)
    hGenitoreControlli = vecchio
    LaRiempiPorte()
    LaAggiornaAbilitati()
    SimMostraScheda(3)
    laStatoTesto = TX("la.pronto", "Collega il Pico con il firmware dell'analizzatore, scegli la porta e premi Acquisisci. Ingressi a 3,3 V: non superare i 3,3 V.")
    LaMostraStato()
End Sub

Sub LaAggiornaAbilitati()
    If hSim = NULL Then
        Exit Sub
    End If
    Dim tipo As Long = SendMessage(GetDlgItem(hSim, IDC_LA_TRIG), CB_GETCURSEL, 0, 0)
    EnableWindow(GetDlgItem(hSim, IDC_LA_PIN), IIf(tipo = 1 OrElse tipo = 2, TRUE, FALSE))
    EnableWindow(GetDlgItem(hSim, IDC_LA_PATTERN), IIf(tipo = 3, TRUE, FALSE))
    EnableWindow(GetDlgItem(hSim, IDC_LA_PRE), IIf(tipo > 0, TRUE, FALSE))
    Dim fermi(0 To 8) As Long = {IDC_LA_PORTA, IDC_LA_AGGIORNA, IDC_LA_FREQ, IDC_LA_CANALI, IDC_LA_CAMPIONI, IDC_LA_TRIG, IDC_LA_PROGRAMMA, IDC_SM_DECOD, IDC_SM_VCD}
    For k As Long = 0 To 8
        Dim h As HWND = GetDlgItem(hSim, fermi(k))
        If h = NULL Then
            h = GetDlgItem(hSimAn, fermi(k))
        End If
        EnableWindow(h, IIf(laInCorso, FALSE, TRUE))
    Next
    If laInCorso Then
        EnableWindow(GetDlgItem(hSim, IDC_LA_PIN), FALSE)
        EnableWindow(GetDlgItem(hSim, IDC_LA_PATTERN), FALSE)
        EnableWindow(GetDlgItem(hSim, IDC_LA_PRE), FALSE)
    End If
    Dim t As String = IIf(laInCorso, TX("la.ferma", "Ferma"), TX("la.acquisisci", "Acquisisci"))
    SetWindowText(GetDlgItem(hSim, IDC_SM_AVVIA), StrPtr(t))
End Sub

Sub LaDisponi()
    Dim rc As RECT
    GetClientRect(hSim, @rc)
    Dim lw As Long = rc.right
    Dim lh As Long = rc.bottom
    Dim xR As Long = lw - 352
    MoveWindow(GetDlgItem(hSim, IDC_SM_AVVIA), 8, 8, 96, 28, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_LA_STATO), 664, 50, lw - 672, 20, TRUE)
    MoveWindow(GetDlgItem(hSim, IDC_SM_TAB3), xR, 82, 344, 26, TRUE)
    SdDisponi(xR, 112, lh - 8)
    If hSimAnFin = NULL Then
        MoveWindow(hSimAn, 8, 82, xR - 16, lh - 90, TRUE)
    End If
End Sub

Function LaLeggiRiga(ByVal h As HANDLE, ByRef riga As String, ByVal attesaMs As Long) As Boolean
    riga = ""
    Dim inizio As Double = Timer()
    Do
        Dim c As UByte
        Dim letti As DWORD = 0
        If ReadFile(h, @c, 1, @letti, NULL) = 0 Then
            Return False
        End If
        If letti = 1 Then
            If c = 10 Then
                Return True
            End If
            If c <> 13 AndAlso Len(riga) < 400 Then
                riga &= Chr(c)
            End If
        Else
            If attesaMs >= 0 AndAlso (Timer() - inizio) * 1000 > attesaMs Then
                Return False
            End If
            If laFermare Then
                Return False
            End If
        End If
    Loop
End Function

Function LaScrivi(ByVal h As HANDLE, ByRef t As String) As Boolean
    Dim scritti As DWORD = 0
    Return CBool(WriteFile(h, StrPtr(t), Len(t), @scritti, NULL) <> 0 AndAlso scritti = Cast(DWORD, Len(t)))
End Function

Sub LaLavoro(ByVal parametro As Any Ptr)
    laErrore = ""
    laN = 0
    Dim h As HANDLE = ApriSeriale(laPorta, 115200)
    If h = INVALID_HANDLE_VALUE Then
        laErrore = TX("la.e_porta", "Non riesco ad aprire la porta") & " " & laPorta & ": " & TX("la.e_porta2", "è usata da un altro programma (per esempio il monitor seriale)?")
        PostMessage(hSim, LA_MSG_FINE, 0, 0)
        Exit Sub
    End If
    Dim tmo As COMMTIMEOUTS
    tmo.ReadIntervalTimeout = MAXDWORD
    tmo.ReadTotalTimeoutMultiplier = MAXDWORD
    tmo.ReadTotalTimeoutConstant = 50
    tmo.WriteTotalTimeoutConstant = 2000
    SetCommTimeouts(h, @tmo)
    EscapeCommFunction(h, SETDTR)
    PurgeComm(h, PURGE_RXCLEAR Or PURGE_TXCLEAR)
    Dim riga As String
    Dim pronto As Boolean = False
    For prova As Long = 0 To 2
        LaScrivi(h, Chr(10) & "ID" & Chr(10))
        Dim inizio As Double = Timer()
        Do While Timer() - inizio < 1.5
            If LaLeggiRiga(h, riga, 1500) = False Then
                Exit Do
            End If
            If Left(riga, 8) = "RATIO-LA" Then
                pronto = True
                Exit Do
            End If
        Loop
        If pronto OrElse laFermare Then
            Exit For
        End If
    Next
    If pronto = False Then
        CloseHandle(h)
        If laFermare = False Then
            laErrore = TX("la.e_firmware", "Sulla porta") & " " & laPorta & " " & TX("la.e_firmware2", "non risponde il firmware dell'analizzatore: premi Programma il Pico per caricarlo.")
        End If
        PostMessage(hSim, LA_MSG_FINE, 0, 0)
        Exit Sub
    End If
    Dim campi() As String
    Dim nc As Long = DividiCampi(riga, " ", campi())
    Dim chip As String = IIf(nc > 2, campi(2), "")
    Dim maschera As Long = 0
    Dim valore As Long = 0
    For i As Long = 0 To 15
        Dim c As String = Mid(laPattern, 16 - i, 1)
        If c = "0" OrElse c = "1" Then
            maschera Or= (1 Shl i)
            If c = "1" Then
                valore Or= (1 Shl i)
            End If
        End If
    Next
    Dim pre As Long = CLng(CDbl(laCampioni) * laPre / 100)
    Dim cmd As String = "CATTURA " & LTrim(Str(laFreq)) & " " & LTrim(Str(laCanali)) & " " & LTrim(Str(laCampioni)) & " " & LTrim(Str(pre)) & " " & _
                        LTrim(Str(laTrig)) & " " & LTrim(Str(laPin)) & " " & LCase(Hex(maschera)) & " " & LCase(Hex(valore)) & Chr(10)
    LaScrivi(h, cmd)
    If LaLeggiRiga(h, riga, 3000) = False OrElse Left(riga, 2) <> "OK" Then
        CloseHandle(h)
        laErrore = TX("la.e_risposta", "Il Pico non ha accettato il comando:") & " " & riga
        PostMessage(hSim, LA_MSG_FINE, 0, 0)
        Exit Sub
    End If
    nc = DividiCampi(riga, " ", campi())
    laFreqReale = IIf(nc > 1, Val(campi(1)), laFreq)
    Dim tCampioni As Long = IIf(nc > 2, ValInt(campi(2)), laCampioni)
    LaImpostaStato(chip & ": " & IIf(laTrig = 0, TX("la.s_cattura", "acquisizione in corso..."), TX("la.s_attesa", "in attesa del trigger...")) & "  " & _
                   LTrim(Str(tCampioni)) & " " & TX("la.s_campioni", "campioni a") & " " & LaTestoFreq(laFreqReale))
    Dim fermoInviato As Boolean = False
    Do
        Dim ok As Boolean = LaLeggiRiga(h, riga, 250)
        If ok AndAlso Left(riga, 4) = "FINE" Then
            Exit Do
        End If
        If laFermare AndAlso fermoInviato = False Then
            fermoInviato = True
            laFermare = False
            LaScrivi(h, "STOP" & Chr(10))
        End If
        If ok = False AndAlso fermoInviato AndAlso laFermare Then
            CloseHandle(h)
            laErrore = TX("la.e_fermo", "Il Pico non risponde al comando di arresto.")
            PostMessage(hSim, LA_MSG_FINE, 0, 0)
            Exit Sub
        End If
    Loop
    nc = DividiCampi(riga, " ", campi())
    Dim n As Long = IIf(nc > 1, ValInt(campi(1)), 0)
    laTrigPos = IIf(nc > 2, ValInt(campi(2)), -1)
    laDim = IIf(nc > 3, ValInt(campi(3)), 1)
    Dim totale As Long = n * laDim
    Dim dati As String = Space(totale)
    Dim ricevuti As Long = 0
    Dim ultimo As Double = Timer()
    LaImpostaStato(TX("la.s_ricevo", "Ricevo i dati dal Pico..."))
    Do While ricevuti < totale
        Dim letti As DWORD = 0
        If ReadFile(h, StrPtr(dati) + ricevuti, totale - ricevuti, @letti, NULL) = 0 Then
            Exit Do
        End If
        If letti > 0 Then
            ricevuti += letti
            ultimo = Timer()
        ElseIf Timer() - ultimo > 3 Then
            Exit Do
        End If
    Loop
    CloseHandle(h)
    If ricevuti < totale Then
        laErrore = TX("la.e_dati", "Dati incompleti dal Pico:") & " " & LTrim(Str(ricevuti)) & " / " & LTrim(Str(totale)) & " byte"
        n = ricevuti \ IIf(laDim > 0, laDim, 1)
    End If
    laDati = Left(dati, n * laDim)
    laN = n
    PostMessage(hSim, LA_MSG_FINE, 0, 0)
End Sub

Function LaLeggiImpostazioni() As Boolean
    Dim combo As HWND = GetDlgItem(hSim, IDC_LA_PORTA)
    Dim i As Long = SendMessage(combo, CB_GETCURSEL, 0, 0)
    If i < 0 Then
        MessaggioVoce(hSim, TX("la.e_nessuna_porta", "Nessuna porta seriale: collega il Pico e premi Aggiorna."), NOME_APP, MB_ICONINFORMATION)
        Return False
    End If
    Dim lun As Long = SendMessage(combo, CB_GETLBTEXTLEN, i, 0)
    Dim t As String = Space(lun + 1)
    SendMessage(combo, CB_GETLBTEXT, i, Cast(LPARAM, StrPtr(t)))
    laPorta = Trim(Left(t, lun))
    If InStr(laPorta, " ") > 0 Then
        laPorta = Left(laPorta, InStr(laPorta, " ") - 1)
    End If
    Dim fv() As Long
    LaFrequenze(fv())
    Dim kf As Long = SendMessage(GetDlgItem(hSim, IDC_LA_FREQ), CB_GETCURSEL, 0, 0)
    If kf >= 0 AndAlso kf <= UBound(fv) Then
        laFreq = fv(kf)
    End If
    laCanali = IIf(SendMessage(GetDlgItem(hSim, IDC_LA_CANALI), CB_GETCURSEL, 0, 0) = 0, 8, 16)
    Dim tn As String = Space(32)
    GetWindowText(GetDlgItem(hSim, IDC_LA_CAMPIONI), StrPtr(tn), 31)
    laCampioni = ValInt(Trim(tn, Any " " & Chr(0)))
    If laCampioni < 100 Then
        laCampioni = 100
    End If
    Dim limite As Long = IIf(laCanali = 8, 458752, 229376)
    If laCampioni > limite Then
        laCampioni = limite
    End If
    Dim pre(0 To 5) As Long = {0, 10, 25, 50, 75, 90}
    Dim kp As Long = SendMessage(GetDlgItem(hSim, IDC_LA_PRE), CB_GETCURSEL, 0, 0)
    laPre = IIf(kp >= 0 AndAlso kp <= 5, pre(kp), 10)
    laTrig = SendMessage(GetDlgItem(hSim, IDC_LA_TRIG), CB_GETCURSEL, 0, 0)
    laPin = SendMessage(GetDlgItem(hSim, IDC_LA_PIN), CB_GETCURSEL, 0, 0)
    If laPin >= laCanali Then
        laPin = 0
    End If
    Dim tp As String = Space(64)
    GetWindowText(GetDlgItem(hSim, IDC_LA_PATTERN), StrPtr(tp), 63)
    tp = UCase(Trim(tp, Any " " & Chr(0)))
    If laTrig = 3 Then
        Dim buono As Boolean = CBool(Len(tp) = 16)
        For k As Long = 1 To Len(tp)
            If InStr("01X", Mid(tp, k, 1)) = 0 Then
                buono = False
            End If
        Next
        If buono = False Then
            MessaggioVoce(hSim, TX("la.e_pattern", "La combinazione deve avere 16 caratteri (da GP15 a GP0), ognuno 0, 1 oppure X (indifferente)."), NOME_APP, MB_ICONINFORMATION)
            Return False
        End If
    End If
    If Len(tp) = 16 Then
        laPattern = tp
    End If
    SalvaImpostazioniLa()
    Return True
End Function

Sub SalvaImpostazioniLa()
    ScriviIni("Analizzatore", "porta", laPorta)
    ScriviIni("Analizzatore", "frequenza", Str(laFreq))
    ScriviIni("Analizzatore", "canali", Str(laCanali))
    ScriviIni("Analizzatore", "campioni", Str(laCampioni))
    ScriviIni("Analizzatore", "pre", Str(laPre))
    ScriviIni("Analizzatore", "trigger", Str(laTrig))
    ScriviIni("Analizzatore", "pin", Str(laPin))
    ScriviIni("Analizzatore", "combinazione", laPattern)
End Sub

Sub CaricaImpostazioniLa()
    If Len(laPattern) <> 16 Then
        laPattern = "XXXXXXXXXXXXXXXX"
    End If
    laPorta = Trim(LeggiIni("Analizzatore", "porta"))
    Dim v As Long = ValInt(LeggiIni("Analizzatore", "frequenza"))
    If v >= 2000 AndAlso v <= 100000000 Then
        laFreq = v
    End If
    v = ValInt(LeggiIni("Analizzatore", "canali"))
    If v = 8 OrElse v = 16 Then
        laCanali = v
    End If
    v = ValInt(LeggiIni("Analizzatore", "campioni"))
    If v >= 100 Then
        laCampioni = v
    End If
    Dim t As String = LeggiIni("Analizzatore", "pre")
    If t <> "" Then
        laPre = ValInt(t)
    End If
    t = LeggiIni("Analizzatore", "trigger")
    If t <> "" Then
        laTrig = ValInt(t)
        If laTrig < 0 OrElse laTrig > 3 Then
            laTrig = 1
        End If
    End If
    laPin = ValInt(LeggiIni("Analizzatore", "pin"))
    If laPin < 0 OrElse laPin > 15 Then
        laPin = 0
    End If
    t = UCase(Trim(LeggiIni("Analizzatore", "combinazione")))
    If Len(t) = 16 Then
        laPattern = t
    End If
End Sub

Sub LaAvvia()
    If laInCorso Then
        laFermare = True
        LaImpostaStato(TX("la.s_fermo", "Arresto dell'acquisizione..."))
        Exit Sub
    End If
    If LaLeggiImpostazioni() = False Then
        Exit Sub
    End If
    If laMutex = NULL Then
        laMutex = MutexCreate()
    End If
    laFermare = False
    laInCorso = True
    LaAggiornaAbilitati()
    LaImpostaStato(TX("la.s_collego", "Collegamento con il Pico su") & " " & laPorta & "...")
    laThread = ThreadCreate(@LaLavoro)
    If laThread = 0 Then
        laInCorso = False
        LaAggiornaAbilitati()
    End If
End Sub

Sub LaDatiArrivati()
    If laThread <> 0 Then
        ThreadWait(laThread)
        laThread = 0
    End If
    laInCorso = False
    LaAggiornaAbilitati()
    If laN > 0 AndAlso smH <> NULL AndAlso rsfCattura <> 0 Then
        rsfCattura(smH, Cast(UByte Ptr, StrPtr(laDati)), laN, laDim, laFreqReale)
        smCanN = 0
        For p As Long = 0 To laDim * 8 - 1
            SimAggiungiCanale(p)
        Next
        Dim durata As LongInt = CLngInt(laN * 1e9 / laFreqReale)
        Dim larghezza As Long = SimLarghezzaOnde()
        smModo = SM_FERMO
        smScala = IIf(larghezza > 0, durata / larghezza, 1)
        If smScala <= 0 Then
            smScala = 1
        End If
        smVistaFine = durata
        smCurA = -1
        smCurB = -1
        If laTrigPos >= 0 Then
            smCurA = CLngInt(laTrigPos * 1e9 / laFreqReale)
        End If
        SdRiparti()
        SimRiempiCombo()
        SimAggiornaPannelli(True)
        SimAggiornaVista()
        InvalidateRect(hSimOnde, NULL, FALSE)
    End If
    Dim t As String
    If laErrore <> "" Then
        t = laErrore
    ElseIf laN > 0 Then
        t = LTrim(Str(laN)) & " " & TX("la.s_campioni", "campioni a") & " " & LaTestoFreq(laFreqReale) & " (" & SimTempo(laN / laFreqReale) & ")"
        If laTrigPos >= 0 Then
            t &= "   " & TX("la.s_trigger", "trigger sul cursore A, al campione") & " " & LTrim(Str(laTrigPos))
        ElseIf laTrig > 0 Then
            t &= "   " & TX("la.s_senza_trigger", "arrestata prima del trigger")
        End If
    Else
        t = TX("la.s_vuota", "Nessun dato ricevuto.")
    End If
    laStatoTesto = t
    LaMostraStato()
End Sub

Function LaUnitaBootsel(ByRef famiglia As String) As String
    Dim unita As DWORD = GetLogicalDrives()
    For i As Long = 2 To 25
        If (unita And (1 Shl i)) <> 0 Then
            Dim f As String = Chr(65 + i) & ":\INFO_UF2.TXT"
            If FileExists(f) Then
                Dim testo As String = LeggiFileTesto(f)
                famiglia = IIf(InStr(UCase(testo), "RP2350") > 0, "rp2350", "rp2040")
                Return Chr(65 + i) & ":"
            End If
        End If
    Next
    Return ""
End Function

Sub LaProgramma()
    Dim famiglia As String
    Dim unita As String = LaUnitaBootsel(famiglia)
    If unita = "" Then
        Dim combo As HWND = GetDlgItem(hSim, IDC_LA_PORTA)
        Dim i As Long = SendMessage(combo, CB_GETCURSEL, 0, 0)
        If i >= 0 Then
            Dim lun As Long = SendMessage(combo, CB_GETLBTEXTLEN, i, 0)
            Dim t As String = Space(lun + 1)
            SendMessage(combo, CB_GETLBTEXT, i, Cast(LPARAM, StrPtr(t)))
            Dim porta As String = Trim(Left(t, lun))
            If InStr(porta, " ") > 0 Then
                porta = Left(porta, InStr(porta, " ") - 1)
            End If
            laStatoTesto = TX("la.s_reset", "Riavvio del Pico in modo BOOTSEL (porta a 1200 baud)...")
            LaMostraStato()
            Dim h As HANDLE = ApriSeriale(porta, 1200)
            If h <> INVALID_HANDLE_VALUE Then
                EscapeCommFunction(h, CLRDTR)
                Sleep(200)
                CloseHandle(h)
            End If
            Dim inizio As Double = Timer()
            Do While Timer() - inizio < 8
                Sleep(250)
                unita = LaUnitaBootsel(famiglia)
                If unita <> "" Then
                    Sleep(700)
                    Exit Do
                End If
            Loop
        End If
    End If
    If unita = "" Then
        laStatoTesto = ""
        LaMostraStato()
        MessaggioVoce(hSim, TX("la.e_bootsel", "Non trovo il Pico in modo BOOTSEL. Scollegalo, tieni premuto il pulsante BOOTSEL mentre lo ricolleghi e premi di nuovo Programma il Pico."), _
                      NOME_APP, MB_ICONINFORMATION)
        Exit Sub
    End If
    Dim sorgente As String = ExePath() & "\firmware\ratio_la_" & famiglia & ".uf2"
    If FileExists(sorgente) = 0 Then
        MessaggioVoce(hSim, TX("la.e_uf2", "Manca il firmware dell'analizzatore:") & NL() & sorgente, NOME_APP, MB_ICONWARNING)
        Exit Sub
    End If
    Dim destinazione As String = unita & "\ratio_la.uf2"
    If CopyFile(StrPtr(sorgente), StrPtr(destinazione), FALSE) = 0 Then
        MessaggioVoce(hSim, TX("la.e_copia", "Non riesco a copiare il firmware sull'unità del Pico:") & " " & unita, NOME_APP, MB_ICONWARNING)
        Exit Sub
    End If
    laStatoTesto = TX("la.s_programmato", "Firmware dell'analizzatore scritto sul") & " " & UCase(famiglia) & ". " & _
                   TX("la.s_programmato2", "Il Pico si riavvia: dopo qualche secondo premi Aggiorna e scegli la nuova porta.")
    LaMostraStato()
End Sub

Function LaComando(ByVal id As Long, ByVal notifica As Long) As Boolean
    Select Case id
        Case IDC_SM_AVVIA
            LaAvvia()
            Return True
        Case IDC_LA_AGGIORNA
            LaRiempiPorte()
            Return True
        Case IDC_LA_TRIG
            If notifica = CBN_SELCHANGE Then
                LaAggiornaAbilitati()
            End If
            Return True
        Case IDC_LA_PROGRAMMA
            If laInCorso = False Then
                LaProgramma()
            End If
            Return True
        Case IDC_LA_PORTA, IDC_LA_FREQ, IDC_LA_CANALI, IDC_LA_CAMPIONI, IDC_LA_PRE, IDC_LA_PIN, IDC_LA_PATTERN
            Return True
    End Select
    Return False
End Function

Sub ComandoAnalizzatoreReale()
    If SimCaricaDll() = False OrElse rsfCattura = 0 Then
        MessaggioVoce(hFinestra, TX("sim.manca_dll", "Non trovo ratiosim.dll nella cartella del programma: reinstalla Ratio."), NOME_APP, MB_ICONWARNING)
        Exit Sub
    End If
    If hSim <> NULL Then
        If smReale Then
            SetForegroundWindow(hSim)
            Exit Sub
        End If
        SendMessage(hSim, WM_CLOSE, 0, 0)
    End If
    If laMutex = NULL Then
        laMutex = MutexCreate()
    End If
    CaricaImpostazioniLa()
    Dim nomeM As String = "cattura"
    smH = rsfCrea(StrPtr(nomeM), 1000000000, 3300)
    If smH = NULL Then
        MessaggioVoce(hFinestra, TX("sim.manca_dll", "Non trovo ratiosim.dll nella cartella del programma: reinstalla Ratio."), NOME_APP, MB_ICONWARNING)
        Exit Sub
    End If
    smReale = True
    smRp = True
    smChipRp = ""
    smNGpioRp = 30
    smMcu = "rp2040"
    smFreq = 1000000000
    smSchedaId = ""
    smVistaScheda = False
    SimDatiMcu("rp2040", "")
    SimCaricaSchema()
    smCN = 0
    smSchemaDi = ""
    If smCanN = 0 Then
        For p As Long = 0 To laCanali - 1
            SimAggiungiCanale(p)
        Next
    End If
    smInCorsa = False
    smModo = SM_FERMO
    smScala = 0
    smCurA = -1
    smCurB = -1
    smVistaFine = 0
    SdRiparti()
    Dim mi As MONITORINFO
    mi.cbSize = SizeOf(MONITORINFO)
    GetMonitorInfo(MonitorFromWindow(hFinestra, MONITOR_DEFAULTTOPRIMARY), @mi)
    Dim area As RECT = mi.rcWork
    Dim larghezza As Long = (area.right - area.left) * 94 \ 100
    Dim altezza As Long = (area.bottom - area.top) * 94 \ 100
    Dim x As Long = area.left + ((area.right - area.left) - larghezza) \ 2
    Dim y As Long = area.top + ((area.bottom - area.top) - altezza) \ 2
    Dim titolo As String = TX("la.titolo", "Analizzatore logico con Raspberry Pi Pico (RP2040 o RP2350)")
    If CreateWindowEx(0, @classeSim, StrPtr(titolo), WS_OVERLAPPEDWINDOW, x, y, larghezza, altezza, hFinestra, NULL, hIst, NULL) = NULL Then
        smReale = False
        Exit Sub
    End If
    RipristinaPosizioneFinestra(hSim, "analizzatore", False)
    ShowWindow(hSim, SW_SHOWNORMAL)
    AssicuraVisibile(hSim)
    SimRiempiCombo()
    SimAggiornaPannelli(True)
    SimAggiornaVista()
End Sub

Sub LaChiudi()
    If laInCorso Then
        laFermare = True
        If laThread <> 0 Then
            ThreadWait(laThread)
            laThread = 0
        End If
        laInCorso = False
    End If
    If smH <> NULL Then
        rsfLibera(smH)
        smH = NULL
    End If
    smReale = False
    smSchemaDi = ""
    smCN = 0
    smCanN = 0
End Sub
