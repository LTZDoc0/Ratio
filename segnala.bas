
Const SEG_EMAIL = "land.of.peace.of.mind@gmail.com"
Const IDC_SEG_FARE = 7801
Const IDC_SEG_SUCCESSO = 7802
Const IDC_SEG_ATTESO = 7803
Const IDC_SEG_SORGENTI = 7804

Dim Shared hSegnala As HWND
Dim Shared segOk As Boolean
Dim Shared segFare As String
Dim Shared segSuccesso As String
Dim Shared segAtteso As String
Dim Shared segSorgenti As Boolean

Function SegAnonimo(ByRef t As String) As String
    Dim r As String = t
    Dim u As String = Environ("USERPROFILE")
    If u <> "" Then
        r = SostituisciTesto(r, u, "%USERPROFILE%")
        r = SostituisciTesto(r, SostituisciTesto(u, "\", "/"), "%USERPROFILE%")
    End If
    Dim nome As String = Environ("USERNAME")
    If Len(nome) >= 3 Then
        r = SostituisciTesto(r, nome, "%USERNAME%")
    End If
    Return r
End Function

Function SegRegistro(ByVal radice As HKEY, ByRef chiave As String, ByRef valore As String) As String
    Dim h As HKEY
    If RegOpenKeyEx(radice, StrPtr(chiave), 0, KEY_READ, @h) <> ERROR_SUCCESS Then
        Return ""
    End If
    Dim buf As ZString * 512
    Dim dimensione As DWORD = 511
    Dim tipo As DWORD
    Dim r As String = ""
    If RegQueryValueEx(h, StrPtr(valore), NULL, @tipo, Cast(LPBYTE, @buf), @dimensione) = ERROR_SUCCESS Then
        r = buf
    End If
    RegCloseKey(h)
    Return r
End Function

Function SegPorte() As String
    Dim h As HKEY
    If RegOpenKeyEx(HKEY_LOCAL_MACHINE, "HARDWARE\DEVICEMAP\SERIALCOMM", 0, KEY_READ, @h) <> ERROR_SUCCESS Then
        Return "-"
    End If
    Dim r As String = ""
    For k As Long = 0 To 63
        Dim nome As ZString * 256
        Dim valore As ZString * 64
        Dim ln As DWORD = 255
        Dim lv As DWORD = 63
        Dim tipo As DWORD
        If RegEnumValue(h, k, @nome, @ln, NULL, @tipo, Cast(LPBYTE, @valore), @lv) <> ERROR_SUCCESS Then
            Exit For
        End If
        r &= valore & " (" & nome & ")  "
    Next
    RegCloseKey(h)
    Return IIf(r = "", "-", r)
End Function

Function SegImmagine(ByRef percorso As String) As Boolean
    Dim rc As RECT
    GetWindowRect(hFinestra, @rc)
    Dim w As Long = rc.right - rc.left
    Dim h As Long = rc.bottom - rc.top
    If w <= 0 OrElse h <= 0 Then
        Return False
    End If
    Dim dcS As HDC = GetDC(NULL)
    Dim dc As HDC = CreateCompatibleDC(dcS)
    Dim bmp As HBITMAP = CreateCompatibleBitmap(dcS, w, h)
    Dim vecchia As HGDIOBJ = SelectObject(dc, bmp)
    BitBlt(dc, 0, 0, w, h, dcS, rc.left, rc.top, SRCCOPY)
    SelectObject(dc, vecchia)
    Dim bi As BITMAPINFOHEADER
    bi.biSize = SizeOf(BITMAPINFOHEADER)
    bi.biWidth = w
    bi.biHeight = h
    bi.biPlanes = 1
    bi.biBitCount = 24
    bi.biCompression = BI_RGB
    Dim riga As Long = ((w * 3 + 3) \ 4) * 4
    Dim dati As String = String(riga * h, 0)
    GetDIBits(dc, bmp, 0, h, StrPtr(dati), Cast(BITMAPINFO Ptr, @bi), DIB_RGB_COLORS)
    DeleteObject(bmp)
    DeleteDC(dc)
    ReleaseDC(NULL, dcS)
    Dim fh As BITMAPFILEHEADER
    fh.bfType = &h4D42
    fh.bfOffBits = SizeOf(BITMAPFILEHEADER) + SizeOf(BITMAPINFOHEADER)
    fh.bfSize = fh.bfOffBits + Len(dati)
    Dim testa As String = Space(SizeOf(BITMAPFILEHEADER) + SizeOf(BITMAPINFOHEADER))
    memcpy(StrPtr(testa), @fh, SizeOf(BITMAPFILEHEADER))
    memcpy(StrPtr(testa) + SizeOf(BITMAPFILEHEADER), @bi, SizeOf(BITMAPINFOHEADER))
    Return ScriviFileBinario(percorso, testa & dati)
End Function

Sub SegCopiaLog(ByRef origine As String, ByRef cartella As String, ByRef nome As String)
    Dim t As String
    If LeggiFileBinario(origine, t) Then
        If Len(t) > 3000000 Then
            t = Right(t, 3000000)
        End If
        ScriviFileBinario(cartella & "\" & nome, SegAnonimo(t))
    End If
End Sub

Function SegUrl(ByRef t As String) As String
    Dim u As String = ""
    For k As Long = 1 To Len(t)
        Dim c As Long = Asc(Mid(t, k, 1))
        If (c >= 48 AndAlso c <= 57) OrElse (c >= 65 AndAlso c <= 90) OrElse (c >= 97 AndAlso c <= 122) OrElse c = 45 OrElse c = 46 OrElse c = 95 Then
            u &= Chr(c)
        ElseIf c < 128 Then
            u &= "%" & Hex(c, 2)
        Else
            Dim w As Long = c
            Select Case c
                Case &h80
                    w = &h20AC
            End Select
            If w < &h800 Then
                u &= "%" & Hex(&hC0 Or (w Shr 6), 2) & "%" & Hex(&h80 Or (w And &h3F), 2)
            Else
                u &= "%" & Hex(&hE0 Or (w Shr 12), 2) & "%" & Hex(&h80 Or ((w Shr 6) And &h3F), 2) & "%" & Hex(&h80 Or (w And &h3F), 2)
            End If
        End If
    Next
    Return u
End Function

Sub SegPrepara()
    Dim st As SYSTEMTIME
    GetLocalTime(@st)
    Dim marca As String = Right("000" & st.wYear, 4) & Right("0" & st.wMonth, 2) & Right("0" & st.wDay, 2) & "_" & Right("0" & st.wHour, 2) & Right("0" & st.wMinute, 2) & Right("0" & st.wSecond, 2)
    Dim radiceSeg As String = Environ("USERPROFILE") & "\Documents\Ratio_segnalazioni"
    CreaCartelleRatio(radiceSeg)
    Dim cartella As String = radiceSeg & "\segnalazione_" & marca
    CreaCartelleRatio(cartella)
    Dim a_capo As String = Chr(13, 10)
    Dim r As String = "Ratio Development System " & VERSIONE_PROGRAMMA & IIf(ratioPortable, " portable", "") & "  (" & DATA_RILASCIO & ")" & a_capo
    r &= "Windows: " & SegRegistro(HKEY_LOCAL_MACHINE, "SOFTWARE\Microsoft\Windows NT\CurrentVersion", "ProductName") & " " & _
         SegRegistro(HKEY_LOCAL_MACHINE, "SOFTWARE\Microsoft\Windows NT\CurrentVersion", "DisplayVersion") & " build " & _
         SegRegistro(HKEY_LOCAL_MACHINE, "SOFTWARE\Microsoft\Windows NT\CurrentVersion", "CurrentBuild") & a_capo
    r &= "Data: " & Date & " " & Time & a_capo
    r &= "Progetto: " & nomeFile & a_capo
    r &= "Tipo di progetto: " & TipoTestoProgetto() & a_capo
    r &= "Scheda (arduino-cli): " & schedaFqbn & a_capo
    If ProgettoStm() Then
        LeggiConfigStm()
        r &= "STM32: " & stmMcu & "  programmatore " & StmNomeProg(stmProg) & "  ottimizzazione -O" & stmOttim & a_capo
    End If
    If ProgettoMicroPython() Then
        r &= "MicroPython: " & mpyScheda & a_capo
    End If
    r &= "Porte seriali: " & SegPorte() & a_capo
    r &= "Cartella di compilazione: " & CartellaCompilaPico() & a_capo & a_capo
    r &= "=== Cosa stavo facendo ===" & a_capo & segFare & a_capo & a_capo
    r &= "=== Cosa e' successo ===" & a_capo & segSuccesso & a_capo & a_capo
    r &= "=== Cosa mi aspettavo ===" & a_capo & segAtteso & a_capo
    r = SegAnonimo(r)
    ScriviFileBinario(cartella & "\segnalazione.txt", r)
    SegCopiaLog(PercorsoLog(), cartella, "ultima_compilazione.log")
    SegCopiaLog(CartellaCompilaPico() & "\debug_gdb.log", cartella, "debug_gdb.log")
    SegCopiaLog(PercorsoLogClangd(), cartella, "analisi_codice.log")
    UpdateWindow(hFinestra)
    Sleep(250)
    SegImmagine(cartella & "\finestra_ratio.bmp")
    If segSorgenti AndAlso CartellaProgetto() <> "" Then
        Dim nomeF As String = Dir(CartellaProgetto() & "\*.*")
        CreaCartelleRatio(cartella & "\sorgenti")
        Do While nomeF <> ""
            Dim est As String = LCase(Mid(nomeF, InStrRev(nomeF, ".") + 1))
            If InStr("|c|cpp|h|hpp|ino|py|bas|s|ld|ini|txt|", "|" & est & "|") > 0 AndAlso FileLen(CartellaProgetto() & "\" & nomeF) < 2000000 Then
                Dim t As String
                If LeggiFileBinario(CartellaProgetto() & "\" & nomeF, t) Then
                    ScriviFileBinario(cartella & "\sorgenti\" & nomeF, t)
                End If
            End If
            nomeF = Dir()
        Loop
    End If
    Dim zip As String = radiceSeg & "\Ratio_segnalazione_" & marca & ".zip"
    If ScriviZipRatio(zip, "segnalazione Ratio " & VERSIONE_PROGRAMMA & a_capo, cartella) = False Then
        zip = cartella
    End If
    Dim corpo As String = "Ciao, ti mando una segnalazione su Ratio " & VERSIONE_PROGRAMMA & "." & a_capo & a_capo & _
                          "Cosa stavo facendo: " & Left(segFare, 300) & a_capo & a_capo & _
                          "Cosa e' successo: " & Left(segSuccesso, 400) & a_capo & a_capo & _
                          "Cosa mi aspettavo: " & Left(segAtteso, 200) & a_capo & a_capo & _
                          "Allego il file " & SoloNomeFile(zip) & " preparato da Ratio."
    Dim oggetto As String = "Ratio " & VERSIONE_PROGRAMMA & " - segnalazione " & marca
    Dim url As String = "mailto:" & SEG_EMAIL & "?subject=" & SegUrl(oggetto) & "&body=" & SegUrl(SegAnonimo(corpo))
    Dim esito As INT_PTR = Cast(INT_PTR, ShellExecute(hFinestra, "open", StrPtr(url), NULL, NULL, SW_SHOWNORMAL))
    Dim selezione As String = "/select,""" & zip & """"
    ShellExecute(NULL, "open", "explorer.exe", StrPtr(selezione), NULL, SW_SHOWNORMAL)
    If esito > 32 Then
        MessaggioVoce(hFinestra, TX("seg.fatto", "Ho aperto una nuova email già indirizzata e scritta, e la cartella con il file da allegare:") & NL() & NL() & zip & NL() & NL() & _
                      TX("seg.trascina", "Trascina il file nell'email e premi Invia. Grazie!"), TX("seg.titolo", "Segnala un problema"), MB_ICONINFORMATION)
    Else
        MessaggioVoce(hFinestra, TX("seg.no_posta", "Su questo PC non c'è un programma di posta. Manda il file con la tua posta (anche dal sito web) a:") & NL() & NL() & SEG_EMAIL & NL() & NL() & _
                      TX("seg.file", "File da allegare:") & NL() & zip, TX("seg.titolo", "Segnala un problema"), MB_ICONINFORMATION)
    End If
End Sub

Function WndProcSegnala(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_COMMAND
            Select Case LOWORD(wParam)
                Case IDOK
                    segFare = TestoControlloIntero(GetDlgItem(hWin, IDC_SEG_FARE))
                    segSuccesso = TestoControlloIntero(GetDlgItem(hWin, IDC_SEG_SUCCESSO))
                    segAtteso = TestoControlloIntero(GetDlgItem(hWin, IDC_SEG_ATTESO))
                    segSorgenti = CBool(IsDlgButtonChecked(hWin, IDC_SEG_SORGENTI) = BST_CHECKED)
                    If Trim(segSuccesso) = "" Then
                        MessaggioVoce(hWin, TX("seg.vuoto", "Scrivi almeno cosa è successo."), TX("seg.titolo", "Segnala un problema"), MB_ICONINFORMATION)
                        Return 0
                    End If
                    segOk = True
                    ChiudiModale(hWin)
                Case IDCANCEL
                    ChiudiModale(hWin)
            End Select
            Return 0
        Case WM_CLOSE
            ChiudiModale(hWin)
            Return 0
        Case WM_DESTROY
            hSegnala = NULL
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Sub ComandoSegnala()
    Static classe As ZString * 20 = "RatioSegnala"
    Static fatta As Boolean
    If fatta = False Then
        Dim wc As WNDCLASSEX
        wc.cbSize = SizeOf(WNDCLASSEX)
        wc.lpfnWndProc = @WndProcSegnala
        wc.hInstance = hIst
        wc.hCursor = LoadCursor(NULL, IDC_ARROW)
        wc.hbrBackground = Cast(HBRUSH, COLOR_BTNFACE + 1)
        wc.lpszClassName = @classe
        RegisterClassEx(@wc)
        fatta = True
    End If
    Dim stile As DWORD = WS_POPUP Or WS_CAPTION Or WS_SYSMENU
    Dim rc As RECT
    rc.right = 700
    rc.bottom = 600
    AdjustWindowRectEx(@rc, stile, FALSE, WS_EX_DLGMODALFRAME Or WS_EX_CONTROLPARENT)
    Dim rm As RECT
    GetWindowRect(hFinestra, @rm)
    Dim larghezza As Long = rc.right - rc.left
    Dim altezza As Long = rc.bottom - rc.top
    Dim x As Long = rm.left + ((rm.right - rm.left) - larghezza) \ 2
    Dim y As Long = rm.top + ((rm.bottom - rm.top) - altezza) \ 2
    Dim titolo As String = TX("seg.titolo", "Segnala un problema")
    hSegnala = CreateWindowEx(WS_EX_DLGMODALFRAME Or WS_EX_CONTROLPARENT, @classe, StrPtr(titolo), stile, IIf(x < 0, 0, x), IIf(y < 0, 0, y), larghezza, altezza, hFinestra, NULL, hIst, NULL)
    If hSegnala = NULL Then
        Exit Sub
    End If
    hGenitoreControlli = hSegnala
    CreaControllo("STATIC", TX("seg.intro", "Ratio prepara un file zip con i registri, la situazione del PC e un'immagine della finestra (il tuo nome utente viene tolto), poi apre un'email per mandarlo all'autore."), SS_LEFT, 16, 12, 668, 36, -1)
    CreaControllo("STATIC", TX("seg.d_fare", "Cosa stavi facendo:"), SS_LEFT, 16, 56, 668, 20, -1)
    CreaControllo("EDIT", "", ES_MULTILINE Or ES_AUTOVSCROLL Or ES_WANTRETURN Or WS_TABSTOP, 16, 78, 668, 110, IDC_SEG_FARE, WS_EX_CLIENTEDGE)
    CreaControllo("STATIC", TX("seg.d_successo", "Cosa è successo (messaggi, comportamento):"), SS_LEFT, 16, 198, 668, 20, -1)
    CreaControllo("EDIT", "", ES_MULTILINE Or ES_AUTOVSCROLL Or ES_WANTRETURN Or WS_TABSTOP, 16, 220, 668, 130, IDC_SEG_SUCCESSO, WS_EX_CLIENTEDGE)
    CreaControllo("STATIC", TX("seg.d_atteso", "Cosa ti aspettavi:"), SS_LEFT, 16, 360, 668, 20, -1)
    CreaControllo("EDIT", "", ES_MULTILINE Or ES_AUTOVSCROLL Or ES_WANTRETURN Or WS_TABSTOP, 16, 382, 668, 100, IDC_SEG_ATTESO, WS_EX_CLIENTEDGE)
    CreaControllo("BUTTON", TX("seg.sorgenti", "Allega anche i file del progetto (sorgenti e impostazioni)"), BS_AUTOCHECKBOX Or WS_TABSTOP, 16, 494, 668, 24, IDC_SEG_SORGENTI)
    CreaControllo("BUTTON", TX("seg.invia", "Prepara e invia"), BS_DEFPUSHBUTTON Or WS_TABSTOP, 430, 550, 140, 32, IDOK)
    CreaControllo("BUTTON", TX("ui.annulla", "Annulla"), BS_PUSHBUTTON Or WS_TABSTOP, 580, 550, 104, 32, IDCANCEL)
    hGenitoreControlli = hFinestra
    segOk = False
    EnableWindow(hFinestra, FALSE)
    ShowWindow(hSegnala, SW_SHOW)
    SetFocus(GetDlgItem(hSegnala, IDC_SEG_FARE))
    Dim m As MSG
    Do While hSegnala <> NULL
        If GetMessage(@m, NULL, 0, 0) <= 0 Then
            Exit Do
        End If
        If IsDialogMessage(hSegnala, @m) = 0 Then
            TranslateMessage(@m)
            DispatchMessage(@m)
        End If
    Loop
    EnableWindow(hFinestra, TRUE)
    SetForegroundWindow(hFinestra)
    If segOk Then
        ScriviStato(TX("seg.preparo", "Preparo la segnalazione..."))
        SegPrepara()
        ScriviStato(TX("seg.pronta", "Segnalazione pronta."))
    End If
End Sub
