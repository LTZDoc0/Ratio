
Dim Shared mpyCaricate As Boolean
Dim Shared mpyFam() As String
Dim Shared mpySerieV() As String
Dim Shared mpyMetodo() As String
Dim Shared mpyEst() As String
Dim Shared mpyOcd() As String

Dim Shared mpyThread As Any Ptr
Dim Shared mpyEsito As String
Dim Shared mpyRiuscito As Boolean
Dim Shared mpyAutorun As Boolean
Dim Shared mpyPorta As String
Dim Shared mpyHandle As HANDLE = INVALID_HANDLE_VALUE
Dim Shared mpyFileN As Long
Dim Shared mpyFileLocale() As String
Dim Shared mpyFileRemoto() As String
Dim Shared mpyFileTesto() As String
Dim Shared mpyResto As String
Dim Shared mpyErrFile As String
Dim Shared mpyErrRiga As Long
Dim Shared mpyTraceback As Boolean

Dim Shared mpyFwFile As String
Dim Shared mpyFwVersione As String
Dim Shared mpyFwScheda As String
Dim Shared mpyFwSenzaBootsel As Boolean

Dim Shared mpySimFase As Long
Dim Shared mpySimVisto As String
Dim Shared mpySimCoda() As String
Dim Shared mpySimCodaN As Long
Dim Shared mpySimCodaI As Long

Const MPY_ESEGUI = "_ratio_esegui.py"

Function ProgettoMicroPython() As Boolean
    Return CBool(LCase(Right(nomeFile, 3)) = ".py")
End Function

Function CartellaMpy() As String
    Return Environ("LOCALAPPDATA") & "\Ratio\micropython"
End Function

Function MpyCrossExe() As String
    Dim p As String = ExePath() & "\micropython\mpy-cross.exe"
    If FileExists(p) Then
        Return p
    End If
    Return ""
End Function

Sub MpyCaricaSchede()
    If mpyCaricate Then
        Exit Sub
    End If
    mpyCaricate = True
    mpyN = 0
    Dim testo As String = LeggiFileTesto(ExePath() & "\schede_db\micropython.txt")
    Dim righe() As String
    Dim n As Long = DividiRighe(testo, righe())
    For i As Long = 0 To n - 1
        Dim c() As String
        Dim k As Long = DividiCampi(Trim(righe(i), Any Chr(13) & " "), "|", c())
        If k >= 6 AndAlso Left(c(0), 1) <> "#" Then
            ReDim Preserve mpyId(0 To mpyN)
            ReDim Preserve mpyNomi(0 To mpyN)
            ReDim Preserve mpyFam(0 To mpyN)
            ReDim Preserve mpySerieV(0 To mpyN)
            ReDim Preserve mpyMetodo(0 To mpyN)
            ReDim Preserve mpyEst(0 To mpyN)
            ReDim Preserve mpyOcd(0 To mpyN)
            mpyId(mpyN) = c(0)
            mpyNomi(mpyN) = c(1)
            mpyFam(mpyN) = c(2)
            mpySerieV(mpyN) = c(3)
            mpyMetodo(mpyN) = c(4)
            mpyEst(mpyN) = c(5)
            mpyOcd(mpyN) = IIf(k >= 7, c(6), "")
            mpyN += 1
        End If
    Next
    If mpyN = 0 Then
        ReDim mpyId(0 To 0)
        ReDim mpyNomi(0 To 0)
        ReDim mpyFam(0 To 0)
        ReDim mpySerieV(0 To 0)
        ReDim mpyMetodo(0 To 0)
        ReDim mpyEst(0 To 0)
        ReDim mpyOcd(0 To 0)
        mpyId(0) = "RPI_PICO"
        mpyNomi(0) = "Raspberry Pi Pico"
        mpyFam(0) = "rp"
        mpySerieV(0) = "rp2040"
        mpyMetodo(0) = "uf2"
        mpyEst(0) = "uf2"
        mpyN = 1
    End If
End Sub

Function MpyIndice(ByRef id As String) As Long
    MpyCaricaSchede()
    For i As Long = 0 To mpyN - 1
        If UCase(mpyId(i)) = UCase(id) Then
            Return i
        End If
    Next
    Return -1
End Function

Function MpySchedaValida() As Long
    Dim i As Long = MpyIndice(mpyScheda)
    If i < 0 Then
        i = 0
        mpyScheda = mpyId(0)
    End If
    Return i
End Function

Function MpyNomeScheda(ByRef id As String) As String
    Dim i As Long = MpyIndice(id)
    Return IIf(i >= 0, mpyNomi(i), id)
End Function

Function MpyFamiglia(ByRef id As String) As String
    Dim i As Long = MpyIndice(id)
    Return IIf(i >= 0, mpyFam(i), "")
End Function

Function MpySerie(ByRef id As String) As String
    Dim i As Long = MpyIndice(id)
    Return IIf(i >= 0, mpySerieV(i), "")
End Function

Function MpyChipSim() As String
    If MpyFamiglia(mpyScheda) <> "rp" Then
        Return ""
    End If
    Return MpySerie(mpyScheda)
End Function

Function TestoNuovoMpy() As String
    Dim fam As String = MpyFamiglia(mpyScheda)
    Dim t As String = "# " & TX("mpy.nuovo_commento", "Programma MicroPython: lampeggia il LED della scheda") & NL()
    If fam = "stm32" Then
        t &= "import pyb" & NL() & "import time" & NL() & NL() & _
             "led = pyb.LED(1)" & NL() & NL() & _
             "while True:" & NL() & _
             "    led.toggle()" & NL() & _
             "    time.sleep_ms(500)" & NL()
    Else
        t &= "from machine import Pin" & NL() & "import time" & NL() & NL() & _
             "led = Pin(""LED"", Pin.OUT)" & NL() & NL() & _
             "while True:" & NL() & _
             "    led.toggle()" & NL() & _
             "    time.sleep_ms(500)" & NL()
    End If
    Return t
End Function

Function MpyTestoFile(ByRef percorso As String, ByRef testo As String) As Boolean
    Dim d As Long = DocPerPercorso(percorso)
    If d >= 0 Then
        testo = TestoDocumento(d)
        Return True
    End If
    Return LeggiFileBinario(percorso, testo)
End Function

Function MpyPreparaFile(ByRef errore As String) As Boolean
    errore = ""
    mpyFileN = 0
    Dim cartella As String = CartellaDelFile(nomeFile)
    Dim fd As WIN32_FIND_DATA
    Dim schema As String = cartella & "\*.py"
    Dim h As HANDLE = FindFirstFile(StrPtr(schema), @fd)
    Dim nomi() As String
    Dim nn As Long = 0
    If h <> INVALID_HANDLE_VALUE Then
        Do
            If (fd.dwFileAttributes And FILE_ATTRIBUTE_DIRECTORY) = 0 Then
                ReDim Preserve nomi(0 To nn)
                nomi(nn) = fd.cFileName
                nn += 1
            End If
        Loop While FindNextFile(h, @fd)
        FindClose(h)
    End If
    ReDim mpyFileLocale(0 To nn)
    ReDim mpyFileRemoto(0 To nn)
    ReDim mpyFileTesto(0 To nn)
    mpyFileLocale(0) = nomeFile
    mpyFileRemoto(0) = "main.py"
    If MpyTestoFile(nomeFile, mpyFileTesto(0)) = False Then
        errore = TX("mpy.e_leggi", "Non riesco a leggere il file:") & " " & nomeFile
        Return False
    End If
    mpyFileN = 1
    For i As Long = 0 To nn - 1
        Dim p As String = cartella & "\" & nomi(i)
        If LCase(p) <> LCase(nomeFile) AndAlso LCase(nomi(i)) <> "main.py" Then
            mpyFileLocale(mpyFileN) = p
            mpyFileRemoto(mpyFileN) = nomi(i)
            If MpyTestoFile(p, mpyFileTesto(mpyFileN)) = False Then
                errore = TX("mpy.e_leggi", "Non riesco a leggere il file:") & " " & p
                Return False
            End If
            mpyFileN += 1
        End If
    Next
    Return True
End Function

Function MpyFileLocaleDa(ByRef remoto As String) As String
    Dim r As String = LCase(remoto)
    If r = "<stdin>" OrElse r = "<string>" OrElse r = "main.py" OrElse r = LCase(MPY_ESEGUI) Then
        Return nomeFile
    End If
    Dim k As Long = InStrRev(r, "/")
    If k > 0 Then
        r = Mid(r, k + 1)
    End If
    For i As Long = 0 To mpyFileN - 1
        If LCase(mpyFileRemoto(i)) = r Then
            Return mpyFileLocale(i)
        End If
    Next
    Dim p As String = CartellaDelFile(nomeFile) & "\" & r
    If FileExists(p) Then
        Return p
    End If
    Return ""
End Function

Sub MpyAggiungiErrore(ByRef percorso As String, ByVal riga As Long, ByRef testo As String)
    Dim n As Long = numErrori
    ReDim Preserve errori(0 To n)
    errori(n).percorso = percorso
    errori(n).riga = IIf(riga >= 1, riga, 1)
    errori(n).colonna = 1
    errori(n).testo = testo
    errori(n).avviso = False
    numErrori = n + 1
End Sub

Function MpyVerifica() As Boolean
    Dim errore As String
    If MpyPreparaFile(errore) = False Then
        MessaggioVoce(hFinestra, StrPtr(errore), NOME_APP, MB_ICONERROR)
        Return False
    End If
    Dim exe As String = MpyCrossExe()
    PulisciErrori()
    numErrori = 0
    If exe = "" Then
        ScriviStato(TX("mpy.no_cross", "Manca micropython\mpy-cross.exe nella cartella di Ratio: la sintassi non viene controllata."))
        Return True
    End If
    Dim temp As String = Environ("TEMP") & "\ratio_mpy"
    MkDir(temp)
    For i As Long = 0 To mpyFileN - 1
        Dim f As String = temp & "\" & mpyFileRemoto(i)
        ScriviFileBinario(f, mpyFileTesto(i))
        Dim uscita As String
        Dim comando As String = """" & exe & """ -o """ & temp & "\verifica.mpy"" """ & f & """"
        Dim codice As Long = EseguiProcesso(comando, uscita)
        If codice <> 0 Then
            Dim righe() As String
            Dim n As Long = DividiRighe(uscita, righe())
            Dim riga As Long = 1
            Dim messaggio As String = ""
            For r As Long = 0 To n - 1
                Dim l As String = Trim(righe(r), Any Chr(13) & " ")
                Dim k As Long = InStr(l, ", line ")
                If Left(l, 6) = "File """ AndAlso k > 0 Then
                    riga = ValInt(Mid(l, k + 7))
                ElseIf InStr(l, "Error") > 0 AndAlso InStr(l, ":") > 0 Then
                    messaggio = l
                End If
            Next
            If messaggio = "" Then
                messaggio = Trim(uscita, Any Chr(13) & Chr(10) & " ")
            End If
            MpyAggiungiErrore(mpyFileLocale(i), riga, messaggio)
        End If
        Kill(f)
    Next
    SegnaErroriNellEditor()
    RiempiProblemi()
    If numErrori > 0 Then
        VaiAErrore(0)
        ScriviStato(TX("mpy.verifica_errori", "Verifica MicroPython: errori di sintassi") & " (" & numErrori & ")")
        Return False
    End If
    ScriviStato(TX("mpy.verifica_ok", "Verifica MicroPython: nessun errore di sintassi in") & " " & mpyFileN & " " & TX("mpy.file", "file"))
    Return True
End Function

Function MpyBytes(ByRef s As String) As String
    Dim r As String = "b'"
    For i As Long = 1 To Len(s)
        Dim c As Long = Asc(s, i)
        If c >= 32 AndAlso c < 127 AndAlso c <> 39 AndAlso c <> 92 Then
            r &= Chr(c)
        Else
            r &= "\x" & LCase(Hex(c, 2))
        End If
    Next
    Return r & "'"
End Function

Function MpyComandiScrivi(ByRef remoto As String, ByRef testo As String, pezzi() As String) As Long
    Dim n As Long = 0
    Dim posT As Long = 1
    Dim primo As Boolean = True
    Do
        Dim parte As String = Mid(testo, posT, 1024)
        Dim c As String = "f=open('" & remoto & "','" & IIf(primo, "wb", "ab") & "')" & Chr(10) & "f.write(" & MpyBytes(parte) & ")" & Chr(10) & "f.close()" & Chr(10)
        ReDim Preserve pezzi(0 To n)
        pezzi(n) = c
        n += 1
        primo = False
        posT += 1024
    Loop While posT <= Len(testo)
    Return n
End Function

Function MpyEntraRaw(ByVal h As HANDLE, ByRef ricevuto As String) As Boolean
    For tentativo As Long = 1 To 3
        ScriviSerialeMmb(h, Chr(13) & Chr(3) & Chr(3))
        Sleep(200, 1)
        LeggiSerialeMmb(h, 600, 200)
        PurgeComm(h, PURGE_RXCLEAR)
        ScriviSerialeMmb(h, Chr(1))
        Dim r As String = LeggiSerialeMmb(h, 2000, 300)
        ricevuto &= r
        If InStr(r, "raw REPL") > 0 AndAlso Right(r, 1) = ">" Then
            Return True
        End If
    Next
    Return False
End Function

Function MpyEseguiRaw(ByVal h As HANDLE, ByRef codice As String, ByRef uscita As String, ByRef errore As String, ByVal massimo As Long) As Boolean
    uscita = ""
    errore = ""
    ScriviSerialeMmb(h, codice)
    ScriviSerialeMmb(h, Chr(4))
    Dim ricevuto As String = ""
    Dim inizio As Double = Timer()
    Do
        ricevuto &= LeggiSerialeMmb(h, 200, 50)
        Dim k As Long = InStr(ricevuto, "OK")
        If k > 0 Then
            Dim dopo As String = Mid(ricevuto, k + 2)
            Dim f1 As Long = InStr(dopo, Chr(4))
            If f1 > 0 Then
                Dim f2 As Long = InStr(f1 + 1, dopo, Chr(4))
                If f2 > 0 AndAlso InStr(f2 + 1, dopo, ">") > 0 Then
                    uscita = Left(dopo, f1 - 1)
                    errore = Mid(dopo, f1 + 1, f2 - f1 - 1)
                    Return CBool(Trim(errore, Any Chr(13) & Chr(10) & " ") = "")
                End If
            End If
        ElseIf Len(ricevuto) > 0 AndAlso Left(LTrim(ricevuto, Any Chr(13) & Chr(10)), 1) = "R" Then
            errore = TX("mpy.e_raw", "La scheda non ha accettato il comando nel raw REPL.")
            Return False
        End If
    Loop While (Timer() - inizio) * 1000 < massimo
    errore = TX("mpy.e_tempo", "La scheda non ha risposto in tempo.") & " " & CodaLeggibileMmb(ricevuto)
    Return False
End Function

Sub LavoroMpy(ByVal parametro As Any Ptr)
    mpyRiuscito = False
    mpyEsito = ""
    Dim h As HANDLE = ApriSeriale(mpyPorta, 115200)
    If h = INVALID_HANDLE_VALUE Then
        mpyEsito = TX("mmb.porta", "Non riesco ad aprire la porta") & " " & mpyPorta & ": " & _
                   TX("term.apertura_motivo", "è usata da un altro programma oppure non esiste più.")
        PostMessage(hFinestra, WM_MPY_FINE, 0, 0)
        Exit Sub
    End If
    StatoPico(TX("mpy.collego", "Collegamento a MicroPython su") & " " & mpyPorta & "...")
    Dim ricevuto As String = ""
    If MpyEntraRaw(h, ricevuto) = False Then
        mpyEsito = TX("mpy.no_risposta", "La scheda non risponde come MicroPython: c'e' l'interprete sulla scheda? (Strumenti > Installa MicroPython sulla scheda)")
        If Trim(CodaLeggibileMmb(ricevuto)) <> "" Then
            mpyEsito &= NL() & NL() & CodaLeggibileMmb(ricevuto)
        End If
        CloseHandle(h)
        PostMessage(hFinestra, WM_MPY_FINE, 0, 0)
        Exit Sub
    End If
    For i As Long = mpyFileN - 1 To 0 Step -1
        Dim remoto As String = IIf(i = 0 AndAlso mpyAutorun = False, MPY_ESEGUI, mpyFileRemoto(i))
        Dim pezzi() As String
        Dim np As Long = MpyComandiScrivi(remoto, mpyFileTesto(i), pezzi())
        For p As Long = 0 To np - 1
            Dim uscita As String
            Dim errore As String
            If MpyEseguiRaw(h, pezzi(p), uscita, errore, 8000) = False Then
                mpyEsito = TX("mpy.e_scrivi", "Non riesco a scrivere il file sulla scheda:") & " " & remoto & NL() & NL() & errore
                ScriviSerialeMmb(h, Chr(2))
                CloseHandle(h)
                PostMessage(hFinestra, WM_MPY_FINE, 0, 0)
                Exit Sub
            End If
            StatoPico(TX("mpy.invio", "Invio alla scheda:") & " " & remoto & "  " & ((p + 1) * 100 \ np) & "%")
        Next
    Next
    ScriviSerialeMmb(h, Chr(2))
    LeggiSerialeMmb(h, 800, 200)
    PurgeComm(h, PURGE_RXCLEAR)
    mpyHandle = h
    mpyRiuscito = True
    PostMessage(hFinestra, WM_MPY_FINE, 0, 0)
End Sub

Sub ComandoEseguiMpy(ByVal autorun As Boolean)
    If CBool(mpyThread <> 0) OrElse inCorso Then
        ScriviStato(TX("msg.attendi_un_operazione_e_gia_in_corso", "Attendi: un'operazione è già in corso"))
        Exit Sub
    End If
    If portaScelta = "" Then
        MessaggioVoce(hFinestra, TX("mpy.scegli_porta", "Scegli nel Setup la porta seriale della scheda con MicroPython."), NOME_APP, MB_ICONINFORMATION)
        ApriSetup()
        Exit Sub
    End If
    If MpyVerifica() = False Then
        Exit Sub
    End If
    LiberaPortaTerminale(portaScelta)
    mpyOsserva = False
    mpyPorta = portaScelta
    mpyAutorun = autorun
    mpyHandle = INVALID_HANDLE_VALUE
    inCorso = True
    StatoPico(TX("mpy.collego", "Collegamento a MicroPython su") & " " & mpyPorta & "...")
    ScriviStato(picoStato)
    SetTimer(hFinestra, ID_TIMER_PICO, 300, NULL)
    mpyThread = ThreadCreate(@LavoroMpy)
    If mpyThread = 0 Then
        inCorso = False
        KillTimer(hFinestra, ID_TIMER_PICO)
        ScriviStato(TX("msg.non_riesco_ad_avviare_l_operazione_2", "Non riesco ad avviare l'operazione"))
    End If
End Sub

Sub FineMpy()
    KillTimer(hFinestra, ID_TIMER_PICO)
    If mpyThread <> 0 Then
        ThreadWait(mpyThread)
        mpyThread = 0
    End If
    inCorso = False
    If mpyRiuscito = False Then
        ScriviStato(TX("mpy.non_riuscito", "Invio a MicroPython non riuscito"))
        MessaggioVoce(hFinestra, StrPtr(mpyEsito), NOME_APP, MB_ICONERROR)
        Exit Sub
    End If
    Dim h As HANDLE = mpyHandle
    mpyHandle = INVALID_HANDLE_VALUE
    mpyResto = ""
    mpyErrFile = ""
    mpyErrRiga = 0
    mpyTraceback = False
    mpyOsserva = True
    TerminaleSuPortaMmb(h, mpyPorta)
    If termConnesso Then
        If mpyAutorun Then
            InviaSeriale(Chr(4))
        Else
            InviaSeriale("exec(open('" & MPY_ESEGUI & "').read(),{'__name__':'__main__'})" & Chr(13))
        End If
    End If
    If mpyAutorun Then
        ScriviStato(TX("mpy.autorun_ok", "Programma salvato sulla scheda come main.py: parte da solo all'accensione. In esecuzione."))
    Else
        ScriviStato(TX("mpy.esegui_ok", "Programma inviato alla scheda: in esecuzione. Compilazione > Ferma per interromperlo."))
    End If
End Sub

Sub ComandoFermaMpy()
    Dim ferma As String = Chr(3) & Chr(3)
    If termConnesso AndAlso CBool(UCase(termPorta) = UCase(portaScelta) OrElse portaScelta = "") Then
        InviaSeriale(ferma)
        ScriviStato(TX("mpy.fermato", "Inviato Ctrl-C: programma fermato."))
        Exit Sub
    End If
    If portaScelta = "" OrElse mpyThread <> 0 Then
        Exit Sub
    End If
    Dim h As HANDLE = ApriSeriale(portaScelta, 115200)
    If h = INVALID_HANDLE_VALUE Then
        ScriviStato(TX("mmb.porta", "Non riesco ad aprire la porta") & " " & portaScelta)
        Exit Sub
    End If
    ScriviSerialeMmb(h, ferma)
    Sleep(100, 1)
    CloseHandle(h)
    ScriviStato(TX("mpy.fermato", "Inviato Ctrl-C: programma fermato."))
End Sub

Sub MpySegnalaErrore(ByRef messaggio As String)
    PulisciErrori()
    numErrori = 0
    Dim p As String = MpyFileLocaleDa(mpyErrFile)
    If p = "" Then
        p = nomeFile
    End If
    MpyAggiungiErrore(p, mpyErrRiga, messaggio)
    SegnaErroriNellEditor()
    RiempiProblemi()
    If mpyErrRiga >= 1 Then
        VaiAErrore(0)
    End If
    ScriviStato(TX("mpy.errore", "MicroPython si e' fermato:") & " " & messaggio)
End Sub

Sub OsservaUscitaMpy(ByRef dati As String)
    If mpyOsserva = False Then
        Exit Sub
    End If
    mpyResto &= dati
    Do
        Dim k As Long = InStr(mpyResto, Chr(10))
        If k = 0 Then
            Exit Do
        End If
        Dim l As String = Trim(Left(mpyResto, k - 1), Any Chr(13) & Chr(4) & " ")
        mpyResto = Mid(mpyResto, k + 1)
        If Left(l, 9) = "Traceback" Then
            mpyTraceback = True
            mpyErrFile = ""
            mpyErrRiga = 0
        ElseIf mpyTraceback AndAlso Left(l, 6) = "File """ Then
            Dim q As Long = InStr(7, l, """")
            Dim kr As Long = InStr(l, ", line ")
            If q > 0 AndAlso kr > 0 Then
                Dim f As String = Mid(l, 7, q - 7)
                If MpyFileLocaleDa(f) <> "" Then
                    mpyErrFile = f
                    mpyErrRiga = ValInt(Mid(l, kr + 7))
                End If
            End If
        ElseIf mpyTraceback AndAlso Len(l) > 0 AndAlso Left(l, 1) <> " " AndAlso InStr(l, ":") > 0 Then
            mpyTraceback = False
            MpySegnalaErrore(l)
        ElseIf mpyTraceback AndAlso (Left(l, 17) = "KeyboardInterrupt") Then
            mpyTraceback = False
        End If
    Loop
    If Len(mpyResto) > 4096 Then
        mpyResto = Right(mpyResto, 1024)
    End If
End Sub

Function MpyLinkFirmware(ByRef pagina As String, ByRef id As String, ByRef estensione As String) As String
    Dim cerca As String = "/resources/firmware/" & id & "-"
    Dim k As Long = InStr(pagina, cerca)
    Do While k > 0
        Dim fine As Long = InStr(k, pagina, """")
        If fine > k Then
            Dim link As String = Mid(pagina, k, fine - k)
            If LCase(Right(link, Len(estensione) + 1)) = "." & LCase(estensione) AndAlso InStr(LCase(link), "preview") = 0 Then
                Return "https://micropython.org" & link
            End If
        End If
        k = InStr(k + 1, pagina, cerca)
    Loop
    Return ""
End Function

Function MpyScaricaFirmware(ByRef id As String, ByRef estensione As String, ByRef errore As String) As String
    errore = ""
    Dim cartella As String = CartellaMpy() & "\firmware"
    MkDir(CartellaMpy())
    MkDir(cartella)
    Dim pagina As String = cartella & "\pagina_" & id & ".html"
    StatoPico(TX("mpy.cerco_fw", "Cerco l'ultima versione di MicroPython per") & " " & MpyNomeScheda(id) & "...")
    Dim link As String = ""
    If ScaricaFilePico("https://micropython.org/download/" & id & "/", pagina, "micropython.org", errore) Then
        link = MpyLinkFirmware(LeggiFileTesto(pagina), id, estensione)
    End If
    If link = "" Then
        Dim fd As WIN32_FIND_DATA
        Dim schema As String = cartella & "\" & id & "-*." & estensione
        Dim h As HANDLE = FindFirstFile(StrPtr(schema), @fd)
        Dim trovato As String = ""
        If h <> INVALID_HANDLE_VALUE Then
            Do
                If fd.cFileName > trovato Then
                    trovato = fd.cFileName
                End If
            Loop While FindNextFile(h, @fd)
            FindClose(h)
        End If
        If trovato <> "" Then
            errore = ""
            Return cartella & "\" & trovato
        End If
        If errore = "" Then
            errore = TX("mpy.fw_no_link", "Nella pagina di micropython.org non trovo il firmware per la scheda") & " " & id
        End If
        Return ""
    End If
    Dim nomeF As String = Mid(link, InStrRev(link, "/") + 1)
    Dim destinazione As String = cartella & "\" & nomeF
    If FileExists(destinazione) = 0 OrElse FileLen(destinazione) < 1024 Then
        StatoPico(TX("mpy.scarico_fw", "Scarico MicroPython:") & " " & nomeF)
        If ScaricaFilePico(link, destinazione, "MicroPython", errore) = False Then
            Return ""
        End If
    End If
    Return destinazione
End Function

Function MpyVersioneDaNome(ByRef f As String) As String
    Dim n As String = SoloNomeFile(f)
    Dim k As Long = InStrRev(n, "-v")
    If k = 0 Then
        Return ""
    End If
    Dim v As String = Mid(n, k + 1)
    Return Left(v, InStrRev(v, ".") - 1)
End Function

Sub LavoroInstallaMpy(ByVal parametro As Any Ptr)
    mpyRiuscito = False
    mpyEsito = ""
    mpyFwSenzaBootsel = False
    Dim i As Long = MpyIndice(mpyFwScheda)
    If i < 0 Then
        mpyEsito = TX("mpy.scheda_ignota", "Scheda sconosciuta:") & " " & mpyFwScheda
        PostMessage(hFinestra, WM_MPY_FW_FINE, 0, 0)
        Exit Sub
    End If
    Dim errore As String
    Dim fw As String = MpyScaricaFirmware(mpyId(i), mpyEst(i), errore)
    If fw = "" Then
        mpyEsito = TX("mpy.fw_scarica_no", "Non riesco a scaricare il firmware di MicroPython:") & NL() & errore
        PostMessage(hFinestra, WM_MPY_FW_FINE, 0, 0)
        Exit Sub
    End If
    mpyFwFile = fw
    mpyFwVersione = MpyVersioneDaNome(fw)
    Dim uscita As String
    Select Case mpyMetodo(i)
        Case "uf2"
            Dim unita As String = UnitaUf2Pico()
            If unita = "" AndAlso mpyPorta <> "" Then
                StatoPico(TX("mmb.bootsel", "Riavvio del Pico in modalità BOOTSEL..."))
                Dim h As HANDLE = ApriSeriale(mpyPorta, 1200)
                If h <> INVALID_HANDLE_VALUE Then
                    Sleep(200, 1)
                    CloseHandle(h)
                End If
            End If
            Dim inizio As Double = Timer()
            Do While unita = "" AndAlso Timer() - inizio < 30
                StatoPico(TX("mpy.aspetto_bootsel", "Aspetto l'unita' del Pico in modalita' BOOTSEL (tieni premuto BOOTSEL e collega il cavo USB)..."))
                Sleep(250, 1)
                unita = UnitaUf2Pico()
            Loop
            If unita = "" Then
                mpyFwSenzaBootsel = True
                PostMessage(hFinestra, WM_MPY_FW_FINE, 0, 0)
                Exit Sub
            End If
            Sleep(500, 1)
            Dim info As String = UCase(LeggiFileTesto(unita & "INFO_UF2.TXT"))
            Dim chip2350 As Boolean = CBool(InStr(info, "RP2350") > 0)
            If chip2350 <> CBool(mpySerieV(i) = "rp2350") Then
                mpyEsito = TX("mmb.chip_1", "Il Pico collegato ha il chip") & " " & IIf(chip2350, "RP2350 (Pico 2)", "RP2040 (Pico 1)") & ", " & _
                           TX("mpy.chip_2", "ma per il progetto e' scelta la scheda") & " " & mpyNomi(i) & "." & NL() & NL() & _
                           TX("mmb.chip_3", "Scegli la scheda giusta nel Setup e riprova. Il Pico è rimasto in modalità BOOTSEL e non è stato toccato.")
                PostMessage(hFinestra, WM_MPY_FW_FINE, 0, 0)
                Exit Sub
            End If
            StatoPico(TX("mpy.scrivo_fw", "Scrivo MicroPython sulla scheda:") & " " & SoloNomeFile(fw))
            Dim destinazione As String = unita & SoloNomeFile(fw)
            Dim copiato As Boolean = CBool(CopyFile(StrPtr(fw), StrPtr(destinazione), FALSE) <> 0)
            Sleep(1500, 1)
            If copiato = False AndAlso CBool(UnitaUf2Pico() <> "") Then
                mpyEsito = TX("mmb.copia_no", "Non sono riuscito a copiare il firmware sull'unità del Pico:") & " " & unita
                PostMessage(hFinestra, WM_MPY_FW_FINE, 0, 0)
                Exit Sub
            End If
        Case "teensy"
            StatoPico(TX("mpy.teensy_premi", "Premi il pulsante del Teensy: scrivo MicroPython con teensy_loader_cli..."))
            Dim c As String = """" & TnLoaderExe() & """ --mcu=" & mpyId(i) & " -w -v --timeout=60 """ & fw & """"
            If EseguiProcesso(c, uscita) <> 0 Then
                mpyEsito = TX("mpy.e_loader", "teensy_loader_cli non e' riuscito a scrivere il firmware:") & NL() & NL() & CodaLeggibileMmb(uscita)
                PostMessage(hFinestra, WM_MPY_FW_FINE, 0, 0)
                Exit Sub
            End If
        Case "stlink"
            StatoPico(TX("mpy.scrivo_stlink", "Scrivo MicroPython con l'ST-Link (OpenOCD)..."))
            Dim c As String = StmComandoCarica(0, mpyOcd(i), fw, "", "", 0, True, True)
            Dim codice As Long = EseguiProcesso(c, uscita)
            If codice <> 0 Then
                mpyEsito = TX("mpy.e_stlink", "OpenOCD non e' riuscito a scrivere il firmware:") & NL() & NL() & StmTraduciErrore(uscita, 0) & NL() & NL() & CodaLeggibileMmb(uscita)
                PostMessage(hFinestra, WM_MPY_FW_FINE, 0, 0)
                Exit Sub
            End If
        Case Else
            StatoPico(TX("mpy.scrivo_dfu", "Scrivo MicroPython con dfu-util (scheda in modalita' DFU, BOOT0 alto)..."))
            Dim c As String = """" & StmDfuExe() & """ -a 0 -D """ & fw & """"
            EseguiProcesso(c, uscita)
            If StmDfuRiuscito(uscita) = False Then
                mpyEsito = TX("mpy.e_dfu", "dfu-util non e' riuscito a scrivere il firmware. La scheda deve essere in modalita' DFU: BOOT0 collegato a 3,3 V, poi reset.") & NL() & NL() & CodaLeggibileMmb(uscita)
                PostMessage(hFinestra, WM_MPY_FW_FINE, 0, 0)
                Exit Sub
            End If
    End Select
    mpyRiuscito = True
    PostMessage(hFinestra, WM_MPY_FW_FINE, 0, 0)
End Sub

Sub ComandoInstallaMpy()
    If CBool(mpyThread <> 0) OrElse inCorso Then
        ScriviStato(TX("msg.attendi_un_operazione_e_gia_in_corso", "Attendi: un'operazione è già in corso"))
        Exit Sub
    End If
    Dim i As Long = MpySchedaValida()
    Select Case mpyMetodo(i)
        Case "teensy"
            If TnControllaLoader(hFinestra) = False Then
                Exit Sub
            End If
        Case "stlink"
            If StmControllaStrumento(0, -1, hFinestra) = False Then
                Exit Sub
            End If
        Case "dfu"
            If StmControllaStrumento(2, -1, hFinestra) = False Then
                Exit Sub
            End If
    End Select
    Dim metodo As String
    Select Case mpyMetodo(i)
        Case "uf2"
            metodo = TX("mpy.met_uf2", "file UF2 copiato sull'unita' del Pico in modalita' BOOTSEL")
        Case "teensy"
            metodo = TX("mpy.met_teensy", "teensy_loader_cli: quando te lo chiedo premi il pulsante del Teensy")
        Case "stlink"
            metodo = TX("mpy.met_stlink", "ST-Link della scheda con OpenOCD")
        Case Else
            metodo = TX("mpy.met_dfu", "USB DFU con dfu-util: metti la scheda in modalita' DFU (BOOT0 a 3,3 V, poi reset)")
    End Select
    Dim domanda As String = TX("mpy.installa_dom", "Scrivo sulla scheda l'ultima versione ufficiale di MicroPython?") & NL() & NL() & _
                            "   " & TX("mmb.scheda", "Scheda:") & "  " & mpyNomi(i) & "  (" & mpyId(i) & ")" & NL() & _
                            "   " & TX("mpy.metodo", "Metodo:") & "  " & metodo & NL() & NL() & _
                            TX("mpy.installa_nota", "Il firmware si scarica da micropython.org. I file salvati sulla scheda possono andare persi.")
    If MessaggioVoce(hFinestra, StrPtr(domanda), NOME_APP, MB_YESNO Or MB_ICONQUESTION) <> IDYES Then
        Exit Sub
    End If
    LiberaPortaTerminale(portaScelta)
    mpyPorta = portaScelta
    mpyFwScheda = mpyId(i)
    inCorso = True
    StatoPico(TX("mpy.cerco_fw", "Cerco l'ultima versione di MicroPython per") & " " & mpyNomi(i) & "...")
    ScriviStato(picoStato)
    SetTimer(hFinestra, ID_TIMER_PICO, 500, NULL)
    mpyThread = ThreadCreate(@LavoroInstallaMpy)
    If mpyThread = 0 Then
        inCorso = False
        KillTimer(hFinestra, ID_TIMER_PICO)
        ScriviStato(TX("msg.non_riesco_ad_avviare_l_operazione_2", "Non riesco ad avviare l'operazione"))
    End If
End Sub

Sub FineInstallaMpy()
    KillTimer(hFinestra, ID_TIMER_PICO)
    If mpyThread <> 0 Then
        ThreadWait(mpyThread)
        mpyThread = 0
    End If
    inCorso = False
    If mpyFwSenzaBootsel Then
        ScriviStato(TX("mpy.no_bootsel", "Il Pico non e' in modalita' BOOTSEL"))
        MessaggioVoce(hFinestra, TX("mpy.no_bootsel_2", "Non trovo l'unita' del Pico. Scollega il cavo USB, tieni premuto BOOTSEL, ricollega il cavo e ripeti il comando."), NOME_APP, MB_ICONINFORMATION)
        Exit Sub
    End If
    If mpyRiuscito = False Then
        ScriviStato(TX("mpy.fw_no", "Installazione di MicroPython non riuscita"))
        MessaggioVoce(hFinestra, StrPtr(mpyEsito), NOME_APP, MB_ICONERROR)
        Exit Sub
    End If
    ScriviIni("MicroPython", "firmware", mpyFwVersione)
    ScriviStato(TX("mpy.fw_ok", "MicroPython scritto sulla scheda:") & " " & SoloNomeFile(mpyFwFile))
    AggiornaInfoScheda()
End Sub

Function MpyFirmwareSim(ByRef errore As String) As String
    errore = ""
    Dim i As Long = MpySchedaValida()
    If mpyFam(i) <> "rp" Then
        errore = TX("mpy.sim_solo_rp", "Il simulatore fa girare MicroPython sui Raspberry Pi Pico (RP2040 e RP2350).")
        Return ""
    End If
    Dim id As String = IIf(mpySerieV(i) = "rp2350", "RPI_PICO2", "RPI_PICO")
    Dim f As String = MpyScaricaFirmware(id, "uf2", errore)
    Return f
End Function

Sub MpySimAvvia()
    mpySimFase = 0
    mpySimVisto = ""
    mpySimCodaN = 0
    mpySimCodaI = 0
    Dim errore As String
    If MpyPreparaFile(errore) = False Then
        Exit Sub
    End If
    For i As Long = mpyFileN - 1 To 0 Step -1
        Dim remoto As String = IIf(i = 0, MPY_ESEGUI, mpyFileRemoto(i))
        Dim pezzi() As String
        Dim np As Long = MpyComandiScrivi(remoto, mpyFileTesto(i), pezzi())
        For p As Long = 0 To np - 1
            ReDim Preserve mpySimCoda(0 To mpySimCodaN)
            mpySimCoda(mpySimCodaN) = pezzi(p)
            mpySimCodaN += 1
        Next
    Next
    mpyResto = ""
    mpyErrFile = ""
    mpyErrRiga = 0
    mpyTraceback = False
    mpyOsserva = True
    mpySimFase = 1
End Sub

Function MpySimFiltra(ByRef dati As String) As String
    If mpySimFase = 0 Then
        OsservaUscitaMpy(dati)
        Return dati
    End If
    mpySimVisto &= dati
    If Len(mpySimVisto) > 8192 Then
        mpySimVisto = Right(mpySimVisto, 2048)
    End If
    Select Case mpySimFase
        Case 1
            If InStr(mpySimVisto, ">>> ") > 0 Then
                StInviaTesto(Chr(3) & Chr(3) & Chr(1))
                mpySimVisto = ""
                mpySimFase = 2
            End If
            Return dati
        Case 2
            If InStr(mpySimVisto, "raw REPL; CTRL-B to exit") > 0 AndAlso Right(mpySimVisto, 1) = ">" Then
                mpySimVisto = ""
                If mpySimCodaI < mpySimCodaN Then
                    StInviaTesto(mpySimCoda(mpySimCodaI) & Chr(4))
                    mpySimCodaI += 1
                    mpySimFase = 3
                Else
                    StInviaTesto(Chr(2))
                    mpySimFase = 4
                End If
            End If
            Return ""
        Case 3
            Dim f1 As Long = InStr(mpySimVisto, Chr(4))
            If f1 > 0 Then
                Dim f2 As Long = InStr(f1 + 1, mpySimVisto, Chr(4))
                If f2 > 0 AndAlso InStr(f2 + 1, mpySimVisto, ">") > 0 Then
                    mpySimVisto = ""
                    If mpySimCodaI < mpySimCodaN Then
                        StInviaTesto(mpySimCoda(mpySimCodaI) & Chr(4))
                        mpySimCodaI += 1
                    Else
                        StInviaTesto(Chr(2))
                        mpySimFase = 4
                    End If
                End If
            End If
            Return ""
        Case 4
            If InStr(mpySimVisto, ">>> ") > 0 Then
                StInviaTesto("exec(open('" & MPY_ESEGUI & "').read(),{'__name__':'__main__'})" & Chr(13))
                mpySimVisto = ""
                mpySimFase = 0
                Dim k As Long = InStr(dati, ">>> ")
                Return IIf(k > 0, Mid(dati, k), "")
            End If
            Return ""
    End Select
    Return dati
End Function

Function MpyParoleChiave() As String
    Return "False None True and as assert async await break class continue def del elif else except finally for from " & _
           "global if import in is lambda nonlocal not or pass raise return try while with yield"
End Function

Function MpyParoleModuli() As String
    Return "machine Pin PWM ADC I2C SoftI2C SPI SoftSPI UART Timer RTC WDT Signal freq reset soft_reset unique_id " & _
           "time sleep sleep_ms sleep_us ticks_ms ticks_us ticks_diff ticks_add " & _
           "rp2 PIO StateMachine asm_pio pyb LED Switch micropython const os uos sys gc collect mem_free " & _
           "struct json math random array uasyncio asyncio network framebuf neopixel onewire ds18x20 dht " & _
           "print range len int float str bytes bytearray list dict tuple set open isinstance enumerate zip map " & _
           "abs min max sum sorted round hex bin ord chr input super object Exception ValueError TypeError OSError"
End Function

Function NomiDocumentoMpy() As String
    Dim testo As String = TestoEditor()
    Dim righe() As String
    Dim n As Long = DividiRighe(testo, righe())
    Dim r As String = ""
    For i As Long = 0 To n - 1
        Dim l As String = LTrim(righe(i))
        Dim nome As String = ""
        If Left(l, 4) = "def " OrElse Left(l, 6) = "class " Then
            nome = Mid(l, InStr(l, " ") + 1)
        ElseIf InStr(l, "=") > 1 AndAlso InStr(l, "==") = 0 Then
            nome = Trim(Left(l, InStr(l, "=") - 1))
        End If
        Dim fine As Long = 1
        Do While fine <= Len(nome) AndAlso (InStr("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_", Mid(nome, fine, 1)) > 0)
            fine += 1
        Loop
        nome = Left(nome, fine - 1)
        If Len(nome) > 1 AndAlso InStr(Chr(10) & r, Chr(10) & nome & Chr(10)) = 0 Then
            r &= nome & Chr(10)
        End If
    Next
    Return r
End Function

Sub CompletamentoMpy(ByVal sempre As Boolean)
    If CBool(Sci(SCI_GETREADONLY) <> 0) Then
        Exit Sub
    End If
    Dim posCursore As LRESULT = Sci(SCI_GETCURRENTPOS)
    Dim inizioParola As LRESULT = Sci(SCI_WORDSTARTPOSITION, posCursore, 1)
    If sempre = False AndAlso CBool(posCursore - inizioParola < 2) Then
        Exit Sub
    End If
    Dim stile As LRESULT = Sci(SCI_GETSTYLEAT, IIf(posCursore > 0, posCursore - 1, 0))
    If stile = 1 OrElse stile = 3 OrElse stile = 4 OrElse stile = 6 OrElse stile = 7 OrElse stile = 12 Then
        Exit Sub
    End If
    Dim voci As String = SostituisciTesto(MpyParoleChiave() & " " & MpyParoleModuli(), " ", Chr(10)) & Chr(10) & NomiDocumentoMpy()
    Sci(SCI_AUTOCSETSEPARATOR, 10)
    Sci(SCI_AUTOCSETIGNORECASE, 0)
    Sci(SCI_AUTOCSETORDER, SC_ORDER_PERFORMSORT)
    Sci(SCI_AUTOCSETMAXHEIGHT, 12)
    SciS(SCI_AUTOCSHOW, posCursore - inizioParola, voci)
End Sub

Sub CarattereScrittoMpy(ByVal ch As Long)
    Dim lettera As Boolean = CBool((ch >= Asc("a") AndAlso ch <= Asc("z")) OrElse (ch >= Asc("A") AndAlso ch <= Asc("Z")) OrElse ch = Asc("_"))
    If lettera AndAlso CBool(Sci(SCI_AUTOCACTIVE) = 0) Then
        Dim posCursore As LRESULT = Sci(SCI_GETCURRENTPOS)
        Dim inizioParola As LRESULT = Sci(SCI_WORDSTARTPOSITION, posCursore, 1)
        If posCursore - inizioParola = 2 Then
            CompletamentoMpy(False)
        End If
    End If
End Sub

Function ApreBloccoMpy(ByRef riga As String) As Boolean
    Dim t As String = riga
    Dim k As Long = InStr(t, "#")
    If k > 0 Then
        t = Left(t, k - 1)
    End If
    Return CBool(Right(RTrim(t, Any " " & Chr(9) & Chr(13)), 1) = ":")
End Function

Sub ScandisciMpy(ByRef testo As String)
    Dim righe() As String
    Dim n As Long = DividiRighe(testo, righe())
    For r As Long = 0 To n - 1
        Dim t As String = RTrim(righe(r), Any Chr(13) & " ")
        Dim l As String = LTrim(t)
        Dim rientro As String = Space(Len(t) - Len(l))
        If Left(l, 4) = "def " Then
            AggiungiSimbolo(rientro & Chr(&h83) & " " & Trim(Mid(l, 5), Any ": "), r)
        ElseIf Left(l, 10) = "async def " Then
            AggiungiSimbolo(rientro & Chr(&h83) & " async " & Trim(Mid(l, 11), Any ": "), r)
        ElseIf Left(l, 6) = "class " Then
            AggiungiSimbolo(rientro & Chr(&hA7) & " class " & Trim(Mid(l, 7), Any ": "), r)
        End If
    Next
End Sub
