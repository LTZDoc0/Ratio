Dim Shared ckModoErrori As UINT

Function CkCartella() As String
    Return Environ("LOCALAPPDATA") & "\Ratio\cppcheck"
End Function

Function CkExe() As String
    Dim c As String = CkCartella()
    If FileExists(c & "\cppcheck.exe") = 0 OrElse FileExists(c & "\cppcheck-core.dll") = 0 OrElse FileExists(c & "\ratio_pacchetto.txt") = 0 OrElse FileExists(c & "\cfg\ratio_avr.cfg") = 0 OrElse FileExists(c & "\cfg\std.cfg") = 0 OrElse FileExists(c & "\platforms\avr8.xml") = 0 Then
        Return ""
    End If
    Return c & "\cppcheck.exe"
End Function

Function CkScarica(ByRef errore As String) As Boolean
    If CkExe() <> "" Then
        Return True
    End If
    Dim tar As String = Environ("SystemRoot") & "\System32\tar.exe"
    If FileExists(tar) = 0 Then
        errore = TX("pico.no_tar", "Per estrarre i pacchetti serve tar.exe, presente da Windows 10 in poi.")
        Return False
    End If
    Dim radice As String = CkCartella()
    CreaCartelleRatio(radice)
    Dim archivio As String = ExePath() & "\ratio_cppcheck.zip"
    Dim locale As Boolean = CBool(FileExists(archivio) <> 0)
    If locale = False Then
        Dim cartellaScarico As String = Environ("LOCALAPPDATA") & "\Ratio\scaricati"
        CreaCartelleRatio(cartellaScarico)
        archivio = cartellaScarico & "\ratio_cppcheck.zip"
        If ScaricaFilePico(CK_URL, archivio, "cppcheck", errore) = False Then
            Return False
        End If
    End If
    ScriviStato(TX("pico.estraggo", "Estraggo") & " cppcheck...")
    Dim uscita As String
    If EseguiProcesso("""" & tar & """ -xf """ & archivio & """ -C """ & radice & """", uscita, True) <> 0 Then
        errore = TX("pico.errore_estrazione", "Estrazione non riuscita:") & " cppcheck" & NL() & Right(uscita, 400)
        Return False
    End If
    If locale = False Then
        DeleteFile(StrPtr(archivio))
    End If
    If CkExe() = "" Then
        errore = TX("ck.incompleto", "Nel pacchetto di cppcheck mancano dei file.")
        Return False
    End If
    Return True
End Function

Sub CkRaccogliFile(ByRef cartella As String, ByRef elenco As String, ByRef conIno As Boolean, ByRef conCpp As Boolean, ByVal livello As Long)
    Dim fd As WIN32_FIND_DATA
    Dim schema As String = cartella & "\*"
    Dim h As HANDLE = FindFirstFile(StrPtr(schema), @fd)
    If h = INVALID_HANDLE_VALUE Then
        Exit Sub
    End If
    Do
        Dim nome As String = fd.cFileName
        Dim l As String = LCase(nome)
        If (fd.dwFileAttributes And FILE_ATTRIBUTE_DIRECTORY) <> 0 Then
            If Left(nome, 1) <> "." AndAlso l <> "libraries" AndAlso Left(l, 5) <> "build" AndAlso livello < 4 Then
                CkRaccogliFile(cartella & "\" & nome, elenco, conIno, conCpp, livello + 1)
            End If
        Else
            Dim p As Long = InStrRev(l, ".")
            Dim est As String = IIf(p > 0, Mid(l, p + 1), "")
            Select Case est
                Case "ino", "c", "cpp", "cc", "cxx"
                    elenco &= cartella & "\" & nome & Chr(13, 10)
                    If est = "ino" Then
                        conIno = True
                    ElseIf est <> "c" Then
                        conCpp = True
                    End If
            End Select
        End If
    Loop While FindNextFile(h, @fd) <> 0
    FindClose(h)
End Sub

Sub ComandoCppcheck()
    If inCorso Then
        MessaggioVoce(hFinestra, TX("msg.attendi_la_fine_dell_operazione_in_corso", "Attendi la fine dell'operazione in corso."), NOME_APP, MB_ICONINFORMATION)
        Exit Sub
    End If
    Dim cartella As String = CartellaProgetto()
    If cartella = "" Then
        MessaggioVoce(hFinestra, TX("ck.no_progetto", "L'analisi con cppcheck lavora sui file di un progetto: salva prima il file come progetto."), NOME_APP, MB_ICONINFORMATION)
        Exit Sub
    End If
    If CkExe() = "" Then
        Dim domanda As String = TX("ck.installa", "cppcheck non è ancora installato. Lo installo adesso? Il pacchetto occupa circa 4 MB.")
        If MessaggioVoce(hFinestra, StrPtr(domanda), NOME_APP, MB_YESNO Or MB_ICONQUESTION) <> IDYES Then
            Exit Sub
        End If
        Dim errore As String
        Dim cursorePrima As HCURSOR = SetCursor(LoadCursor(NULL, IDC_WAIT))
        Dim ok As Boolean = CkScarica(errore)
        SetCursor(cursorePrima)
        If ok = False Then
            MessaggioVoce(hFinestra, StrPtr(errore), NOME_APP, MB_ICONERROR)
            ScriviStato("")
            Exit Sub
        End If
    End If
    ComandoSalvaTutto()
    Dim elenco As String
    Dim conIno As Boolean
    Dim conCpp As Boolean
    CkRaccogliFile(cartella, elenco, conIno, conCpp, 0)
    If elenco = "" Then
        MessaggioVoce(hFinestra, TX("ck.nessun_file", "Nel progetto non ci sono file C o C++ da analizzare."), NOME_APP, MB_ICONINFORMATION)
        Exit Sub
    End If
    Dim fileElenco As String = Environ("TEMP") & "\ratio_cppcheck_file.txt"
    ScriviFileBinario(fileElenco, elenco)
    Dim opzioni As String = "--enable=warning,style,performance,portability --inline-suppr --quiet"
    opzioni &= " --suppress=missingIncludeSystem --suppress=missingInclude --suppress=unmatchedSuppression --suppress=checkersReport --suppress=unusedFunction"
    opzioni &= " --template=""{file}|{line}|{column}|{severity}|{id}|{message}"""
    opzioni &= " -I """ & cartella & """"
    If conIno OrElse conCpp Then
        opzioni &= " --language=c++"
    Else
        opzioni &= " --language=c"
    End If
    If conIno Then
        opzioni &= " -DARDUINO=10819"
    End If
    If ProgettoSimulabileAvr() Then
        opzioni &= " --library=avr --library=ratio_avr --platform=avr8 -D__AVR__"
        If ProgettoAvrC() Then
            LeggiConfigAvr()
            Dim macroChip As String = MacroAvr(avrMcu)
            If macroChip <> "" Then
                opzioni &= " -D" & macroChip
            End If
            opzioni &= " -DF_CPU=" & CpN(ValLng(avrFcpu)) & "UL"
        Else
            opzioni &= " -DF_CPU=16000000UL"
        End If
    End If
    ckModoErrori = SetErrorMode(SEM_FAILCRITICALERRORS Or SEM_NOGPFAULTERRORBOX Or SEM_NOOPENFILEERRORBOX)
    lavoroComando = """" & CkExe() & """ " & opzioni & " --file-list=""" & fileElenco & """"
    lavoroDestinatario = hFinestra
    lavoroMsgFine = WM_CPPCHECK_FINE
    lavoroUscita = ""
    lavoroDescrizione = TX("ck.descrizione", "Analisi con cppcheck")
    inCorso = True
    lavoroInizio = Timer()
    ScriviStato(lavoroDescrizione & TX("msg.in_corso", " in corso..."))
    lavoroThread = ThreadCreate(@LavoroInBackground)
    If lavoroThread = 0 Then
        inCorso = False
        ScriviStato(TX("msg.non_riesco_ad_avviare_l_operazione_2", "Non riesco ad avviare l'operazione"))
        SetErrorMode(ckModoErrori)
    Else
        SetTimer(hFinestra, ID_TIMER_COMPILA, 1000, NULL)
    End If
End Sub

Sub FineCppcheck()
    KillTimer(hFinestra, ID_TIMER_COMPILA)
    If lavoroThread <> 0 Then
        ThreadWait(lavoroThread)
        lavoroThread = 0
    End If
    inCorso = False
    SetErrorMode(ckModoErrori)
    ScriviFileBinario(PercorsoLog(), "Comando: " & lavoroComando & NL() & NL() & lavoroUscita)
    If lavoroCodice = -1 Then
        MessaggioVoce(hFinestra, TX("ck.no_avvio", "Non riesco ad avviare cppcheck:") & NL() & CkExe(), NOME_APP, MB_ICONERROR)
        ScriviStato(TX("msg.operazione_non_riuscita", "Operazione non riuscita"))
        Exit Sub
    End If
    PulisciSegniDocumento()
    numErrori = 0
    indiceErrore = -1
    Dim righe() As String
    Dim n As Long = DividiRighe(lavoroUscita, righe())
    Dim nErr As Long = 0
    Dim nAvv As Long = 0
    For i As Long = 0 To n - 1
        Dim c() As String
        Dim nc As Long = DividiCampi(righe(i), "|", c())
        If nc < 6 Then
            Continue For
        End If
        Dim gravita As String = LCase(Trim(c(3)))
        If gravita = "information" OrElse gravita = "none" OrElse gravita = "debug" Then
            Continue For
        End If
        Dim e As ErroreComp
        e.percorso = Trim(c(0))
        e.riga = ValInt(c(1))
        e.colonna = ValInt(c(2))
        If e.riga <= 0 OrElse e.percorso = "" Then
            Continue For
        End If
        If e.colonna <= 0 Then
            e.colonna = 1
        End If
        Dim testo As String = c(5)
        For k As Long = 6 To nc - 1
            testo &= "|" & c(k)
        Next
        e.testo = "cppcheck " & gravita & ": " & testo & " [" & Trim(c(4)) & "]"
        e.avviso = CBool(gravita <> "error")
        If e.avviso Then
            nAvv += 1
        Else
            nErr += 1
        End If
        ReDim Preserve errori(0 To numErrori)
        errori(numErrori) = e
        numErrori += 1
    Next
    SegnaErroriNellEditor()
    RiempiProblemi()
    If lavoroCodice <> 0 AndAlso numErrori = 0 Then
        Dim spiega As String
        Select Case CULng(lavoroCodice)
            Case &hC000007BUL
                spiega = TX("ck.e_arch", "Un file di cppcheck è compilato per un processore diverso da questo PC.")
            Case &hC0000135UL
                spiega = TX("ck.e_dll", "Manca una DLL di cppcheck.")
            Case &hC0000005UL
                spiega = TX("ck.e_crash", "cppcheck si è chiuso per un errore interno.")
            Case Else
                spiega = ""
        End Select
        Dim t As String = TX("ck.uscito", "cppcheck si è fermato senza completare l'analisi. Codice di uscita:") & " 0x" & Hex(CULng(lavoroCodice), 8)
        If spiega <> "" Then
            t &= NL() & spiega
        End If
        If Trim(lavoroUscita) <> "" Then
            t &= NL() & NL() & Right(lavoroUscita, 600)
        End If
        MessaggioVoce(hFinestra, StrPtr(t), NOME_APP, MB_ICONERROR)
        ScriviStato(TX("msg.operazione_non_riuscita", "Operazione non riuscita"))
        Exit Sub
    End If
    If numErrori > 0 Then
        VaiAErrore(0)
    End If
    If numErrori = 0 Then
        ScriviStato(TX("ck.nessun_problema", "cppcheck: nessun problema trovato"))
    Else
        ScriviStato("cppcheck: " & CpN(nErr) & " " & TX("ck.errori", "errori") & ", " & CpN(nAvv) & " " & TX("ck.avvisi", "avvisi"))
    End If
End Sub
