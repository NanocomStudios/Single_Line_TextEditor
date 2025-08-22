Module Module1
    Dim fileloc As String
    Dim filename As String = ""

    Dim textBuffer(0) As String
    Dim fileBuffer As String = ""

    Dim appendBuffer(0) As String


    Sub Main()

        Console.WriteLine("Nanocom Text Editor 1.0")
        Console.WriteLine("Type H or ? for help.")
        Console.WriteLine()

        If My.Application.CommandLineArgs.Count <> 0 Then
            filename = My.Application.CommandLineArgs.Item(0)
            fileloc = CurDir() & "\" & My.Application.CommandLineArgs.Item(0)
        End If
        'fileloc = "E:\Programming\MyOS\V1\kernel.asm"
        If My.Computer.FileSystem.FileExists(fileloc) = True Then
            fileBuffer = My.Computer.FileSystem.ReadAllText(fileloc)

            Dim fileBufferTmp As String = ""
            Dim cnt As Integer = 0

            For Each x As Char In fileBuffer
                If Asc(x) = 13 Then
                    Continue For
                ElseIf Asc(x) = 10 Then
                    Array.Resize(textBuffer, textBuffer.Length + 1)
                    textBuffer(cnt) = fileBufferTmp
                    fileBufferTmp = ""
                    cnt += 1

                Else
                    fileBufferTmp = fileBufferTmp & x
                End If

            Next

            textBuffer(cnt) = fileBufferTmp
            fileBufferTmp = ""

        End If

        command()

    End Sub

    Sub command()
        Do While (1)

            Dim readBuffer As String
            Dim line1 As Integer = 0
            Dim line2 As Integer = 0
            Dim linecnt As Integer = 0

            Dim readBufferTmp = ""
            Console.Write("C >")
            readBuffer = Console.ReadLine

            For Each x As Char In readBuffer
                If Asc(x) >= 97 And Asc(x) <= 122 Then
                    x = Chr(Asc(x) - 32)
                    readBufferTmp = readBufferTmp & x
                ElseIf Asc(x) = 32 Then

                Else
                    readBufferTmp = readBufferTmp & x
                End If

                If Asc(x) = 32 Then
                    If linecnt = 0 Then
                        readBuffer = readBufferTmp
                        readBufferTmp = ""
                        linecnt += 1

                    ElseIf linecnt = 1 Then
                        line1 = Val(readBufferTmp)
                        readBufferTmp = ""
                        linecnt += 1

                    End If
                End If
            Next

            If linecnt = 0 Then
                readBuffer = readBufferTmp
                linecnt += 1

            ElseIf linecnt = 1 Then
                line1 = Val(readBufferTmp)
                linecnt += 1

            ElseIf linecnt = 2 Then
                line2 = Val(readBufferTmp)
                linecnt += 1

            End If
            Select Case readBuffer
                Case "I"        ' Insert
                    insert()

                Case "P"        ' Print
                    printl(Val(line1), Val(line2))

                Case "PN"       ' Print All
                    print(1)

                Case "PP"       ' Print Without Numbering
                    print(0)

                Case "M"        ' Modify
                    modify(Val(line1), 0)

                Case "ML"       ' Multiline Modify
                    modify(Val(line1), 1)

                Case "R"        ' Remove
                    remove(line1, line2)

                Case "A"        ' Append
                    append(line1, 0)

                Case "AN"       ' Multiline Append
                    append(line1, 1)

                Case "HELP"
                    help()

                Case "H"
                    help()

                Case "?"
                    help()

                Case "X"        ' Exit
                    Exit Do

                Case Chr(24)
                    Exit Do

                Case "S"
                    save()

            End Select
        Loop
    End Sub

    Sub insert()
        Do While (1)
            Dim readBuffer As String = ""
            Console.Write("I " & textBuffer.Length - 1 & Chr(9) & ">")
            readBuffer = Console.ReadLine()

            If readBuffer = Chr(24) Then
                Exit Sub
            End If

            Array.Resize(textBuffer, textBuffer.Length + 1)

            textBuffer(textBuffer.Length - 2) = readBuffer

        Loop
    End Sub

    Sub printl(ByVal line1 As Integer, ByVal line2 As Integer)
        If line2 = 0 Then
            line2 = line1
        End If

        If line2 > textBuffer.Length Then
            line2 = textBuffer.Length
        End If

        Dim cnt As Integer = line1
        Do Until (cnt > line2)
            Console.WriteLine(cnt & Chr(9) & "|" & textBuffer(cnt))
            cnt += 1
        Loop

    End Sub

    Sub print(ByVal isLineNum As Boolean)

        Dim cnt As Integer = 0
        If isLineNum = True Then
            Do Until (cnt = textBuffer.Length)
                Console.WriteLine(cnt & Chr(9) & "|" & textBuffer(cnt))
                cnt += 1
            Loop
        Else
            Do Until (cnt = textBuffer.Length)
                Console.WriteLine(textBuffer(cnt))
                cnt += 1
            Loop
        End If
        
    End Sub

    Sub modify(ByVal line1 As Integer, ByVal isMultiLine As Boolean)

        If line1 > textBuffer.Length Then
            Exit Sub
        End If

        Do
            Dim tmpLine As String = ""

            Console.WriteLine("M " & line1 & Chr(9) & "|" & textBuffer(line1))
            Console.Write("  " & line1 & Chr(9) & ">")
            tmpLine = Console.ReadLine()

            If tmpLine = Chr(24) Then
                Exit Sub
            End If

            textBuffer(line1) = tmpLine
            line1 += 1
        Loop While (isMultiLine And line1 < textBuffer.Length)
    End Sub

    Sub remove(ByVal line1 As Integer, ByVal line2 As Integer)

        line2 += 1

        Dim gap As Integer = line2 - line1

        Do Until (line1 >= textBuffer.Length - gap)

            textBuffer(line1) = textBuffer(line1 + gap)
            line1 += 1

        Loop

        Array.Resize(textBuffer, textBuffer.Length - gap)
    End Sub

    Sub append(ByVal line1 As Integer, ByVal newLine As Boolean)

        Dim gap As Integer = 0

        Do
            Dim readBuffer As String = ""
            Console.Write("A " & line1 + gap & Chr(9) & ">")
            readBuffer = Console.ReadLine()

            If readBuffer = Chr(24) Then
                Exit Do
            End If

            Array.Resize(appendBuffer, appendBuffer.Length + 1)

            appendBuffer(appendBuffer.Length - 2) = readBuffer

            gap += 1

            If newLine = False Then
                Exit Do
            End If

        Loop While (1)

        Array.Resize(textBuffer, textBuffer.Length + gap)

        Dim cnt As Integer = textBuffer.Length - 1

        Do Until (cnt < line1 + gap)
            textBuffer(cnt) = textBuffer((cnt - gap))
            cnt -= 1
        Loop

        Do Until (cnt < line1)
            textBuffer(cnt) = appendBuffer(gap - 1)
            gap -= 1
            cnt -= 1
        Loop

        Array.Resize(appendBuffer, 1)

    End Sub

    Sub help()
        Console.WriteLine("Enter a command from the following list")
        Console.WriteLine("To exit from a mode, press Ctrl + X and then after ^X printed on the console, press Enter")
        Console.WriteLine("")
        Console.WriteLine("I    -> Insert.")
        Console.WriteLine("        Create a new line at the end of the current document.")
        Console.WriteLine("P    -> Print (P <start> <end>) or (P <Line_to_Print>).")
        Console.WriteLine("PN   -> Print the whole document.")
        Console.WriteLine("PP   -> Print the whole document without line numbers.")
        Console.WriteLine("M    -> Modify a line.")
        Console.WriteLine("ML   -> Modify starting from the given line and go down line by line.")
        Console.WriteLine("R    -> Remove a line (R <line>)")
        Console.WriteLine("        Remove multiple lines at once R <start> <end>")
        Console.WriteLine("A    -> Append a new line in the given place (A <line>)")
        Console.WriteLine("AN   -> Append multiple new lines from the given place (AN <line>)")
        Console.WriteLine("S    -> Save the document")
        Console.WriteLine("X    -> Exit")
        Console.WriteLine("")
    End Sub

    Sub save()
        Dim textTmp As String = ""

        If filename = "" Then
            Console.Write("Save As >")
            filename = Console.ReadLine

            If filename = "" Then
                Console.WriteLine("No file name detected!")
                Exit Sub

            End If
        End If

        fileloc = CurDir() & "\" & filename

        If My.Computer.FileSystem.FileExists(fileloc) Then
            My.Computer.FileSystem.DeleteFile(fileloc)
        End If
        For Each x As String In textBuffer
            textTmp = textTmp & x & Chr(13) & Chr(10)

        Next

        Dim tmpBin(textTmp.Length) As Byte
        Dim cnt As Integer = 0

        For Each x As Char In textTmp
            tmpBin(cnt) = Asc(x)
            cnt += 1
        Next
        Array.Resize(tmpBin, tmpBin.Length - 3)
        My.Computer.FileSystem.WriteAllBytes(fileloc, tmpBin, False)



    End Sub
End Module
