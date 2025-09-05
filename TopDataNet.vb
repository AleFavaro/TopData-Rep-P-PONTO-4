Option Strict Off
Option Explicit On
Imports System
Imports System.Runtime.InteropServices
Imports System.ComponentModel
Imports System.Data
Imports System.Diagnostics
Imports System.IO
Imports System.Text
Imports Sdk_Inner_Rep
Imports Microsoft.VisualBasic.Devices
Imports System.Runtime.Remoting.Messaging

Public Class TopLog
    Private Shared clogFile As String = "TopData_Net.log"

    Public Shared Sub Registra(cMensagemLog As String)
        ' Usar 'Using' garante que o StreamWriter seja fechado e descartado mesmo se ocorrerem erros.
        Using writer As New StreamWriter(clogFile, True)
            writer.WriteLine($"{DateTime.Now:yyyy-MM-dd HH:mm:ss} - {cMensagemLog}")
        End Using
    End Sub
End Class

Public Class TopDataNet

    Private Declare Sub Sleep Lib "kernel32" (dwMilliseconds As Long)

    Public Function ColetaAfd(cIP As String, cPorta As String, cCpfRsp As String, nNsr As Integer)

        'Cria uma instância da classe InnerRepPlusSDK
        Dim oRep As InnerRepPlusSDK
        oRep = New InnerRepPlusSDK()

        Dim nConn, nStatus, nVezes, nResColeta As Integer
        Dim bUltimoNsr As Boolean
        Dim cMensagem, cLinha As String
        cMensagem = ""
        bUltimoNsr = False

        'Define os parâmetros de comunicação com o REP
        nConn = oRep.DefinirParametrosComunicacao(cCpfRsp, cIP, "**AUTENTICACAO**")
        If nConn = 0 Then
            TopLog.Registra("Parametros de comunicação definidos com sucesso - IP = " + cIP)

            'Define que o REP ira iniciar a comunicacao passando os parametros Porta do PC onde o rep ira comunicar e o tempo em segundos para cada conexao */
            nConn = oRep.DefinirRepIniciaConexao(cPorta, 30)
            If nConn = 0 Then
                TopLog.Registra("Definida Comunicação com o REP - Porta = " + cPorta)

                'Loop até receber o último NSR
                While (bUltimoNsr = False)

                    'Solicita os Registros de forma incremental...
                    nNsr += 1
                    nConn = oRep.SolicitarRegistroNsr(nNsr)

                    'Verifica a conexÃ£o com o REP
                    If nConn = 0 Then
                        TopLog.Registra("Solicitado Registro - Nsr =" + Str(nNsr))

                        'Solicita o Status da Leitura..
                        nStatus = oRep.LerStatusColeta()
                        nVezes = 0

                        'Enquanto Status da leitura estiver em Andamento (1) verifica o status novamente..
                        While (nStatus < 2 And nVezes < 1000)
                            Sleep(250)
                            nStatus = oRep.LerStatusColeta()
                            nVezes += 1
                        End While
                        TopLog.Registra("Status da coleta =" + Str(nStatus) + " - Tentativas =" + Str(nVezes))

                        'Status da coleta recebido, verifica se recebeu o registro com sucesso
                        If (nStatus = 2 Or nStatus = 3) Then

                            'Recebe o resultado da leitura
                            nResColeta = oRep.LerResultadoColeta()
                            TopLog.Registra("Resultado da Coleta =" + Str(nResColeta))

                            'Faz a leitura do registro
                            cLinha = oRep.LerRegistroLinha()

                            'Incrementa o registro ao arquivo final
                            If cLinha <> "" Then
                                cMensagem += cLinha
                            Else
                                TopLog.Registra("Linha do Registro em branco - Nsr =" + Str(nNsr))
                            End If

                        End If

                        'Se o status da coleta foi finalizado com ultimo registro, ou se a coleta não possui registros, sai do laço.
                        If nStatus >= 3 Then
                            bUltimoNsr = True
                            Select Case nStatus
                                Case 3
                                    TopLog.Registra("Último registro contido na memória - Nsr =" + Str(nNsr))
                                Case 4
                                    TopLog.Registra("O registro não foi localizado - Nsr =" + Str(nNsr))
                                Case Else
                                    TopLog.Registra("Retorno de Status não documentado - Status =" + Str(nStatus) + " - Nsr =" + Str(nNsr))
                            End Select
                        End If

                    Else
                        cMensagem = "Erro ao solicitar o registro - Nsr" + Str(nNsr)
                        TopLog.Registra(cMensagem)
                    End If

                End While

                'Fecha a conexão com o REP
                oRep.FinalizarLeitura()
                TopLog.Registra("Leitura Finalizada")

            Else
                cMensagem = "Erro na configuração da Conexão para coleta das marcações"
                TopLog.Registra(cMensagem)
            End If
        Else
            Select Case nConn
                Case 1
                    cMensagem = "Erro na configuração do IP para coleta das marcações"
                    TopLog.Registra(cMensagem)
                Case 2
                    cMensagem = "Erro na configuração da Chave de Comunicação para coleta das marcações"
                    TopLog.Registra(cMensagem)
                Case 6
                    cMensagem = "Erro na configuração do CPF do Responsável para coleta das marcações"
                    TopLog.Registra(cMensagem)
                Case Else
                    cMensagem = "Erro número" + Str(nConn) + " na configuração para coleta das marcações"
                    TopLog.Registra(cMensagem)
            End Select
        End If

        If cMensagem = "" Then
            cMensagem = "Erro ao tentar fazer a coleta dos registros no REP - Status da Coleta =" + Str(nStatus)
            TopLog.Registra(cMensagem)
        End If

        Return cMensagem

    End Function

    Public Function IncluiFuncionario(cIP As String, cPorta As String, cCpfRsp As String, cNome As String, cPis As String, cCartao As String)

        Dim oRep As InnerRepPlusSDK
        oRep = New InnerRepPlusSDK()

        Dim nConn As Integer
        Dim cMensagem As String
        cMensagem = ""

        nConn = oRep.DefinirParametrosComunicacao(cCpfRsp, cIP, "**AUTENTICACAO**")
        If nConn = 0 Then
            nConn = oRep.DefinirRepIniciaConexao(cPorta, 5)
            If nConn = 0 Then
                oRep.InicializarListaEmpregados()
                nConn = oRep.IncluirEmpregadosLista(cNome, cPis, cCartao, cCartao, cCartao, Left(cNome, 16), Left(cPis, 4), True)
                If nConn = 0 Then
                    nConn = oRep.EnviarListaIndividualEmpregados()
                    If nConn = 1 Then
                        cMensagem = "Erro no envio dos dados para incluir o funcionário"
                    End If
                Else
                    Select Case nConn
                        Case nConn = 1
                            cMensagem = "Erro no cadastro do Nome"
                        Case nConn = 2
                            cMensagem = "Erro no cadastro do PIS/CPF"
                        Case nConn = 3
                            cMensagem = "Erro no cadastro do cartão ponto"
                        Case nConn = 4
                            cMensagem = "Erro no cadastro do nome de exibição"
                        Case nConn = 5
                            cMensagem = "Erro na entrada via teclado"
                        Case nConn = 6
                            cMensagem = "Erro no cadastro da senha"
                        Case nConn = 7
                            cMensagem = "Erro no cadastro da verificação biométrica"
                        Case nConn = 8
                            cMensagem = "Erro de PIS/CPF repetido"
                        Case nConn = 9
                            cMensagem = "Erro de cartão ponto repetido"
                        Case nConn = 10
                            cMensagem = "Erro de limite de empregados"
                        Case nConn = 11
                            cMensagem = "Erro de conversão"
                        Case nConn = 12
                            cMensagem = "Erro de cartão de aproximação repetido"
                        Case nConn = 13
                            cMensagem = "Erro de número de teclado repetido"
                        Case nConn = 14
                            cMensagem = "Erro de cadastro de cartão de aproximação"
                        Case nConn = 15
                            cMensagem = "Erro de caracteres inválidos no nome"
                        Case nConn = 16
                            cMensagem = "Erro de caracteres inválidos no nome de exibição"
                    End Select
                End If
            Else
                cMensagem = "Erro na configuração da Conexão para incluir o funcionário"
            End If
        Else
            Select Case nConn
                Case nConn = 1
                    cMensagem = "Erro na configuração do IP para incluir o funcionário"
                Case nConn = 2
                    cMensagem = "Erro na configuração da Chave de Comunicação para incluir o funcionário"
                Case nConn = 6
                    cMensagem = "Erro na configuração do CPF do Responsável para incluir o funcionário"
            End Select
        End If

        Return cMensagem

    End Function

    Public Function ExcluiFuncionario(cIP As String, cPorta As String, cCpfRsp As String, cPis As String)

        Dim oRep As InnerRepPlusSDK
        oRep = New InnerRepPlusSDK()

        Dim nConn As Integer
        Dim cMensagem As String
        cMensagem = ""

        nConn = oRep.DefinirParametrosComunicacao(cCpfRsp, cIP, "**AUTENTICACAO**")
        If nConn = 0 Then
            nConn = oRep.DefinirRepIniciaConexao(cPorta, 120)
            If nConn = 0 Then
                oRep.InicializarListaEmpregados()
                nConn = oRep.IncluirPisEmpregadoListaExclusao(cPis)
                If nConn = 0 Then
                    nConn = oRep.EnviarListaExclusaoEmpregados()
                    If nConn = 1 Then
                        cMensagem = "Erro no envio da solicitação ao REP para excluir o funcionário"
                    End If
                Else
                    If nConn = 2 Then
                        cMensagem = "Erro no cadastro do PIS/CPF ao excluir o funcionário"
                    End If
                End If
            Else
                cMensagem = "Erro na configuração da Conexão para excluir o funcionário"
            End If
        Else
            Select Case nConn
                Case nConn = 1
                    cMensagem = "Erro na configuração do IP para excluir o funcionário"
                Case nConn = 2
                    cMensagem = "Erro na configuração da Chave de Comunicação para excluir o funcionário"
                Case nConn = 6
                    cMensagem = "Erro na configuração do CPF do Responsável para excluir o funcionário"
            End Select
        End If

        Return cMensagem

    End Function

    Public Function AcertaHora(cIP As String, cPorta As String, cCpfRsp As String)

        Dim oRep As InnerRepPlusSDK
        oRep = New InnerRepPlusSDK()

        Dim nConn As Integer
        Dim cMensagem As String
        cMensagem = ""

        nConn = oRep.DefinirParametrosComunicacao(cCpfRsp, cIP, "**AUTENTICACAO**")
        If nConn = 0 Then
            nConn = oRep.DefinirRepIniciaConexao(cPorta, 5)
            If nConn = 0 Then
                nConn = oRep.EnviarRelogio()
                Select Case nConn
                    Case nConn = 1
                        cMensagem = "Erro no envio da data e hora"
                    Case nConn = 4
                        cMensagem = "Erro aguardando resposta do REP no envio da data e hora'"
                End Select
            Else
                cMensagem = "Erro na configuração da conexão para envio da date e hora"
            End If
        Else
            Select Case nConn
                Case nConn = 1
                    cMensagem = "Erro na configuração do IP para envio da date e hora"
                Case nConn = 2
                    cMensagem = "Erro na configuração da Chave de Comunicação para envio da date e hora"
                Case nConn = 6
                    cMensagem = "Erro na configuração do CPF do Responsável para envio da date e hora"
            End Select
        End If

        Return cMensagem

    End Function

End Class
