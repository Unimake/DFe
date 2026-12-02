Attribute VB_Name = "modAACBSAutenticar"
Option Explicit

' Diagnostico opcional; as consultas autenticam automaticamente na DLL.
Public Function AACBSAutenticar(ByVal Contexto As CAACBSContexto, Optional ByVal Fabrica As Object = Nothing) As CAACBSResultado
    Dim Exemplo As CAACBSExemplo, Resultado As CAACBSResultado
    Dim Configuracao As Object, Modelo As Object, Servico As Object, Retorno As Object
    Dim Codigo As String
    Set Exemplo = New CAACBSExemplo
    Exemplo.Inicializar Contexto, Fabrica
    Set Resultado = New CAACBSResultado
    Set Configuracao = Exemplo.CriarConfiguracao(Contexto, True)
    Set Modelo = Exemplo.Criar("Unimake.Business.DFe.Xml.AACBS.Autenticar")
    Modelo.Versao = "1.00"
    Set Servico = Exemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.Autenticar", Modelo, Configuracao)
    Set Retorno = Exemplo.LerResultado(Servico)
    ' Nome reservado no VB6: resolver o membro COM pelo nome literal.
    Codigo = Exemplo.Texto(CallByName(Retorno, "Error", VbGet))
    Resultado.HttpStatusCode = CLng(Servico.HttpStatusCode)
    Resultado.CodigoOAuth = Exemplo.CodigoOAuthSeguro(Codigo)
    If Len(Codigo) = 0 Then
        If Len(Trim$(Exemplo.Texto(Retorno.AccessToken))) > 0 Then
            Resultado.TokenDisponivel = (StrComp(Exemplo.Texto(Retorno.TokenType), "Bearer", vbTextCompare) = 0)
        End If
    End If
    ' Nunca ler RetornoWSString/ErrorDescription/ErrorUri nem retornar o token.
    Set AACBSAutenticar = Resultado
End Function
