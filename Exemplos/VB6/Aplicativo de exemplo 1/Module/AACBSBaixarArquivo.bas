Attribute VB_Name = "modAACBSBaixarArquivo"
Option Explicit

' A URL assinada basta para o download: nao enviar credenciais OAuth.
Public Function AACBSBaixarArquivo(ByVal Contexto As CAACBSContexto, Optional ByVal Fabrica As Object = Nothing) As CAACBSResultado
    Dim Exemplo As CAACBSExemplo
    Dim Configuracao As Object, Modelo As Object, Servico As Object
    Set Exemplo = New CAACBSExemplo
    Exemplo.Inicializar Contexto, Fabrica
    Exemplo.ValidarBase Contexto.Cnpj
    Exemplo.ValidarTiquete Contexto.Tiquete
    If Contexto.TipoConsulta <> 1 And Contexto.TipoConsulta <> 2 And _
       Contexto.TipoConsulta <> 5 And Contexto.TipoConsulta <> 6 Then
        Err.Raise 5, "AACBS.BaixarArquivo", "Selecione debitos, creditos, DARF RAD ou DARF PCONT."
    End If
    If Len(Trim$(Contexto.UrlAssinada)) = 0 Then
        Err.Raise 5, "AACBS.BaixarArquivo", "Informe a URL assinada da solicitacao."
    End If
    Set Configuracao = Exemplo.CriarConfiguracao(Contexto, False)
    Set Modelo = Exemplo.Criar("Unimake.Business.DFe.Xml.AACBS.BaixarArquivoRetorno")
    Modelo.Versao = "1.00"
    Modelo.TipoConsulta = Contexto.TipoConsulta
    Modelo.Cnpj = Contexto.Cnpj
    Modelo.TiqueteSolicitacao = Contexto.Tiquete
    Modelo.UrlAssinada = Contexto.UrlAssinada
    If Len(Contexto.UrlAssinadaExpiraEm) > 0 Then
        Modelo.UrlAssinadaExpiraEmField = Contexto.UrlAssinadaExpiraEm
    End If
    Set Servico = Exemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.BaixarArquivoRetorno", Modelo, Configuracao)
    Set AACBSBaixarArquivo = Exemplo.RetornoFiscal(Servico)
End Function
