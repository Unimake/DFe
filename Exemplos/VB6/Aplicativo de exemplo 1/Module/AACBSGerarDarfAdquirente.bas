Attribute VB_Name = "modAACBSGerarDarfAdquirente"
Option Explicit

' RAD abre um pedido assincrono. O XML retornado e um recibo, nao uma guia.
Public Function AACBSGerarDarfAdquirente(ByVal Contexto As CAACBSContexto, Optional ByVal Fabrica As Object = Nothing) As CAACBSResultado
    Dim Exemplo As CAACBSExemplo, Resultado As CAACBSResultado
    Dim Configuracao As Object, Modelo As Object, Servico As Object, Retorno As Object
    Dim Indice As Long
    Set Exemplo = New CAACBSExemplo
    Exemplo.Inicializar Contexto, Fabrica
    Exemplo.ValidarBase Contexto.Cnpj
    Exemplo.ValidarOpcaoPagamento Contexto.OpcaoPagamento
    If Contexto.ChavesDFE Is Nothing Then
        Err.Raise 5, "AACBS.GerarDarfAdquirente", "Informe de 1 a 99 chaves DF-e no RAD."
    End If
    If Contexto.ChavesDFE.Count < 1 Or Contexto.ChavesDFE.Count > 99 Then
        Err.Raise 5, "AACBS.GerarDarfAdquirente", "Informe de 1 a 99 chaves DF-e no RAD."
    End If
    For Indice = 1 To Contexto.ChavesDFE.Count
        If VarType(Contexto.ChavesDFE(Indice)) <> vbString Then
            Err.Raise 5, "AACBS.GerarDarfAdquirente", "Informe cada chave DF-e como texto."
        End If
    Next Indice
    If Contexto.OpcaoPagamento = "PAGAMENTO_PARCIAL" Then
        If Contexto.ValoresParciais Is Nothing Then
            Err.Raise 5, "AACBS.GerarDarfAdquirente", "Informe um valor parcial para cada chave, na mesma ordem."
        End If
        If Contexto.ValoresParciais.Count <> Contexto.ChavesDFE.Count Then
            Err.Raise 5, "AACBS.GerarDarfAdquirente", "Informe um valor parcial para cada chave, na mesma ordem."
        End If
        For Indice = 1 To Contexto.ValoresParciais.Count
            Exemplo.ValidarValorParcial Contexto.ValoresParciais(Indice)
        Next Indice
    End If
    Set Configuracao = Exemplo.CriarConfiguracao(Contexto, True)
    Set Modelo = Exemplo.Criar("Unimake.Business.DFe.Xml.AACBS.GerarDarfAdquirente")
    Modelo.Versao = "1.00"
    Modelo.Cnpj = Contexto.Cnpj
    Modelo.UrlRetorno = ""
    Modelo.OpcaoPagamento = Contexto.OpcaoPagamento
    ' Tamanho Unicode e duplicidade de chaves sao validados pela DLL.
    For Indice = 1 To Contexto.ChavesDFE.Count
        Modelo.AddChaveDFE CStr(Contexto.ChavesDFE(Indice))
    Next Indice
    If Contexto.OpcaoPagamento = "PAGAMENTO_PARCIAL" Then
        For Indice = 1 To Contexto.ValoresParciais.Count
            Modelo.AddValorDarfParcial CStr(Contexto.ValoresParciais(Indice))
        Next Indice
    End If
    Set Servico = Exemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.GerarDarfAdquirente", Modelo, Configuracao)
    Set Resultado = Exemplo.RetornoFiscal(Servico)
    Set Retorno = Exemplo.LerResultado(Servico)
    Resultado.Tiquete = Exemplo.Texto(Retorno.TiqueteSolicitacao)
    ' HTTP 201 confirma somente a abertura. A aplicacao decide quando retomar.
    Set AACBSGerarDarfAdquirente = Resultado
End Function
