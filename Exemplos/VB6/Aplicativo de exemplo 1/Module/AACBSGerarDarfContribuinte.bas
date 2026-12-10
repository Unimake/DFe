Attribute VB_Name = "modAACBSGerarDarfContribuinte"
Option Explicit

' PCONT abre um pedido assincrono para o periodo MM/AAAA informado.
Public Function AACBSGerarDarfContribuinte(ByVal Contexto As CAACBSContexto, Optional ByVal Fabrica As Object = Nothing) As CAACBSResultado
    Dim Exemplo As CAACBSExemplo, Resultado As CAACBSResultado
    Dim Configuracao As Object, Modelo As Object, Servico As Object, Retorno As Object
    Set Exemplo = New CAACBSExemplo
    Exemplo.Inicializar Contexto, Fabrica
    Exemplo.ValidarBase Contexto.Cnpj
    Exemplo.ValidarOpcaoPagamento Contexto.OpcaoPagamento
    If Contexto.OpcaoPagamento = "PAGAMENTO_PARCIAL" Then
        Exemplo.ValidarValorParcial Contexto.ValorParcial
    End If
    Set Configuracao = Exemplo.CriarConfiguracao(Contexto, True)
    Set Modelo = Exemplo.Criar("Unimake.Business.DFe.Xml.AACBS.GerarDarfContribuinte")
    Modelo.Versao = "1.00"
    Modelo.Cnpj = Contexto.Cnpj
    Modelo.UrlRetorno = ""
    Modelo.Pa = Contexto.Pa ' A DLL valida o periodo e os demais campos do XML.
    Modelo.OpcaoPagamento = Contexto.OpcaoPagamento
    If Contexto.OpcaoPagamento = "PAGAMENTO_PARCIAL" Then
        Modelo.ValorDarfParcialField = Contexto.ValorParcial ' String XML exata.
    End If
    Set Servico = Exemplo.ExecutarServico("Unimake.Business.DFe.Servicos.AACBS.GerarDarfContribuinte", Modelo, Configuracao)
    Set Resultado = Exemplo.RetornoFiscal(Servico)
    Set Retorno = Exemplo.LerResultado(Servico)
    Resultado.Tiquete = Exemplo.Texto(Retorno.TiqueteSolicitacao)
    Set AACBSGerarDarfContribuinte = Resultado
End Function
