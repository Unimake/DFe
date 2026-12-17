using System;
using System.IO;
using System.Linq;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;

namespace Unimake.DFe.Test.NFe.Utilitarios;

/// <summary>
/// Confere os campos opcionais e obrigatórios de I25 nas importações por DUImp e DI.
/// </summary>
[Trait("DFe", "NFe")]
public class NFeTxtDuimpTest
{
    private static NFeTxtConversaoResultado Converter(string adicao)
    {
        var origem = Path.Combine(Environment.CurrentDirectory, @"NFe\Resources\Txt",
            "000047246-importacao-quatro-itens-nfe.txt");
        var linhas = File.ReadAllLines(origem);
        var indice = Array.FindIndex(linhas, linha => linha.StartsWith("I25|", StringComparison.Ordinal));
        Assert.True(indice >= 0);
        linhas[indice] = adicao;

        var arquivo = Path.GetTempFileName();
        try
        {
            File.WriteAllLines(arquivo, linhas);
            return new NFeTxtConverter().Converter(arquivo);
        }
        finally
        {
            File.Delete(arquivo);
        }
    }

    [Theory]
    [InlineData("I25||1|FAB|", null, "1", "FAB", null, null)]
    [InlineData("I25||12345|FAB|||", null, "12345", "FAB", null, null)]
    [InlineData("I25|7|1|FAB|1.25|12345678901234567890|", "7", "1", "FAB", "1.25", "12345678901234567890")]
    public void I25DeveOmitirCamposVaziosEPreservarOsPreenchidos(
        string adicao, string numeroEsperado, string sequencialEsperado, string fabricanteEsperado,
        string descontoEsperado, string drawbackEsperado)
    {
        var resultado = Converter(adicao);
        Assert.True(resultado.Sucesso, resultado.MensagemErro);

        var xml = new XmlDocument();
        xml.LoadXml(Assert.Single(resultado.Documentos).Xml);
        var primeiro = xml.SelectNodes("//*[local-name()='det']/*[local-name()='prod']/*[local-name()='DI']/*[local-name()='adi']")
            .Cast<XmlNode>().First();
        Assert.Equal(numeroEsperado, primeiro.SelectSingleNode("*[local-name()='nAdicao']")?.InnerText);
        Assert.Equal(sequencialEsperado, primeiro.SelectSingleNode("*[local-name()='nSeqAdic']")?.InnerText);
        Assert.Equal(fabricanteEsperado, primeiro.SelectSingleNode("*[local-name()='cFabricante']")?.InnerText);
        Assert.Equal(drawbackEsperado, primeiro.SelectSingleNode("*[local-name()='nDraw']")?.InnerText);
        Assert.Equal(descontoEsperado, primeiro.SelectSingleNode("*[local-name()='vDescDI']")?.InnerText);

        var validacao = new ValidarSchema();
        validacao.Validar(xml, "NFe.nfe_v4.00.xsd", "http://www.portalfiscal.inf.br/nfe");
        Assert.False(validacao.Success);
        var erros = validacao.ErrorMessage
            .Split(new[] { "\r\n", "\n" }, StringSplitOptions.RemoveEmptyEntries)
            .Where(linha => !linha.StartsWith("Início da validação", StringComparison.Ordinal) &&
                            !linha.StartsWith("...Final da validação", StringComparison.Ordinal))
            .ToArray();
        var erro = Assert.Single(erros);
        Assert.Contains(" Erro: ", erro);
        Assert.Contains("Signature", erro);
    }

    [Theory]
    [InlineData("I25|0|1|FAB|||", "nAdicao")]
    [InlineData("I25||0|FAB|||", "nSeqAdic")]
    [InlineData("I25|||FAB|||", "nSeqAdic")]
    [InlineData("I25||1||||", "cFabricante")]
    [InlineData("I25||||||", "nSeqAdic")]
    [InlineData("I25|1000|1|FAB|||", "nAdicao")]
    [InlineData("I25||100000|FAB|||", "nSeqAdic")]
    [InlineData("I25||1|FAB||123456789012345678901|", "nDraw")]
    public void I25DeveCriticarCamposObrigatoriosOuForaDoLimite(string adicao, string campo)
    {
        var resultado = Converter(adicao);
        Assert.False(resultado.Sucesso);
        Assert.Contains(campo, resultado.MensagemErro);
    }
}
