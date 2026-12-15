using System;
using System.Collections.Generic;
using System.IO;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;

namespace Unimake.DFe.Test.NFe.Utilitarios;

/// <summary>
/// Verifica a distinção entre zero informado e ausência do segmento VB01 no TXT.
/// </summary>
[Trait("DFe", "NFe")]
public class NFeTxtValorItemZeroTest
{
    [Theory]
    [InlineData(null, null)]
    [InlineData("", null)]
    [InlineData("   ", null)]
    [InlineData("0.00", "0.00")]
    [InlineData("0", "0.00")]
    [InlineData("15.00", "15.00")]
    public void Vb01DeveDistinguirZeroExplicitoDeValorAusente(string valorTxt, string valorXml)
    {
        var origem = Path.Combine(Environment.CurrentDirectory, @"NFe\Resources\Txt",
            "000024855-simples-nacional-totais-nfe.txt");
        var linhas = new List<string>();
        foreach (var linha in File.ReadAllLines(origem))
        {
            linhas.Add(linha);
            if (linha.StartsWith("UB132|", StringComparison.Ordinal) && valorTxt != null)
            {
                linhas.Add("VB01|" + valorTxt + "|");
            }
        }

        var arquivo = Path.GetTempFileName();
        try
        {
            File.WriteAllLines(arquivo, linhas);
            var resultado = new NFeTxtConverter().Converter(arquivo);
            Assert.True(resultado.Sucesso, resultado.MensagemErro);

            var xml = new XmlDocument();
            xml.LoadXml(Assert.Single(resultado.Documentos).Xml);
            Assert.Equal(valorXml, xml.SelectSingleNode("//*[local-name()='det']/*[local-name()='vItem']")?.InnerText);

            var validacao = new ValidarSchema();
            validacao.Validar(xml, "NFe.nfe_v4.00.xsd", "http://www.portalfiscal.inf.br/nfe");
            Assert.False(validacao.Success);
            Assert.Contains("Signature", validacao.ErrorMessage);
        }
        finally
        {
            File.Delete(arquivo);
        }
    }
}
