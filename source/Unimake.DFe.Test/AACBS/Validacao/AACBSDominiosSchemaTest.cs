using System.Globalization;
using Unimake.Business.DFe.Servicos;
using Xunit;

namespace Unimake.DFe.Test.AACBS.Validacao
{
    [Trait("DFe", "AACBS")]
    public class AACBSDominiosSchemaTest
    {
        public static TheoryData<TipoConsultaAACBS, string, int, bool> CodigosDoContrato
        {
            get
            {
                var dados = new TheoryData<TipoConsultaAACBS, string, int, bool>();
                foreach (var familia in AACBSDominiosContrato.Familias)
                {
                    foreach (var origem in AACBSDominiosContrato.Origens(familia)) dados.Add(familia, "origem", origem, true);
                    foreach (var documento in AACBSDominiosContrato.Documentos) dados.Add(familia, "documento", documento, true);
                    foreach (var origem in AACBSDominiosContrato.OrigensInvalidas(familia)) dados.Add(familia, "origem", origem, false);
                    foreach (var documento in AACBSDominiosContrato.DocumentosInvalidos) dados.Add(familia, "documento", documento, false);
                }
                return dados;
            }
        }

        [Theory]
        [MemberData(nameof(CodigosDoContrato))]
        public void XsdIndependenteEEnvelopeRestringemCadaFamiliaAoDominioAtual(
            TipoConsultaAACBS familia, string campo, int codigo, bool aceito)
        {
            var raiz = "retArquivo" + familia;
            var arquivo = AACBSFixture.Carregar(raiz);
            var lista = familia == TipoConsultaAACBS.Debitos ? "debitos" : "creditos";
            AACBSFixture.Procurar(arquivo, "apuracao/item[1]/" + lista + "/item[1]/" + campo).InnerText = codigo.ToString(CultureInfo.InvariantCulture);

            var independente = AACBSFixture.ValidarSchemaDe(arquivo, raiz);
            var envelope = AACBSFixture.ValidarSchemaDe(AACBSFixture.EnveloparArquivo(arquivo), "retBaixarArquivoRetorno");

            Assert.Equal(aceito, independente.Success);
            Assert.Equal(aceito, envelope.Success);
        }
    }
}
