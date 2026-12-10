using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;

namespace Unimake.DFe.Test.CTe.Servicos
{
    [Trait("DFe", "CTe")]
    public class ConsultaCadastroCnpjWsTest : ConsultaCadastroAlternativaTestBase
    {
        protected override TipoDFe TipoDocumento => TipoDFe.CTe;

        protected override Business.DFe.Servicos.NFe.ConsultaCadastro CriarServico(ConsCad xml, Configuracao configuracao) =>
            new Business.DFe.Servicos.CTe.ConsultaCadastro(xml, configuracao);

        [Fact]
        public void PreservaRotaFiscalDoRioGrandeDoSulHerdadaDaSvrs() =>
            VerificarRotaFiscal(UFBrasil.RS, "https://cad.svrs.rs.gov.br/ws/cadconsultacadastro/cadconsultacadastro4.asmx");
    }
}
