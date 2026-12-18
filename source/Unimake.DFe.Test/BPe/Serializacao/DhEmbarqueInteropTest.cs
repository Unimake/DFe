#if INTEROP
using System;
using System.Reflection;
using System.Runtime.InteropServices;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Xml.BPe;
using Xunit;

namespace Unimake.DFe.Test.BPe.Serializacao
{
    [CollectionDefinition("Fuso horário do processo", DisableParallelization = true)]
    public class ColecaoFusoHorarioDoProcesso
    {
    }

    [Collection("Fuso horário do processo")]
    public class DhEmbarqueInteropTest
    {
        private const string NS = "http://www.portalfiscal.inf.br/bpe";

        [Theory]
        [Trait("DFe", "BPe")]
        [InlineData("Eastern Standard Time", "2026-11-01T01:30:00-04:00", "2026-11-01T05:30:00+00:00")]
        [InlineData("Eastern Standard Time", "2026-11-01T01:30:00-05:00", "2026-11-01T06:30:00+00:00")]
        [InlineData("India Standard Time", "2026-07-06T17:30:00-04:00", "2026-07-06T21:30:00+00:00")]
        public void CopiaViaDatePreservaOInstanteEValidaOXml(string fusoLocal, string dataOriginal, string dataUtc)
        {
            var fuso = TimeZoneInfo.FindSystemTimeZoneById(fusoLocal);

            // O .NET no Windows obtém o fuso do sistema. Substitui apenas o cache deste processo.
            var cache = typeof(TimeZoneInfo).GetField("s_cachedData", BindingFlags.Static | BindingFlags.NonPublic).GetValue(null);
            var campoFusoLocal = cache.GetType().GetField("_localTimeZone", BindingFlags.Instance | BindingFlags.NonPublic);
            var fusoOriginal = campoFusoLocal.GetValue(cache);
            try
            {
                campoFusoLocal.SetValue(cache, fuso);
                Assert.Equal(fuso, TimeZoneInfo.Local);

                var original = new EvConfirmacaoEmbarque { NProt = "035260000000001", DhEmbarqueField = dataOriginal };
                var copia = new EvConfirmacaoEmbarque { NProt = original.NProt, DhEmbarque = CopiarViaDate(original.DhEmbarque) };

                var xml = copia.GerarXML();
                var validador = new ValidarSchema();
                validador.Validar(xml, "BPe.evConfirmacaoEmb_v1.00.xsd", NS);
                Assert.True(validador.Success, validador.ErrorMessage);
                Assert.Equal(dataUtc, xml.DocumentElement["dhEmbarque", NS].InnerText);
                Assert.Equal(dataOriginal, original.GerarXML().DocumentElement["dhEmbarque", NS].InnerText);
            }
            finally
            {
                campoFusoLocal.SetValue(cache, fusoOriginal);
            }
        }

        private static DateTime CopiarViaDate(DateTime data)
        {
            if (!OperatingSystem.IsWindows())
            {
                return DateTime.FromOADate(data.ToOADate());
            }

            var variant = Marshal.AllocHGlobal(24);
            try
            {
                Marshal.GetNativeVariantForObject(data, variant);
                Assert.Equal(VarEnum.VT_DATE, (VarEnum)Marshal.ReadInt16(variant));
                return (DateTime)Marshal.GetObjectForNativeVariant(variant);
            }
            finally
            {
                Marshal.FreeHGlobal(variant);
            }
        }
    }
}
#endif
