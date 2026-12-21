using Microsoft.VisualStudio.TestTools.UnitTesting;
using SafetyFirst.Numbers;

namespace SafetyFirst.CSharp.Specs {
  [TestClass]
  public class FiniteFloatSpec {
    [TestMethod]
    public void ConvertsImplicitlyToDouble() {
      FiniteFloat x = FiniteFloatModule.assume(1.5);
      double d = x;
      Assert.AreEqual(1.5, d);
    }
  }
}
