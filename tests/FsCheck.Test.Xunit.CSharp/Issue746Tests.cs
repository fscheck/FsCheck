using FsCheck.Fluent;
using Xunit;

public class Issue746Tests
{
    [Fact]
    public void ToArbitraryAcceptsACustomShrinkerAsAnExtensionMethod()
    {
        var arbitrary = Gen.Constant(10).ToArbitrary(value => new[] { value / 2, 0 });

        var sample = Assert.Single(arbitrary.Generator.Sample(1));
        Assert.Equal(10, sample);
        Assert.Equal(new[] { 5, 0 }, arbitrary.Shrinker(sample));
    }
}
