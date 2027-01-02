using System;
using System.Linq;
using System.Collections.Generic;
using System.Reflection;
using System.Diagnostics;
using NUnit.Framework;
using Utils;

namespace Test {
	[TestFixture]
	public class FileTypeDetectorTest {
		private static readonly string name = Assembly.GetExecutingAssembly().GetName().Name;
		private string filename = null;
		private string result = null;
		private const string format = @"unexpected result from FileTypeDetector: {0} = {1}";
		private FileTypeDetector fileTypeDetector = null;

		// https://docs.nunit.org/2.6.4/testCase.html
		// see also: https://docs.nunit.org/2.6.4/testContext.html
		[TestCase("basic.accdb", "access")]
		[TestCase("sample2.mdb", "access")]
		[TestCase("macro-enabled_workbook1.xlsm", "ooxml macro enabled excel")]
		[TestCase("BlkDia.vsd", "ole")]
		[TestCase("sample-presentation.pptx", "ooxml power point")]
		[TestCase("sample.vsdx", "ooxml visio")]
		public void test1(string filename, string kind) {
			fileTypeDetector = new FileTypeDetector(filename);
			result = fileTypeDetector.Detect();
			StringAssert.Contains(kind, result.ToLower(), String.Format(format, filename, result));
			System.Diagnostics.Debug.WriteLine("{0} is: {1}", filename, result);
		}
		
		[TestCase("basic.accdb", new string[]{ "access" })]
		[TestCase("sample2.mdb", new string[]{ "access" })]
		[TestCase("macro-enabled_workbook1.xlsm", new string[]{ "ooxml" })]
		[TestCase("BlkDia.vsd", new string[]{ "ole" })]
		[TestCase("sample.vsdx", new string[]{ "ooxml", "visio" })]
		[TestCase("sample-presentation.pptx", new string[]{ "ooxml", "power point" })]	
		public void test2(string filename, string[] kinds) {
			fileTypeDetector = new FileTypeDetector(filename);
			result = fileTypeDetector.Detect();
			Array.ForEach(kinds, (string kind) =>  StringAssert.Contains(kind, result.ToLower(), String.Format(format, filename, result)));
			System.Diagnostics.Debug.WriteLine("result: " + result);
		}
		
		[TestCase("basic.accdb", new string[]{ "access" })]
		[TestCase("sample2.mdb", new string[]{ "access" })]
		[TestCase("macro-enabled_workbook1.xlsm", new string[]{ "ooxml" })]
		[TestCase("BlkDia.vsd", new string[]{ "ole" })]
		[TestCase("sample.vsdx", new string[]{ "ooxml", "visio" })]
		[TestCase("sample-presentation.pptx", new string[]{ "ooxml", "power point" })]
		public void test3(string filename, string[] kinds) {
			fileTypeDetector = new FileTypeDetector(filename);
			result = fileTypeDetector.Detect();
			bool[] results = kinds.Select((string kind) => result.ToLower().Contains(kind)).ToArray();  
			Assert.That(results, Is.All.True);
			System.Diagnostics.Debug.WriteLine("result: " + result);
		}
		
		[TestCase("basic.accdb", new string[]{ "access" })]
		[TestCase("sample2.mdb", new string[]{ "access" })]
		[TestCase("macro-enabled_workbook1.xlsm", new string[]{ "ooxml" })]
		[TestCase("BlkDia.vsd", new string[]{ "ole" })]
		[TestCase("sample.vsdx", new string[]{ "ooxml", "visio" })]
		[TestCase("sample-presentation.pptx", new string[]{ "ooxml", "power point" })]

		public void test4(string filename, string[] kinds) {
			var detector = new FileTypeDetector(filename);
			string result = detector.Detect().ToLower();

			foreach (string kind in kinds) {
				StringAssert.Contains(kind, result,
					String.Format("{0}: expected '{1}', got '{2}'",
						filename, kind, result));
			}
			System.Diagnostics.Debug.WriteLine("result: " + result);
		}

		[Test]
		public void Test6() {
			string[,] cases = {
				{ "BlkDia.vsd", "ole" },
				{ "sample-presentation.pptx", "ooxml power point" },
				{ "sample.vsdx", "ooxml visio" },
				{ "basic.accdb", "access" },
				{ "sample2.mdb", "access" },
				{ "macro-enabled_workbook1.xlsm", "ooxml macro enabled excel" }
			};

			for (int i = 0; i < cases.GetLength(0); i++) {
				string filename = cases[i, 0];
				string expected = cases[i, 1];
				
				var detector = new FileTypeDetector(filename);
				
				string actual = detector.Detect();
				
				StringAssert.Contains(expected, actual.ToLower(), String.Format("{0}: expected {1}, got {2}", filename, expected, actual));
			}
		}
	}
}
