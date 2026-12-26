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
		
		private FileTypeDetector fileTypeDetector = null;

		[Test]		
		public void test1() {
			filename = "basic.accdb";
			fileTypeDetector = new FileTypeDetector(filename);
			StringAssert.Contains("access", fileTypeDetector.Detect().ToLower(), String.Format(@"unexpetced result from FileTypeDetector: {0} = {1}", filename, fileTypeDetector.Detect()));
		}
		[Test]
		public void test2() {
			filename = "macro-enabled_workbook1.xlsm";
			fileTypeDetector = new FileTypeDetector(filename);
			result = fileTypeDetector.Detect();
			StringAssert.Contains("ooxml", result.ToLower(), String.Format(@"unexpetced result from FileTypeDetector: {0} = {1}", filename, fileTypeDetector.Detect()));
			StringAssert.Contains("excel", result.ToLower(), String.Format(@"unexpetced result from FileTypeDetector: {0} = {1}", filename, fileTypeDetector.Detect()));
			System.Diagnostics.Debug.WriteLine("result: " + result);
		}
		[Test]
		public void test3() {
			filename = "BlkDia.vsd";
			fileTypeDetector = new FileTypeDetector(filename);
			StringAssert.Contains("ole", fileTypeDetector.Detect().ToLower(), String.Format(@"unexpetced result from FileTypeDetector: {0} = {1}", filename, fileTypeDetector.Detect()));
		}
		
		[Test]
		public void test4() {
			filename = "sample.vsdx";
			fileTypeDetector = new FileTypeDetector(filename);
			result = fileTypeDetector.Detect();
			StringAssert.Contains("ooxml", result.ToLower(), String.Format(@"unexpetced result from FileTypeDetector: {0} = {1}", filename, fileTypeDetector.Detect()));
			StringAssert.Contains("visio", result.ToLower(), String.Format(@"unexpetced result from FileTypeDetector: {0} = {1}", filename, fileTypeDetector.Detect()));
			System.Diagnostics.Debug.WriteLine("result: " + result);
		}

		[Test]
		public void test5() {
			filename = "sample-presentation.pptx";
			fileTypeDetector = new FileTypeDetector(filename);
			result = fileTypeDetector.Detect();
			StringAssert.Contains("ooxml", result.ToLower(), String.Format(@"unexpetced result from FileTypeDetector: {0} = {1}", filename, fileTypeDetector.Detect()));
			StringAssert.Contains("power point", result.ToLower(), String.Format(@"unexpetced result from FileTypeDetector: {0} = {1}", filename, fileTypeDetector.Detect()));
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
				{ "macro-enabled_workbook1.xlsm", "ooxml excel" }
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
