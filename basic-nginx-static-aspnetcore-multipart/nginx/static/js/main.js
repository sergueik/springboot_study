'use strict';
console.log('loading');
const multipleUploadForm = document.querySelector('#multipleUploadForm');
const multipleFileUploadInput = document.querySelector('#multipleFileUploadInput');
const multipleFileUploadError = document.querySelector('#multipleFileUploadError');

const multipleFileUploadSuccess = document.querySelector('#multipleFileUploadSuccess');

// javascript lacks String.format()
// using template literals interpolation is bad style
// https://stackoverflow.com/questions/610406/javascript-equivalent-to-printf-string-format
/*
String.prototype.format = function() {
    var formatted = this;
    for( var arg in arguments ) {
        formatted = formatted.replace("{" + arg + "}", arguments[arg]);
    }
    return formatted;
};
*/
// javascript lacks built-in syntax to enforce parameter types 
function showResults( results ){
  Object.entries(results || new Map() ).forEach(([target, data]) => {
    try {
      var selector = '*[target="' + target + '"]';
      let dataElement = document.querySelector(selector);
      // https://developer.mozilla.org/en-US/docs/Web/API/Element/classList
      if (null === dataElement) {
        console.log ('could not find element');
        return;
      } 
      dataElement.classList.remove('hidden');
      // https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/JSON/stringify
      const indent = 2;
      dataElement.querySelector('pre').textContent = JSON.stringify(data, null,indent);
    } catch (error) {
      console.log('error: ' + error);
      return;
    }
  });  
}
function showLogs( logs ){
  let dataElement = document.querySelector('div#logs');
  // https://developer.mozilla.org/en-US/docs/Web/API/Element/classList 
  dataElement.classList.remove('hidden');
  // https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/JSON/stringify
  const indent = 2
  dataElement.querySelector('pre').textContent = JSON.stringify(logs, null,indent);
}
// the <input type="file" miltiple> creates a FileList
// the file upload back end typically expects a FormData
// NOTE: syntax error would lead to console output being lost
function uploadMultipleFiles(files = []) {

  var formData = new FormData();
  for (let file of files) {
    console.log('adding file: ' + file );
    formData.append('file', file);
  }
  var xhr = new XMLHttpRequest();
  let uploadUrl = document.querySelector('#uploadFormEnpoint');
  if (uploadUrl == null || uploadUrl == '' )
    uploadUrl = '/controller/form';
  else
    uploadUrl = uploadUrl.value;

  // unused
  // var form = document.querySelector('#multipleUploadForm');

  const checkedBoxes = document.querySelectorAll('#extractFieldset input[type="checkbox"]:checked');

  const selectedValues = Array.from(checkedBoxes).map(checkbox => checkbox.value);

  if (selectedValues == null ){
    console.log('no selected values');
    return;
  }	  

  uploadUrl = uploadUrl + '?extract=' + selectedValues.join();

  const selectedValue = document.querySelector('input[name="media"]:checked')?.value;
  if (selectedValue == null ){
    console.log('no selected media');
    return;
  }

  uploadUrl = uploadUrl + '&media=' + selectedValue;
  console.log('posting to: ' + uploadUrl);
  // nothing is logged to console
  xhr.open('POST', uploadUrl);
  xhr.onload = function() {
    // console.log(xhr.responseText);
    if (xhr.status == 200) {
      multipleFileUploadError.style.display = 'none';
      var content = xhr.responseText;
      multipleFileUploadSuccess.innerHTML = '<pre>' + content + '</pre>';
      multipleFileUploadSuccess.style.display = 'block';
      try {
        // 
        var obj = JSON.parse(content);
        showResults(obj.results);
        showLogs(obj.logs);        
      } catch (error) {
        console.log('error: ' + error);
        return;
      }
    } else {
      multipleFileUploadSuccess.style.display = 'none';
      multipleFileUploadError.innerHTML = (response && response.message) || 'Some Error Occurred';
    }
    document.getElementById('multipleUploadForm').reset();
  }
  xhr.send(formData);
}
multipleUploadForm.addEventListener('submit', function(event) {
  event.preventDefault();
  const files = multipleFileUploadInput.files;
  if (files.length === 0) {
    multipleFileUploadError.textContent = 'Please select at least one file';
    multipleFileUploadError.style.display = 'block';
    return;
  }
  uploadMultipleFiles(files);
}, true);
window.addEventListener('load', function(event) {
  var xhr = new XMLHttpRequest();
  
  // console.dir(document.querySelector('#debug'));
  // var debug = (/true/).test(document.querySelector('#debug').textContent);
  var debug = new RegExp('true', 'i').test(document.querySelector('#debug').textContent);
  
  console.log('debug: '+ debug);
  var inputElement = document.querySelector('#input');
  if (debug) { 
    inputElement.classList.remove('hidden');
  } else {
    inputElement.classList.remove('hidden');
    inputElement.classList.add('hidden');
  }  

  var multipleFileUploadSuccess = document.querySelector('#multipleFileUploadSuccess');
  xhr.open('GET', '/controller/listFiles'); // not implemented yet
  var content = '<p>Reading Files</p>';
  xhr.onload = function() {
    console.log(xhr.responseText);
    if (xhr.status == 200) {
      multipleFileUploadError.style.display = 'none';
      var content = xhr.responseText;
      const pre = document.createElement('pre');
      pre.textContent = xhr.responseText;
      multipleFileUploadSuccess.replaceChildren(pre);
      multipleFileUploadSuccess.style.display = 'block';
    } else {
      multipleFileUploadSuccess.style.display = 'none';
      multipleFileUploadError.innerHTML = (response && response.message) || 'Some Error Occurred';
    }
  }
  xhr.send();
  multipleFileUploadSuccess.innerHTML = content;
});
