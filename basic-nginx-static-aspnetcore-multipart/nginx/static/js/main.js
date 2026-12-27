'use strict';
console.log('loading');
const multipleUploadForm = document.querySelector('#multipleUploadForm');
const multipleFileUploadInput = document.querySelector('#multipleFileUploadInput');
const multipleFileUploadError = document.querySelector('#multipleFileUploadError');

const multipleFileUploadSuccess = document.querySelector('#multipleFileUploadSuccess');
const multipleFileUploadDebug = document.querySelector('#multipleFileUploadDebug');

// javascript lacks String.format()
// using template literals interpolation is bad style
// https://stackoverflow.com/questions/610406/javascript-equivalent-to-printf-string-format

String.prototype.format = function() {
  var formatted = this;
  for( var arg in arguments ) {
    formatted = formatted.replace("{" + arg + "}", arguments[arg]);
  }
  return formatted;

};

// reserved for later use
/*
const matches1 = function (bytes, signature) {
  return bytes.length >= signature.data.length &&  signature.data.every((value, index) =>  bytes[index] === value );
}
*/
// reserved for later use
/*
const matches2 = (bytes, signature) => bytes.length >= signature.data.length && signature.data.every((value, index) => bytes[index] === value );
*/

async function detectFile(file) {
  const buffer = await file.slice(0, 8).arrayBuffer();
  const bytes = new Uint8Array(buffer);
  // NOTE: functional javascript needs right method pickup

  const signatures = [
    { name: 'access', data: [0x00, 0x01, 0x00, 0x00] },
    { name: 'zip', data: [0x50, 0x4B, 0x03, 0x04] },
    { name: 'ole', data: [0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1] }];

  const match = signatures.sort((a, b) => a.name.localeCompare(b.name) || b.data.length - a.data.length ).find((obj) => {

    if (bytes.length < obj.data.length)
      return false;

    for (let cnt = 0; cnt < obj.data.length; cnt++) {
      if (bytes[cnt] !== obj.data[cnt])
        return false;
    }

    return true;
  });

  const kind = match ? match.name : null;

  console.log(file + ' is ' + kind);
  return kind;
}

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
async function uploadMultipleFiles(files = []) {

  const checkedBoxes = document.querySelectorAll('#extractFieldset input[type="checkbox"]:checked');

  const selectedValues = Array.from(checkedBoxes).map(checkbox => checkbox.value);

  if (selectedValues == null ){
    console.log('no selected values');
    return;
  }	

  let uploadUrl = document.querySelector('#uploadFormEnpoint');
  if (uploadUrl == null || uploadUrl == '' )
    uploadUrl = '/controller/form';
  else
    uploadUrl = uploadUrl.value;

  uploadUrl = uploadUrl + '?extract=' + selectedValues.join();

  const selectedValue = document.querySelector('input[name="media"]:checked')?.value;
  if (selectedValue == null ){
    console.log('no selected media');
    return;
  }
  uploadUrl = uploadUrl + '&media=' + selectedValue;

  var formData = new FormData();
  for (let file of files) {
    formData.append('file', file);
    var detected = await detectFile(file);
    if (detected == selectedValue || (selectedValue == 'excel' && detected == 'zip'))
      console.log('adding file: ' + file.name + '(' + detected + ')');
    else {
      console.log('mismatch detected: ' + detected );
      return;
    }
  }
  var xhr = new XMLHttpRequest();
  console.log('posting to: ' + uploadUrl);
  xhr.open('POST', uploadUrl);
  xhr.onload = function() {
  // console.log(xhr.responseText);
  if (xhr.status == 200) {
    multipleFileUploadError.style.display = 'none';
    var content = xhr.responseText;
    if (multipleFileUploadDebug != null ) {
      multipleFileUploadDebug.innerHTML = '<pre>' + content + '</pre>';
      multipleFileUploadDebug.style.display = 'block';
    } else {
      console.log('element not found');
    }
    try {
      var obj = JSON.parse(content);
      showResults(obj.results);
      showLogs(obj.logs);
      multipleFileUploadSuccess.innerHTML = obj.status;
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
multipleUploadForm.addEventListener('submit', async function(event) {
  event.preventDefault();
  const files = multipleFileUploadInput.files;
  if (files.length === 0) {
    multipleFileUploadError.textContent = 'Please select at least one file';
    multipleFileUploadError.style.display = 'block';
    return;
  }
  await uploadMultipleFiles(files);
  },
  true);

window.addEventListener('load', function(event) {
  var xhr = new XMLHttpRequest();

  var debug = new RegExp('true', 'i').test(document.querySelector('#debug').textContent);

  console.log('debug: '+ debug);
  var inputElement = document.querySelector('#input');
  if (debug) {
    inputElement.classList.remove('hidden');
  } else {
    inputElement.classList.remove('hidden');
    inputElement.classList.add('hidden');
  }
});
