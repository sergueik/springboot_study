'use strict';
console.log('loading');
var multipleUploadForm = document.querySelector('#multipleUploadForm');
var multipleFileUploadInput = document.querySelector('#multipleFileUploadInput');
var multipleFileUploadError = document.querySelector('#multipleFileUploadError');
var multipleFileUploadSuccess = document.querySelector('#multipleFileUploadSuccess');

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
  } else {
    console.log(selectedValues);
  }	  

  uploadUrl = uploadUrl + '?extract=' + selectedValues.join();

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
