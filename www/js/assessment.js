// faculty-app.js - SSM Health Faculty Evaluation System (Updated with Speech Recognition)

// Enhanced validation and modal handling
Shiny.addCustomMessageHandler('showValidationWarning', function(data) {
  var warningDiv = document.getElementById('faculty_validation_warning');
  var fieldsList = document.getElementById('missing_fields_list');
  
  if (data.show) {
    fieldsList.innerHTML = data.fields;
    warningDiv.style.display = 'block';
    // Smooth scroll to warning in modal
    warningDiv.scrollIntoView({ behavior: 'smooth', block: 'center' });
  } else {
    warningDiv.style.display = 'none';
  }
});

// Handle successful faculty addition
Shiny.addCustomMessageHandler('closeFacultyModal', function(data) {
  var modal = document.getElementById('addFacultyModal');
  if (modal) {
    // Use Bootstrap 5 Modal API
    var modalInstance = bootstrap.Modal.getInstance(modal);
    if (modalInstance) {
      modalInstance.hide();
    }
  }
});

// Handle modal reset
Shiny.addCustomMessageHandler('resetFacultyForm', function(data) {
  // Hide validation warning when modal opens
  var warningDiv = document.getElementById('faculty_validation_warning');
  if (warningDiv) {
    warningDiv.style.display = 'none';
  }
});

// Add event listener for modal events
document.addEventListener('DOMContentLoaded', function() {
  var modal = document.getElementById('addFacultyModal');
  if (modal) {
    modal.addEventListener('shown.bs.modal', function() {
      // Reset form when modal opens
      Shiny.setInputValue('reset_faculty_form', Math.random());
    });
    
    modal.addEventListener('hidden.bs.modal', function() {
      // Clean up when modal closes
      var warningDiv = document.getElementById('faculty_validation_warning');
      if (warningDiv) {
        warningDiv.style.display = 'none';
      }
    });
  }
});




// Initialize real-time validation when document is ready
document.addEventListener('DOMContentLoaded', function() {
  // Small delay to ensure Shiny has rendered the form
  setTimeout(addRealTimeValidation, 500);
});

// Email validation helper
function validateEmail(email) {
  var emailPattern = /^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\.[a-zA-Z]{2,}$/;
  return emailPattern.test(email);
}

// Add visual feedback for email validation
document.addEventListener('DOMContentLoaded', function() {
  setTimeout(function() {
    var emailField = document.getElementById('fac_email');
    if (emailField) {
      emailField.addEventListener('blur', function() {
        var formGroup = emailField.closest('.form-group');
        if (formGroup) {
          if (emailField.value && !validateEmail(emailField.value)) {
            formGroup.classList.add('has-error');
          } else if (emailField.value && validateEmail(emailField.value)) {
            formGroup.classList.remove('has-error');
          }
        }
      });
    }
  }, 500);
});


// ============================================================================
// SPEECH-TO-TEXT FUNCTIONALITY
// ============================================================================

// Check if browser supports speech recognition
function speechRecognitionSupported() {
  return 'webkitSpeechRecognition' in window || 'SpeechRecognition' in window;
}

// Initialize speech recognition for a specific textarea
function startSpeechRecognition(textareaId) {
  if (!speechRecognitionSupported()) {
    alert('Speech recognition is not supported in your browser. Please try using Chrome, Edge, or Safari.');
    return;
  }
  
  var textarea = document.getElementById(textareaId);
  if (!textarea) {
    console.error('Textarea not found:', textareaId);
    return;
  }
  
  // Create speech recognition instance
  var SpeechRecognition = window.webkitSpeechRecognition || window.SpeechRecognition;
  var recognition = new SpeechRecognition();
  
  // Configure recognition
  recognition.continuous = true;
  recognition.interimResults = true;
  recognition.lang = 'en-US';
  
  // Find the speech button for this textarea
  var speechBtn = textarea.parentNode.querySelector('.speech-btn');
  
  // Update UI to show recording state
  if (speechBtn) {
    speechBtn.innerHTML = '🔴';
    speechBtn.title = 'Recording... Click to stop';
    speechBtn.style.background = 'var(--roundsui-danger-tint)';
    speechBtn.style.borderColor = 'var(--roundsui-danger)';
  }
  
  // Store original text to preserve existing content
  var originalText = textarea.value;
  var finalTranscript = '';
  var interimTranscript = '';
  
  recognition.onresult = function(event) {
    interimTranscript = '';
    finalTranscript = '';
    
    for (var i = event.resultIndex; i < event.results.length; i++) {
      var transcript = event.results[i][0].transcript;
      
      if (event.results[i].isFinal) {
        finalTranscript += transcript + ' ';
      } else {
        interimTranscript += transcript;
      }
    }
    
    // Update textarea with combined text
    var newText = originalText;
    if (originalText && !originalText.endsWith(' ')) {
      newText += ' ';
    }
    newText += finalTranscript + interimTranscript;
    
    textarea.value = newText;
    
    // Trigger Shiny input update
    textarea.dispatchEvent(new Event('input', { bubbles: true }));
  };
  
  recognition.onerror = function(event) {
    console.error('Speech recognition error:', event.error);
    
    // Reset button state
    if (speechBtn) {
      speechBtn.innerHTML = '🎤';
      speechBtn.title = 'Click to use voice input';
      speechBtn.style.background = '';
      speechBtn.style.borderColor = '';
    }
    
    if (event.error === 'not-allowed') {
      alert('Microphone access was denied. Please allow microphone access and try again.');
    } else if (event.error === 'no-speech') {
      alert('No speech was detected. Please try again.');
    } else {
      alert('Speech recognition error: ' + event.error);
    }
  };
  
  recognition.onend = function() {
    // Update original text with final result
    originalText = textarea.value;
    
    // Reset button state
    if (speechBtn) {
      speechBtn.innerHTML = '🎤';
      speechBtn.title = 'Click to use voice input';
      speechBtn.style.background = '';
      speechBtn.style.borderColor = '';
    }
  };
  
  // Add click handler to stop recording
  if (speechBtn) {
    speechBtn.onclick = function() {
      if (recognition) {
        recognition.stop();
      }
    };
  }
  
  // Start recognition
  try {
    recognition.start();
  } catch (error) {
    console.error('Failed to start speech recognition:', error);
    // Reset button state
    if (speechBtn) {
      speechBtn.innerHTML = '🎤';
      speechBtn.title = 'Click to use voice input';
      speechBtn.style.background = '';
      speechBtn.style.borderColor = '';
    }
  }
}

// Initialize speech recognition buttons when page loads
document.addEventListener('DOMContentLoaded', function() {
  // Check for speech recognition support and show/hide buttons accordingly
  if (!speechRecognitionSupported()) {
    console.log('Speech recognition not supported, hiding speech buttons');
    // Hide all speech buttons if not supported
    setTimeout(function() {
      var speechBtns = document.querySelectorAll('.speech-btn');
      speechBtns.forEach(function(btn) {
        btn.style.display = 'none';
      });
    }, 1000);
  } else {
    console.log('Speech recognition supported');
  }
});

// ============================================================================
// DISABLE AUTOCORRECT / AUTOCAPITALIZE ON NAME INPUTS
// Mobile keyboards otherwise "correct" surnames (e.g. Buckhold) and add stray
// letters. These inputs are static in the DOM so a one-time pass is enough.
// ============================================================================
function disableAutocorrectOnNameInputs() {
  ['faculty_search', 'resident_search', 'fac_name'].forEach(function(id) {
    var el = document.getElementById(id);
    if (el) {
      el.setAttribute('autocomplete', 'off');
      el.setAttribute('autocorrect', 'off');
      el.setAttribute('autocapitalize', 'words');  // allow first-letter caps, no word-replace
      el.setAttribute('spellcheck', 'false');
    }
  });
}
document.addEventListener('DOMContentLoaded', function() {
  setTimeout(disableAutocorrectOnNameInputs, 500);
});

// Console logging for debugging (can be removed in production)
console.log('Faculty Evaluation App JavaScript loaded successfully');
console.log('Speech recognition supported:', speechRecognitionSupported());

// Universal refresh handler - add this to your existing assessment.js file
Shiny.addCustomMessageHandler('hideAllDynamicSections', function(data) {
  // Hide any visible dynamic sections
  $('#obs_assessment_questions_section').hide();
  $('#obs_form_controls_section').hide();
  $('#assessment_questions_section').hide();
  $('#form_controls_section').hide();
  
  // Reset any visible continue buttons
  $('#continue_to_assessment').hide();
  $('#continue_to_obs_assessment').hide();
  
  // Reset any selected buttons
  $('.obs-type-button').removeClass('selected');
  $('.eval-type-button').removeClass('selected');
  $('.clickable-quarter').removeClass('selected');
  
  console.log('All dynamic sections hidden by universal refresh');
});

// ============================================================================
// DRAFT AUTOSAVE + DOUBLE-SUBMIT GUARD
//
// Phones routinely drop the connection (screen lock, app switch, weak signal),
// and Shiny then forgets everything typed. Answers are therefore kept in this
// browser's localStorage until REDCap confirms the save, for at most 24 hours.
//
// Server side lives in server.R ("DRAFT AUTOSAVE"). Message flow:
//   server -> draftContext  who is evaluating whom; reply = input$draft_types
//   server -> draftStart    form is on screen; reply = input$draft_found
//   server -> draftRestore / draftDiscard / draftStop
//   server -> submitResult  "saved" | "invalid" | "error"
// ============================================================================
(function() {
  var PREFIX = 'imslu_eval_draft_v1::';
  var MAX_AGE_MS = 24 * 60 * 60 * 1000;
  var SAVE_DELAY_MS = 250;
  var FORM = '#evaluation_form_content';
  // Hidden inputs set by clicking a card, so they are not read from the DOM
  var CHOICES = {
    ass_obs_type: 'obs_type_manually_selected',
    ass_cc_quart: 'cc_quarter_manually_selected'
  };

  var context = null;     // "faculty::resident"
  var active = null;      // {key, evalType} while a form is being tracked
  var awaiting = false;   // restore/discard question is open: do not save
  var pending = {};       // restored answers whose question is not rendered yet
  var pendingReveal = false;
  var choice = {};        // latest value of each CHOICES input + its details
  var saveTimer = null;
  var submitting = false;
  var savedOk = false;    // last write to localStorage succeeded

  // ---- storage ------------------------------------------------------------
  function readDraft(key) {
    try {
      var draft = JSON.parse(localStorage.getItem(key));
      if (draft && draft.fields && Date.now() - draft.savedAt < MAX_AGE_MS) return draft;
      if (localStorage.getItem(key) !== null) localStorage.removeItem(key);
    } catch (e) {
      try { localStorage.removeItem(key); } catch (e2) { /* storage unavailable */ }
    }
    return null;
  }

  function writeDraft(key, draft) {
    try {
      localStorage.setItem(key, JSON.stringify(draft));
      savedOk = true;
    } catch (e) {
      savedOk = false;
      console.warn('Draft could not be saved on this device');
    }
  }

  function removeDraft(key) {
    try { localStorage.removeItem(key); } catch (e) { /* storage unavailable */ }
  }

  function draftKeys() {
    try {
      return Object.keys(localStorage).filter(function(k) { return k.indexOf(PREFIX) === 0; });
    } catch (e) { return []; }
  }

  // readDraft() deletes anything expired or unreadable
  function sweep() { return draftKeys().filter(function(k) { return readDraft(k) !== null; }); }

  // Lets the server reopen the same A/B version the draft was written on
  function sendDraftTypes() {
    if (!context) return;
    var types = draftKeys()
      .filter(function(k) { return k.indexOf(PREFIX + context + '::') === 0; })
      .map(readDraft).filter(Boolean)
      .map(function(d) { return d.evalType; });
    Shiny.setInputValue('draft_types', types);
  }

  // ---- reading and writing the form ----------------------------------------
  function readForm() {
    var fields = {};
    $(FORM).find('textarea[id], input[type="text"][id], select[id]').each(function() {
      if (this.id in CHOICES || /-selectized$/.test(this.id)) return;
      fields[this.id] = $(this).val() || '';
    });
    $(FORM).find('.shiny-input-radiogroup[id]').each(function() {
      fields[this.id] = $(this).find('input[type="radio"]:checked').val() || '';
    });
    return fields;
  }

  function hasAnswers(fields) {
    return Object.keys(fields).some(function(id) { return String(fields[id]).trim() !== ''; });
  }

  function saveNow() {
    clearTimeout(saveTimer);
    saveTimer = null;
    if (!active || awaiting) return;

    var fields = readForm();
    if (Object.keys(fields).length === 0) return;  // form is not on screen
    Object.keys(pending).forEach(function(id) { fields[id] = pending[id]; });

    var previous = readDraft(active.key);
    if (!hasAnswers(fields)) {
      if (previous) { removeDraft(active.key); sendDraftTypes(); }
      return;
    }
    writeDraft(active.key, {
      evalType: active.evalType,
      savedAt: Date.now(),
      fields: fields,
      choice: choice,
      submitAttempted: !!(previous && previous.submitAttempted)
    });
    if (!previous) sendDraftTypes();
  }

  function flush() { if (saveTimer !== null) saveNow(); }

  function setField(id, value) {
    var el = document.getElementById(id);
    if (!el || !$(el).hasClass('shiny-bound-input')) return false;
    if ($(el).hasClass('shiny-input-radiogroup')) {
      $(el).find('input[type="radio"]').filter(function() { return this.value === value; })
        .prop('checked', true).trigger('change');
    } else if (el.selectize) {
      el.selectize.setValue(value);
    } else {
      $(el).val(value).trigger('input').trigger('change');
    }
    return true;
  }

  function applyPending() {
    Object.keys(pending).forEach(function(id) {
      if (setField(id, pending[id])) delete pending[id];
    });
    // Standard forms hide the ratings until "Continue" is clicked
    if (pendingReveal && Object.keys(pending).length === 0) {
      pendingReveal = false;
      setTimeout(function() { $('#continue_to_assessment:visible').trigger('click'); }, 400);
    }
  }

  function restore(draft) {
    pending = {};
    Object.keys(draft.fields).forEach(function(id) {
      if (draft.fields[id] !== '') pending[id] = draft.fields[id];
    });
    pendingReveal = Object.keys(pending).some(function(id) {
      return id !== 'ass_plus' && id !== 'ass_delta';
    });

    // Re-select the observation type / clinic quarter the way its card does
    Object.keys(CHOICES).forEach(function(id) {
      var c = draft.choice && draft.choice[id];
      if (!c || !c.value || !document.getElementById(id)) return;
      choice[id] = c;
      Shiny.setInputValue(id, c.value, {priority: 'event'});
      if (c.details) {
        Shiny.setInputValue(CHOICES[id],
          $.extend({}, c.details, {timestamp: Date.now()}), {priority: 'event'});
      }
      if (id === 'ass_obs_type') {
        $('.obs-type-button').removeClass('selected')
          .filter('[onclick*="\'' + c.value + '\'"]').addClass('selected');
      }
    });
    applyPending();
  }

  // ---- notices -------------------------------------------------------------
  function showNotice(text, withReload) {
    $('#draft_notice').remove();
    var box = $('<div id="draft_notice" role="status"></div>').css({
      position: 'fixed', left: '12px', right: '12px', bottom: '12px', zIndex: 100001,
      maxWidth: '520px', margin: '0 auto', padding: '14px 16px', borderRadius: '10px',
      background: '#fff', color: '#222', border: '1px solid #bbb',
      boxShadow: '0 4px 20px rgba(0,0,0,.25)'
    });
    $('<div></div>').text(text).appendTo(box);
    $('<button type="button" class="btn btn-primary btn-sm mt-2"></button>')
      .text(withReload ? 'Reload' : 'OK')
      .on('click', function() {
        if (withReload) window.location.reload(); else box.remove();
      }).appendTo(box);
    $('body').append(box);
  }

  // ---- double-submit guard ---------------------------------------------------
  var SUBMIT = 'button[id^="submit_"][id$="_evaluation"]';

  function resetSubmit() {
    submitting = false;
    $(FORM).find(SUBMIT).each(function() {
      $(this).prop('disabled', false);
      if (this.dataset.label) { $(this).text(this.dataset.label); delete this.dataset.label; }
    });
  }

  // Capture phase: runs before Shiny sees the click
  document.addEventListener('click', function(e) {
    var button = e.target.closest ? e.target.closest('button') : null;
    if (!button) return;
    flush();
    if (!button.matches(SUBMIT)) return;
    if (submitting) { e.preventDefault(); e.stopImmediatePropagation(); return; }

    submitting = true;
    saveNow();
    var draft = active && readDraft(active.key);
    if (draft) { draft.submitAttempted = true; writeDraft(active.key, draft); }
    setTimeout(function() {
      if (!submitting) return;
      button.dataset.label = button.textContent;
      button.textContent = 'Saving…';
      button.disabled = true;
    }, 0);
  }, true);

  // ---- events ----------------------------------------------------------------
  // jQuery handler on purpose: selectize triggers jQuery-only change events
  $(document).on('input change', FORM, function() {
    if (!active || awaiting) return;
    clearTimeout(saveTimer);
    saveTimer = setTimeout(saveNow, SAVE_DELAY_MS);
  });

  $(document).on('shiny:inputchanged', function(e) {
    if (e.name in CHOICES) {
      var old = choice[e.name];
      if (old && old.value === e.value) return;
      choice[e.name] = {value: e.value};
      pending = {};           // different questions now
    }
    Object.keys(CHOICES).forEach(function(id) {
      if (CHOICES[id] === e.name && choice[id]) choice[id].details = e.value;
    });
  });

  $(document).on('shiny:bound', function() {
    if (Object.keys(pending).length) setTimeout(applyPending, 50);
  });

  // Phones may discard a hidden page without any further warning
  document.addEventListener('visibilitychange', function() { if (document.hidden) flush(); });
  window.addEventListener('pagehide', flush);

  $(document).on('shiny:disconnected', function() {
    flush();
    var kept = active && savedOk && readDraft(active.key);
    showNotice(kept
      ? 'Connection lost. Your draft is saved on this device. Reload, then choose the same name, resident and evaluation type to restore it.'
      : 'Connection lost. Please reload to continue.', true);
  });

  $(function() {
    if (sweep().length) {
      showNotice('There is an unfinished evaluation on this device. To restore it, choose the same name, resident and evaluation type.', false);
    }
    setInterval(sweep, 10 * 60 * 1000);
  });

  // ---- messages from the server ------------------------------------------------
  Shiny.addCustomMessageHandler('draftContext', function(msg) {
    context = msg.key;
    sendDraftTypes();
  });

  Shiny.addCustomMessageHandler('draftStart', function(msg) {
    flush();
    resetSubmit();
    pending = {};
    pendingReveal = false;
    awaiting = false;
    savedOk = false;
    active = {key: PREFIX + msg.key, evalType: msg.eval_type};
    $('#draft_notice').remove();  // do not cover the form

    var draft = readDraft(active.key);
    if (!draft) return;

    // "Back" then the same type again leaves the answers on screen
    if (draft.evalType === msg.eval_type &&
        JSON.stringify(readForm()) === JSON.stringify(draft.fields)) {
      savedOk = true;
      return;
    }
    awaiting = true;
    Shiny.setInputValue('draft_found', {
      eval_type: draft.evalType,
      saved_at: new Date(draft.savedAt).toLocaleString([], {
        month: 'short', day: 'numeric', hour: 'numeric', minute: '2-digit'
      }),
      submit_attempted: draft.submitAttempted
    }, {priority: 'event'});
  });

  Shiny.addCustomMessageHandler('draftRestore', function(msg) {
    var draft = active && readDraft(active.key);
    awaiting = false;
    if (draft) { savedOk = true; restore(draft); }
  });

  Shiny.addCustomMessageHandler('draftDiscard', function(msg) {
    awaiting = false;
    if (active) removeDraft(active.key);
    // The type list is left alone so discarding cannot re-draw the A/B version
  });

  Shiny.addCustomMessageHandler('draftStop', function(msg) {
    flush();
    active = null;
    awaiting = false;
    pending = {};
  });

  Shiny.addCustomMessageHandler('submitResult', function(msg) {
    if (msg.status === 'saved') {
      clearTimeout(saveTimer);
      saveTimer = null;
      if (active) removeDraft(active.key);
      active = null;
      pending = {};
      sendDraftTypes();
      return;  // button stays locked; the next form gets a fresh one
    }
    resetSubmit();
    // After an error REDCap may still have saved it, so only a failed
    // validation clears the "may already be submitted" warning.
    var draft = msg.status === 'invalid' && active && readDraft(active.key);
    if (draft) { draft.submitAttempted = false; writeDraft(active.key, draft); }
  });
})();
