const jatosApi = window.jatos || {
  addAbortButton() {},
  startNextComponent() {},
  submitResultData() {},
  endStudy() {},
  endStudyAndRedirect() {},
  onLoad(callback) {
    window.addEventListener("load", callback);
  },
  urlQueryParameters: {}
};

var jsPsych = initJsPsych({
  on_trial_start: jatosApi.addAbortButton,
  on_finish: () => jatosApi.startNextComponent(JSON.stringify(buildExportPayload()))
});

let sonaParticipantId = -1;
let participantConsent = null;

  const scaleLabels = ["Strongly disagree", "Disagree", "Neutral", "Agree", "Strongly agree"];

  function escapeHtml(value) {
    return String(value)
      .replace(/&/g, "&amp;")
      .replace(/</g, "&lt;")
      .replace(/>/g, "&gt;")
      .replace(/\"/g, "&quot;")
      .replace(/'/g, "&#039;");
  }

  function shuffle(array) {
    const copy = array.slice();
    for (let index = copy.length - 1; index > 0; index -= 1) {
      const swapIndex = Math.floor(Math.random() * (index + 1));
      [copy[index], copy[swapIndex]] = [copy[swapIndex], copy[index]];
    }
    return copy;
  }

  function assetUrl(fileName) {
    return new URL(fileName, window.location.href).href;
  }

  function normalizeKeyResponse(rawResponse) {
    if (rawResponse === null || rawResponse === undefined) {
      return null;
    }

    if (typeof rawResponse === "number") {
      return String.fromCharCode(rawResponse).toLowerCase();
    }

    return String(rawResponse).toLowerCase();
  }

  function normalizeMultiSelectResponse(rawResponse) {
    if (rawResponse === null || rawResponse === undefined || rawResponse === "") {
      return [];
    }

    return Array.isArray(rawResponse) ? rawResponse : [rawResponse];
  }

  function digitFromKey(rawResponse) {
    const key = normalizeKeyResponse(rawResponse);
    const parsed = Number.parseInt(key, 10);
    return Number.isNaN(parsed) ? null : parsed;
  }

  function scaleMarkup() {
    const cells = scaleLabels
      .map((label, index) => {
        const number = index + 1;
        return `
          <div class="scale-cell">
            <span class="scale-number">${number}</span>
            <span class="scale-label">${escapeHtml(label)}</span>
          </div>
        `;
      })
      .join("");

    return `
      <div class="scale-wrap" aria-label="Five point response scale">
        ${cells}
      </div>
    `;
  }

  function attentionCheckStimulus(expectedKey) {
    return `
      <div class="experiment-shell">
        <div class="card trial-panel stimulus-card center-stack">
          <div class="prompt-statement">This is an attention check. Press ${escapeHtml(expectedKey)} to continue.</div>
          ${scaleMarkup()}
        </div>
      </div>
    `;
  }

  function likertStimulus(item, blockLabel) {
    return `
      <div class="experiment-shell">
        <div class="card trial-panel stimulus-card center-stack">
          <div class="prompt-statement">${escapeHtml(item.text)}</div>
          ${scaleMarkup()}
        </div>
      </div>
    `;
  }

  function fixationStimulus() {
    return `
      <div class="experiment-shell">
        <div class="card trial-panel stimulus-card center-stack">
          <div class="prompt-statement" style="margin-bottom:0;min-height:auto;font-size:4rem;line-height:1;font-weight:700;text-align:center;">+</div>
        </div>
      </div>
    `;
  }

  function confirmationStimulus(number) {
    return `
      <div class="experiment-shell">
        <div class="card center-stack stimulus-card">
          <div class="confirmation-box">${escapeHtml(number)}</div>
        </div>
      </div>
    `;
  }

  function neutralScreen(text) {
    return `
      <div class="experiment-shell">
        <div class="card center-stack">
          <div class="title">${escapeHtml(text)}</div>
          <p class="body-copy">Press any key to continue</p>
        </div>
      </div>
    `;
  }

  function instructionScreen(title, paragraphs, extraHtml = "", continuePrompt = "Press any key to continue", subheadingHtml = "") {
    const body = paragraphs.map((paragraph) => `<p class="body-copy">${escapeHtml(paragraph)}</p>`).join("");
    return `
      <div class="experiment-shell">
        <div class="card">
          <h1 class="title">${escapeHtml(title)}</h1>
          ${subheadingHtml}
          ${body}
          ${extraHtml}
          <p class="body-copy"><strong>${escapeHtml(continuePrompt)}</strong></p>
        </div>
      </div>
    `;
  }

  function consentLetterMarkup() {
    return `
      <div class="experiment-shell">
        <div class="card">
          <h1 class="title">Letter of Information and Participant Consent</h1>
          <div class="info-letter">
            <p>You have been invited to participate in a study that is being conducted by Sofia Panasiuk under the supervision of Dr. Felix Cheung in the Psychology Department at the University of Toronto.</p>
            <p>Your participation is entirely voluntary: you can leave the experiment at any time, and after we share the study's purpose with you, you can decide whether you would like your data included, with no effect on the course credit you'll receive.</p>
            <p><strong>General Information:</strong> The purpose of the study is to understand the process of attitude formation about life. The study will take place over a single 30-minute session. In it, you will be asked to answer a series of questions about your attitudes about life. Both your responses and response time will be recorded. We ask that you complete this study using a laptop keyboard or an external keyboard; a phone keyboard will not work. The researchers do not foresee that you will incur any risk, harm, or inconvenience by participating in this study, nor do they expect that you will feel any discomfort or stress.</p>
            <p><strong>Compensation:</strong> For your participation in both sessions, you will be compensated with 0.5 SONA credits for 30 minutes of your time.</p>
            <p><strong>Voluntariness / Early Withdrawal:</strong> Your participation in this study is entirely voluntary. It is your choice whether to participate or not. You may change your mind at any time during the study and stop participating. You will also be given the opportunity to withdraw your data at the end of the study.</p>
            <p><strong>Risks and Benefits:</strong> There is a minor emotional risk for participating in this study since we will ask you to reveal your personal attitudes (anonymously) in the survey. There are no direct benefits to you other than the opportunity to develop a greater understanding of psychological research and to contribute to scientific research.</p>
            <p><strong>Confidentiality and Data Usage:</strong> The data you provide will be confidential and will not be released in any individually identifiable form. Your responses will be linked to a randomly assigned ID number. Further, all of your personal information will be kept confidential. We would like to retain all non-identifying information collected in this study indefinitely. In concordance with good research practices in psychology, non-identifiable data may be shared on platforms such as the Open Science Framework (www.osf.io). The results of this research may be published in a scholarly publication and/or reported in a scientific presentation, in which case the identity of all participants will remain fully confidential.</p>
            <p><strong>Contact:</strong> If you have questions or concerns, or if you think that you have been harmed by being in this study, please contact Sofia Panasiuk at sofia.panasiuk@mail.utoronto.ca or Dr. Felix Cheung at happiness@utoronto.ca. If you have further questions, you may also contact the Office of Research Ethics at the University of Toronto (ethics.review@utoronto.ca).</p>
            <p>If you would like a copy of this information for your records, please print this screen.</p>
          </div>
        </div>
      </div>
    `;
  }

  function debriefLetterMarkup() {
    return `
      <div class="experiment-shell">
        <div class="card">
          <h1 class="title">Debriefing Letter</h1>
          <div class="info-letter">
            <h2 class="section-heading">Study Details</h2>
            <p>Thank you for participating in this study. The study in which you have just participated is in the general area of social and personality psychology. More specifically, the purpose of this study was to understand how life satisfaction evaluations form and whether different statement formulations lead to more or less precise evaluations.</p>
            <p>According to an influential model of decision-making and attitude formation, judgments proceed through a noisy gradual evidence accumulation towards one choice alternative (Ratcliffe et al., 2016). The goal of this study is to understand how life satisfaction evaluations form and whether different statement formulations lead to more or less precise evaluations. The two main dependent measures of interest are item responses (i.e., life satisfaction scores) and how long it took to respond to items from stimulus onset to response (i.e., response latency). We expected that statements with greater domain and time-horizon precision would receive more confident ratings. We also expected that personally important statements would receive higher confidence ratings. Drawing on the process of attitude formation in PSY100 Chapter 13, this study will help us better understand how people form attitudes about their life.</p>
            <p>As stated in the consent form, we would like to share the anonymized data from this study as “open data.” If you do not want your anonymized data to be shared after reading this form, then this is your chance to remove your data from our files by not submitting your answers. You will still receive credit for your participation if you do not want us to use your data.</p>
            <p>If you have any questions or concerns about this study, please feel free to discuss them with the experimenter, Sofia Panasiuk (sofia.panasiuk@mail.utoronto.ca), or the research supervisor, Dr. Felix Cheung (f.cheung@utoronto.ca). If you have further questions, you may also contact the Office of Research Ethics (ethics.review@utoronto.ca; 416-946-3273).</p>
            <h2 class="section-heading">Debrief Q&amp;A</h2>
          </div>
        </div>
      </div>
    `;
  }

  function keyboardSvgHighlighted() {
    return `
      <div style="padding:24px 36px;text-align:center;">
        <img src="${assetUrl("keyboard.png")}" alt="Keyboard with highlighted keys" style="width:50%;max-width:520px;height:auto;border-radius:8px;box-shadow:0 4px 12px rgba(0,0,0,0.1);" loading="eager" />
      </div>
    `;
  }

  function handplacementSvgHighlighted() {
    return `
      <div style="padding:24px 36px;text-align:center;">
        <img src="${assetUrl("hand_placement.jpeg")}" alt="Hand placement on keyboard" style="width:50%;max-width:520px;height:auto;border-radius:8px;box-shadow:0 4px 12px rgba(0,0,0,0.1);" loading="eager" />
      </div>
    `;
  }

  function attentionCheckTrial(expectedKey, attentionPosition = null) {
    return {
      type: jsPsychHtmlKeyboardResponse,
      stimulus: () => attentionCheckStimulus(expectedKey),
      choices: "ALL_KEYS",
      response_ends_trial: true,
      data: {
        trial_role: "attention_check",
        expected_key: expectedKey,
        attention_position: attentionPosition
      },
      on_finish(data) {
        const responseKey = normalizeKeyResponse(data.response);
        data.response_key = responseKey;
        data.correct = responseKey === expectedKey;
        data.response_value = digitFromKey(responseKey);
        data.response_rt_ms = data.rt;
      }
    };
  }

  function likertTrial(item, blockName, itemIndex) {
    return {
      timeline: [
        {
          type: jsPsychHtmlKeyboardResponse,
          stimulus: fixationStimulus,
          choices: "NO_KEYS",
          trial_duration: 500,
          data: {
            trial_role: "fixation",
            block: blockName,
            item_id: item.id,
            item_index: itemIndex
          }
        },
        {
          type: jsPsychHtmlKeyboardResponse,
          stimulus: () => likertStimulus(item, blockName),
          choices: ["1", "2", "3", "4", "5"],
          response_ends_trial: true,
          data: {
            trial_role: "response",
            block: blockName,
            item_id: item.id,
            item_text: item.text,
            item_scale: item.scale,
            coding: item.coding,
            domain: item.domain || null,
            item_index: itemIndex
          },
          on_finish(data) {
            const responseKey = normalizeKeyResponse(data.response);
            data.response_key = responseKey;
            data.response_value = digitFromKey(responseKey);
            data.item_response_rt_ms = data.rt;
            data.response_rt_ms = data.rt;
          }
        },
        {
          type: jsPsychHtmlKeyboardResponse,
          stimulus: () => {
            const lastTrial = jsPsych.data.get().last(1).values()[0] || {};
            const selectedNumber = lastTrial.response_value || "-";
            return confirmationStimulus(selectedNumber);
          },
          choices: "NO_KEYS",
          trial_duration: 1000,
          data: {
            trial_role: "confirmation",
            block: blockName,
            item_id: item.id,
            item_index: itemIndex
          }
        },
        {
          type: jsPsychHtmlKeyboardResponse,
          stimulus: `
            <div class="experiment-shell">
              <div class="card trial-panel stimulus-card center-stack">
                <p class="body-copy" style="margin:0;">Press <strong>spacebar</strong> when you are ready for the next question</p>
              </div>
            </div>
          `,
          choices: [" "],
          data: {
            trial_role: "ready_next",
            block: blockName,
            item_id: item.id,
            item_index: itemIndex
          }
        }
      ]
    };
  }

  function buildLikertBlock(items, blockName, attentionPositions = []) {
    const positions = Array.isArray(attentionPositions) ? attentionPositions : [];
    // Ensure practice blocks are capped to 5 items even if a larger array is passed
    const itemsToUse = blockName === "practice" ? items.slice(0, 5) : items.slice();
    const randomized = shuffle(itemsToUse);
    const blockTimeline = [];

    randomized.forEach((item, index) => {
      const itemNumber = index + 1;
      blockTimeline.push(likertTrial(item, blockName, itemNumber));

      if (positions.includes(itemNumber)) {
        blockTimeline.push(attentionCheckTrial("6", itemNumber));
      }
    });

    // Record the actual presentation order for later tasks (e.g., N/A checklist)
    try {
      if (blockName === "main") {
        window.DA_STUDY_DATA.presentedMainItems = randomized.map((it) => it.id);
      }
    } catch (e) {
      // ignore if DA_STUDY_DATA is not available
    }

    return blockTimeline;
  }

  function domainImportanceTrial() {
    const domains = window.DA_STUDY_DATA.rankingDomains || [];
    const importanceLabels = [
      "Not important",
      "Slightly Important",
      "Moderately important",
      "Important",
      "Very important"
    ];

    return {
      type: jsPsychSurveyHtmlForm,
      preamble: `
        <div class="experiment-shell">
          <div class="card">
            <h1 class="title">Importance of life domains</h1>
            <p class="body-copy">Please rate how important each life domain is to you.</p>
          </div>
        </div>
      `,
      html: `
        <div class="survey-form compact-response-form domain-importance-form">
          ${domains
            .map(
              (domain, index) => `
                <fieldset class="domain-importance-question">
                  <legend>${index + 1}. ${escapeHtml(domain)}</legend>
                  <div class="inline-group domain-importance-options">
                    ${importanceLabels
                      .map((label, ratingIndex) => {
                        const rating = ratingIndex + 1;
                        return `<label><input type="radio" name="domain_importance_${index}" value="${rating}" required /> ${rating} = ${escapeHtml(label)}</label>`;
                      })
                      .join("")}
                  </div>
                </fieldset>
              `
            )
            .join("")}
        </div>
      `,
      button_label: "Continue",
      data: {
        trial_role: "domain_importance"
      },
      on_finish(data) {
        const response = data.response || {};
        data.life_domain_importance = domains.reduce((ratings, domain, index) => {
          const rating = response[`domain_importance_${index}`];
          ratings[domain] = rating === undefined || rating === "" ? null : Number(rating);
          return ratings;
        }, {});
      }
    };
  }

  function nonApplicableItemsTrial() {
    const allItems = window.DA_STUDY_DATA.mainItems || [];
    const presentedIds = (window.DA_STUDY_DATA && window.DA_STUDY_DATA.presentedMainItems) || allItems.map((i) => i.id);
    const items = presentedIds.map((id) => allItems.find((it) => it.id === id)).filter(Boolean);

    return {
      type: jsPsychSurveyHtmlForm,
      preamble: `
        <div class="experiment-shell">
          <div class="card">
            <h1 class="title">Select Non-Applicable Items</h1>
            <p class="body-copy">Some of the items you responded to in the main trials may not have applied to you. Please select those items that, had there been an N/A option, you would have selected it.</p>
            <p class="body-copy">For example, a statement like “I am satisfied with my professors” would not apply if you are not in school and do not have professors.</p>
          </div>
        </div>
      `,
      html: `
        <div class="survey-form compact-response-form checklist-form">
          <p class="body-copy checklist-intro">Check every item that <strong>did not</strong> apply to you. Leave unchecked any item that did apply.</p>
          <div class="checklist-items" role="group" aria-label="Main trial items that did not apply">
            ${items
              .map(
                (item, index) => `
                  <label class="checklist-row" for="na_${escapeHtml(item.id)}">
                    <span class="checklist-index">${index + 1}.</span>
                    <span class="checklist-text">${escapeHtml(item.text)}</span>
                    <input id="na_${escapeHtml(item.id)}" name="na_${escapeHtml(item.id)}" type="checkbox" value="${escapeHtml(item.id)}" />
                  </label>
                `
              )
              .join("")}
          </div>
        </div>
      `,
      button_label: "Continue",
      data: {
        trial_role: "non_applicable_checklist"
      },
      on_finish(data) {
        const response = data.response || {};
        const selectedItems = items.filter((item) => Boolean(response[`na_${item.id}`]));

        data.non_applicable_item_ids = selectedItems.map((item) => item.id);
        data.non_applicable_item_texts = selectedItems.map((item) => item.text);
        data.non_applicable_count = selectedItems.length;
      }
    };
  }

  function writingTaskTrial() {
    return {
      type: jsPsychSurveyHtmlForm,
      preamble: `
        <div class="experiment-shell">
          <div class="card">
            <h1 class="title">Writing task</h1>
            <p class="body-copy">${escapeHtml(writingPrompt.prompt)}</p>
          </div>
        </div>
      `,
      html: `
        <div class="survey-form compact-response-form timed-response-form">
          <label for="writing_response">Your response</label>
          <textarea id="writing_response" name="writing_response" rows="12" required></textarea>
          <div class="word-counter" id="writing-word-counter">0 words written. Continue is available from 75 words.</div>
        </div>
      `,
      button_label: "Continue",
      autofocus: "writing_response",
      data: {
        trial_role: "writing_task",
        writing_condition: writingPrompt.condition,
        writing_label: writingPrompt.label
      },
      on_load() {
        const textarea = document.getElementById("writing_response");
        const form = document.getElementById("jspsych-survey-html-form");
        const button = document.getElementById("jspsych-survey-html-form-next");
        const counter = document.getElementById("writing-word-counter");

        if (!textarea || !form || !button || !counter) {
          return;
        }

        const updateState = () => {
          const wordCount = countWords(textarea.value);
          counter.textContent = `${wordCount} words written. Continue is available from 75 words.`;
          button.disabled = wordCount < 75;
        };

        button.disabled = true;
        updateState();
        textarea.addEventListener("input", updateState);
        form.addEventListener("submit", (event) => {
          const wordCount = countWords(textarea.value);
          if (wordCount < 75) {
            event.preventDefault();
          }
        });
      },
      on_finish(data) {
        const response = data.response || {};
        data.writing_response = response.writing_response || "";
        data.writing_word_count = countWords(data.writing_response);
      }
    };
  }

  function freeRecallInstructionTrial() {
    return {
      type: jsPsychHtmlKeyboardResponse,
      stimulus: instructionScreen(
        "Recall",
        [
          "On the next screen, you will have 30 seconds to list as many facts about yourself and your life as you can.",
          "Use single words where possible. For example, \"I am a student\" should be entered as \"student\". Separate each fact with a comma."
        ],
        "",
        "Press the spacebar when you are ready to begin"
      ),
      choices: [" "],
      data: {
        trial_role: "free_recall_instructions"
      }
    };
  }

  function manipulationCheckTrial() {
    let countdownTimer = null;
    let endTrialTimer = null;
    let remainingSeconds = 30;

    return {
      type: jsPsychSurveyHtmlForm,
      preamble: `
        <div class="experiment-shell">
          <div class="card">
            <div class="title" id="free-recall-countdown" style="margin-bottom:0px;">30 seconds remaining</div>
            <p class="body-copy">List as many facts about yourself and your life as you can in 30 seconds. There are no restrictions on the types of facts you can list. Please separate each fact with a comma.</p>
          </div>
        </div>
      `,
      html: `
        <div class="survey-form compact-response-form timed-response-form">
          <label for="fluency_response">Your response</label>
          <textarea id="fluency_response" name="fluency_response" rows="10"></textarea>
        </div>
      `,
      button_label: "Submit response",
      autofocus: "fluency_response",
      trial_duration: 30000,
      data: {
        trial_role: "manipulation_check"
      },
      on_load() {
        const countdown = document.getElementById("free-recall-countdown");
        const textarea = document.getElementById("fluency_response");
        const button = document.getElementById("jspsych-survey-html-form-next");

        if (!countdown || !textarea || !button) {
          return;
        }

        button.style.display = "none";
        countdown.textContent = `${remainingSeconds} seconds remaining`;
        countdownTimer = window.setInterval(() => {
          remainingSeconds -= 1;
          countdown.textContent = `${Math.max(remainingSeconds, 0)} seconds remaining`;

          if (remainingSeconds <= 0 && countdownTimer !== null) {
            window.clearInterval(countdownTimer);
            countdownTimer = null;
          }
        }, 1000);

        endTrialTimer = window.setTimeout(() => {
          if (button) {
            button.click();
          }
        }, 30000);
      },
      on_finish(data) {
        if (countdownTimer !== null) {
          window.clearInterval(countdownTimer);
        }

        if (endTrialTimer !== null) {
          window.clearTimeout(endTrialTimer);
        }

        const response = data.response || {};
        data.fluency_response = response.fluency_response || "";
        data.fluency_word_count = countWords(data.fluency_response);
      }
    };
  }

  function demographicsTrial() {
    return {
      type: jsPsychSurveyHtmlForm,
      preamble: `
        <div class="experiment-shell">
          <div class="card">
            <h1 class="title">Demographics</h1>
          </div>
        </div>
      `,
      html: `
        <div class="survey-form compact-response-form demographics-form">
          <label for="age" class="survey-question-number">1. What is your age (in years)?</label>
          <input id="age" name="age" type="number" min="1" max="120" required />

          <div class="survey-question-number">2. What is your gender identity?</div>
          <div class="inline-group">
            <label><input type="radio" name="gender" value="man" required /> Man</label>
            <label><input type="radio" name="gender" value="woman" /> Woman</label>
            <label><input type="radio" name="gender" value="non-binary" /> Non-binary</label>
            <label class="inline-open-text"><input type="radio" name="gender" value="self-describe" /> Prefer to self-describe <input id="gender_self_describe" name="gender_self_describe" type="text" aria-label="Gender self-description" /></label>
            <label><input type="radio" name="gender" value="prefer-not-to-answer" /> Prefer not to answer</label>
          </div>

          <div class="survey-question-number">3. What is your race or ethnicity? Select all that apply.</div>
          <div class="inline-group">
            <label><input type="checkbox" name="race_ethnicity" value="white" /> White</label>
            <label><input type="checkbox" name="race_ethnicity" value="south-asian" /> South Asian (e.g., East Indian, Pakistani, Sri Lankan)</label>
            <label><input type="checkbox" name="race_ethnicity" value="chinese" /> Chinese</label>
            <label><input type="checkbox" name="race_ethnicity" value="black" /> Black</label>
            <label><input type="checkbox" name="race_ethnicity" value="filipino" /> Filipino</label>
            <label><input type="checkbox" name="race_ethnicity" value="arab" /> Arab</label>
            <label><input type="checkbox" name="race_ethnicity" value="latin-american" /> Latin American</label>
            <label><input type="checkbox" name="race_ethnicity" value="southeast-asian" /> Southeast Asian (e.g., Vietnamese, Cambodian, Laotian, Thai)</label>
            <label><input type="checkbox" name="race_ethnicity" value="west-asian" /> West Asian (e.g., Iranian, Afghan)</label>
            <label><input type="checkbox" name="race_ethnicity" value="korean" /> Korean</label>
            <label><input type="checkbox" name="race_ethnicity" value="japanese" /> Japanese</label>
            <label class="inline-open-text"><input type="checkbox" name="race_ethnicity" value="self-describe" /> Prefer to self-describe <input id="race_ethnicity_self_describe" name="race_ethnicity_self_describe" type="text" aria-label="Race or ethnicity self-description" /></label>
            <label><input type="checkbox" name="race_ethnicity" value="prefer-not-to-answer" /> Prefer not to answer</label>
          </div>

          <div class="survey-question-number">4. What language did you first learn at home as a child and still understand? Select all that apply.</div>
          <div class="inline-group">
            <label><input type="checkbox" name="first_language" value="english" /> English</label>
            <label><input type="checkbox" name="first_language" value="french" /> French</label>
            <label class="inline-open-text"><input type="checkbox" name="first_language" value="other" /> Other <input id="first_language_other" name="first_language_other" type="text" aria-label="Other first language" /></label>
            <label><input type="checkbox" name="first_language" value="prefer-not-to-say" /> Prefer not to say</label>
          </div>

          <div class="survey-question-number">5. What language or languages do you currently speak at home? Select all that apply.</div>
          <div class="inline-group">
            <label><input type="checkbox" name="home_language" value="english" /> English</label>
            <label><input type="checkbox" name="home_language" value="french" /> French</label>
            <label class="inline-open-text"><input type="checkbox" name="home_language" value="other" /> Other <input id="home_language_other" name="home_language_other" type="text" aria-label="Other home language" /></label>
            <label><input type="checkbox" name="home_language" value="prefer-not-to-answer" /> Prefer not to answer</label>
          </div>

        </div>
      `,
      button_label: "Continue",
      data: {
        trial_role: "demographics"
      },
      on_load() {
        const form = document.getElementById("jspsych-survey-html-form");
        const raceEthnicityInputs = Array.from(document.querySelectorAll('input[name="race_ethnicity"]'));
        const firstLanguageInputs = Array.from(document.querySelectorAll('input[name="first_language"]'));
        const homeLanguageInputs = Array.from(document.querySelectorAll('input[name="home_language"]'));

        if (!form || raceEthnicityInputs.length === 0 || firstLanguageInputs.length === 0 || homeLanguageInputs.length === 0) {
          return;
        }

        const updateValidity = () => {
          const raceEthnicitySelected = raceEthnicityInputs.some((input) => input.checked);
          const firstLanguageSelected = firstLanguageInputs.some((input) => input.checked);
          const homeLanguageSelected = homeLanguageInputs.some((input) => input.checked);
          const raceEthnicityMessage = raceEthnicitySelected ? "" : "Select at least one option.";
          const firstLanguageMessage = firstLanguageSelected ? "" : "Select at least one option.";
          const homeLanguageMessage = homeLanguageSelected ? "" : "Select at least one option.";

          raceEthnicityInputs.forEach((input) => input.setCustomValidity(raceEthnicityMessage));
          firstLanguageInputs.forEach((input) => input.setCustomValidity(firstLanguageMessage));
          homeLanguageInputs.forEach((input) => input.setCustomValidity(homeLanguageMessage));
        };

        updateValidity();
        [...raceEthnicityInputs, ...firstLanguageInputs, ...homeLanguageInputs].forEach((input) => {
          input.addEventListener("change", updateValidity);
        });

        form.addEventListener("submit", (event) => {
          updateValidity();
          if (!form.checkValidity()) {
            event.preventDefault();
          }
        });
      },
      on_finish(data) {
        const response = data.response || {};
        const ageRaw = response.age;
        let ageVal = null;
        if (ageRaw !== undefined && ageRaw !== "") {
          const parsed = Number(ageRaw);
          ageVal = Number.isNaN(parsed) ? null : parsed;
        }
        data.age = ageVal;
        data.gender = response.gender || null;
        data.gender_self_describe = response.gender_self_describe || "";
        const raceEthnicitySelection = normalizeMultiSelectResponse(response.race_ethnicity);
        data.race_ethnicity = raceEthnicitySelection.length > 0 ? raceEthnicitySelection : null;
        data.race_ethnicity_self_describe = response.race_ethnicity_self_describe || "";
        const firstLanguageSelection = normalizeMultiSelectResponse(response.first_language);
        data.first_language = firstLanguageSelection.length > 0 ? firstLanguageSelection : null;
        data.first_language_other = response.first_language_other || "";
        const homeLanguageSelection = normalizeMultiSelectResponse(response.home_language);
        data.home_language = homeLanguageSelection.length > 0 ? homeLanguageSelection : null;
        data.home_language_other = response.home_language_other || "";
      }
    };
  }

  function debriefTrial() {
    return {
      type: jsPsychSurveyHtmlForm,
      preamble: debriefLetterMarkup(),
      html: `
        <div class="survey-form compact-response-form debrief-form">
          <div class="debrief-question">
            <label for="debrief_q1">1. What are the two central dependent measures in this study?</label>
            <textarea id="debrief_q1" name="debrief_q1" rows="2" required></textarea>
          </div>
          <div class="debrief-question">
            <label for="debrief_q2">2. What is the purpose of this study?</label>
            <textarea id="debrief_q2" name="debrief_q2" rows="3" required></textarea>
          </div>
          <div class="debrief-question">
            <label for="debrief_q3">3. Describe the model of decision-making and attitude formation being tested in this study.</label>
            <textarea id="debrief_q3" name="debrief_q3" rows="3" required></textarea>
          </div>
          <div class="debrief-question">
            <label for="debrief_q4">4. What is the time between stimulus onset to response called?</label>
            <textarea id="debrief_q4" name="debrief_q4" rows="2" required></textarea>
          </div>
          <div class="debrief-question">
            <label for="debrief_q5">5. Which statements are hypothesized to receive more confident ratings?</label>
            <textarea id="debrief_q5" name="debrief_q5" rows="3" required></textarea>
          </div>
        </div>
      `,
      button_label: "Submit answers",
      data: {
        trial_role: "debrief"
      },
      on_finish(data) {
        const response = data.response || {};

        data.debrief_q1 = response.debrief_q1 || "";
        data.debrief_q2 = response.debrief_q2 || "";
        data.debrief_q3 = response.debrief_q3 || "";
        data.debrief_q4 = response.debrief_q4 || "";
        data.debrief_q5 = response.debrief_q5 || "";
        data.debrief_answers = response;
      }
    };
  }

  function consentTrial() {
    return {
      type: jsPsychHtmlButtonResponse,
      stimulus: consentLetterMarkup(),
      choices: ["I consent and want to continue", "I do not consent"],
      data: {
        trial_role: "consent"
      },
      on_finish(data) {
        participantConsent = data.response === 0;
        data.consent_accepted = participantConsent;
        data.consent_choice = participantConsent ? "consent" : "decline";
      }
    };
  }

  function consentDeclinedTrial() {
    return {
      type: jsPsychHtmlKeyboardResponse,
      stimulus: instructionScreen(
        "Study ended",
        [
          "You chose not to consent to participate in this study.",
          "This session will now end."
        ],
        "",
        "No further action is needed"
      ),
      choices: "NO_KEYS",
      trial_duration: 2500,
      data: {
        trial_role: "consent_declined"
      }
    };
  }

  function addEnvironmentData() {
    return {
      study_version: "pilot",
      window_inner_width: window.innerWidth,
      window_inner_height: window.innerHeight,
      window_outer_width: window.outerWidth,
      window_outer_height: window.outerHeight,
      screen_width: window.screen.width,
      screen_height: window.screen.height,
      device_pixel_ratio: window.devicePixelRatio,
      timezone_offset_minutes: new Date().getTimezoneOffset(),
      user_agent: navigator.userAgent,
    };
  }

  function browserCheckTrial() {
    return {
      type: jsPsychBrowserCheck,
      inclusion_function: () => true,
      minimum_width: 300,
      minimum_height: 300,
      allow_window_resize: true,
      data: {
        trial_role: "browser_check"
      },
      on_finish(data) {
        data.window_inner_width = window.innerWidth;
        data.window_inner_height = window.innerHeight;
        data.window_outer_width = window.outerWidth;
        data.window_outer_height = window.outerHeight;
      }
    };
  }

  function finishExperiment() {
    const payload = buildExportPayload();

    try {
      const presentedIds = (payload.presented_main_items && payload.presented_main_items.ids) || null;
      const presentedTexts = (payload.presented_main_items && payload.presented_main_items.texts) || null;

      console.log("Participant/session identifiers:", {
        sona_participant_id: sonaParticipantId,
        session_info: sessionInfo || null
      });

      if (presentedIds) {
        console.log("Presented main item IDs:", presentedIds);
        console.log(
          "Presented main items (order):\n" +
            presentedIds.map((id, i) => `${i + 1}. ${id} — ${presentedTexts && presentedTexts[i] ? presentedTexts[i] : ""}`).join("\n")
        );
      }
    } catch (e) {
      // ignore logging errors
    }

    // checking size
    const payloadString = JSON.stringify(payload);
    const sizeBytes = new Blob([payloadString]).size;

    console.log("Payload size (bytes):", sizeBytes);
    console.log("Payload size (MB):", (sizeBytes / 1024 / 1024).toFixed(2));

    function completeJatosRun() {
      if (window.jatos && typeof window.jatos.endStudy === "function") {
        try {
          window.jatos.endStudy();
          return;
        } catch (error) {
          console.warn("Could not end JATOS study", error);
        }
      }

      if (window.jatos && typeof window.jatos.endStudyAndRedirect === "function") {
        try {
          window.jatos.endStudyAndRedirect();
        } catch (error) {
          console.warn("Could not redirect from JATOS study", error);
        }
      }
    }

    if (window.jatos && typeof window.jatos.submitResultData === "function") {
      try {
        const submission = window.jatos.submitResultData(JSON.stringify(payload));

        if (submission && typeof submission.then === "function") {
          submission
            .then(() => {
              console.log("JATOS submission succeeded");
              completeJatosRun();
            })
            .catch((error) => {
              console.error("JATOS submission failed", error);
              completeJatosRun();
            });
        } else {
          completeJatosRun();
        }
      } catch (error) {
        console.warn("Could not submit data to JATOS", error);
        completeJatosRun();
      }
    } else {
      const exportBlob = new Blob([JSON.stringify(payload, null, 2)], { type: "application/json" });
      const downloadUrl = URL.createObjectURL(exportBlob);
      const downloadLink = document.createElement("a");
      downloadLink.href = downloadUrl;
      downloadLink.download = "ls_experiment_data.json";
      downloadLink.click();
      window.setTimeout(() => URL.revokeObjectURL(downloadUrl), 0);
    }
  }

  function buildExportPayload() {
    const mainTrialItems = [
      ...(window.DA_STUDY_DATA.mainItems || []),
      ...(window.DA_STUDY_DATA.reverseMainItems || [])
    ];
    const presentedIds = (window.DA_STUDY_DATA && window.DA_STUDY_DATA.presentedMainItems) || null;
    const presentedTexts = presentedIds
      ? presentedIds.map((id) => {
          const itm = mainTrialItems.find((i) => i.id === id);
          return itm ? itm.text : null;
        })
      : null;

    return {
      session_info: {
        ...sessionInfo,
        sona_participant_id: sonaParticipantId
      },
      presented_main_items: {
        ids: presentedIds,
        texts: presentedTexts
      },
      trials: jsPsych.data.get().ignore(["stimulus"]).values()
    };
  }

  const sessionInfo = addEnvironmentData();

  const practiceIntro = instructionScreen(
    "Practice trials",
    [
      "You will first complete 5 practice trials using the same keyboard response format as the main trials.",
      "Please respond using the number keys 1 through 5. During the practice and main tasks, rest your left hand so that the tips of your fingers are positioned over or near the keys (see photo below). Find a comfortable position that you can maintain throughout the task. Ideally, only your fingers should move when pressing the keys, not your hand."
    ],
    handplacementSvgHighlighted()
  );

  const mainIntro = instructionScreen(
    "Main trials",
    [
      "You will now complete the main trials. Please read each statement carefully and rate the level of your agreement with each statement using the number keys 1 (strongly disagree) through 5 (strongly agree), like in the practice trials.",
      "Please complete the trials consecutively in one sitting, without taking breaks other than the ones included as part of the study.",
      "Avoid distractions. Sit in a quiet area where you won't be disturbed and turn off any phone and laptop notifications.",
      "Some statements may look similar. Please read each statement carefully and respond to each individually."
    ],
    "",
    undefined,
    '<h2 class="section-heading" style="text-align:center;">Please read the following instructions carefully:</h2>'
  );

  const postMainIntro = instructionScreen("Concluding tasks", [
    "Next you will complete a checklist about the items you just saw, followed by a rating task and demographics questions.",
  ]);

  const mainTrialItems = [
    ...(window.DA_STUDY_DATA.mainItems || []),
    ...(window.DA_STUDY_DATA.reverseMainItems || [])
  ];
  const randomizedMainItems = shuffle(mainTrialItems);

  const timeline = [
    consentTrial(),
    {
      timeline: [
        {
          type: jsPsychHtmlKeyboardResponse,
          stimulus: instructionScreen(
            "Welcome",
            [
              "In this study, you will be asked to rate the extent of your agreement with a series of statements on a 5-point scale from strongly disagree (1) to strongly agree (5).",
              "Please complete the study with your browser in fullscreen mode.  Ensure you are using a computer with a built-in keyboard or an external keyboard. Confirm that you are using a keyboard with number keys 1 through 5 above the letter keys, not a number pad, by pressing the spacebar to continue."
            ],
            keyboardSvgHighlighted(),
            "Press the spacebar to continue"
          ),
          choices: [" "]
        },
        {
          type: jsPsychHtmlKeyboardResponse,
          stimulus: practiceIntro,
          choices: "ALL_KEYS"
        },
        ...buildLikertBlock(shuffle(window.DA_STUDY_DATA.practiceItems).slice(0, 5), "practice"),
        {
          type: jsPsychHtmlKeyboardResponse,
          stimulus: neutralScreen("Take a brief rest before starting the main trials."),
          choices: "ALL_KEYS"
        },
        {
          type: jsPsychHtmlKeyboardResponse,
          stimulus: mainIntro,
          choices: "ALL_KEYS"
        },
        ...buildLikertBlock(randomizedMainItems, "main", [6, 18]),
        {
          type: jsPsychHtmlKeyboardResponse,
          stimulus: "",
          choices: "NO_KEYS",
          trial_duration: 0,
          data: { trial_role: "presentation_order" },
          on_start() {
            try {
              const ids = (window.DA_STUDY_DATA && window.DA_STUDY_DATA.presentedMainItems) || null;
              const texts = ids
                ? ids.map((id) => {
                    const itm = mainTrialItems.find((i) => i.id === id);
                    return itm ? itm.text : null;
                  })
                : null;

              jsPsych.data.write({ trial_role: "presentation_order", presented_main_items: { ids, texts } });
            } catch (e) {
              // ignore
            }
          }
        },
        {
          type: jsPsychHtmlKeyboardResponse,
          stimulus: postMainIntro,
          choices: "ALL_KEYS"
        },
        nonApplicableItemsTrial(),
        domainImportanceTrial(),
        demographicsTrial(),
        debriefTrial()
      ],
      conditional_function: () => participantConsent === true
    },
    {
      timeline: [consentDeclinedTrial()],
      conditional_function: () => participantConsent === false
    }
  ];

jatosApi.onLoad(() => {
  // SONA ID capture — must be first, before jsPsych.run()
  if (window.jatos && jatosApi.urlQueryParameters.SONA_ID) {
    console.log('Sona information is available');
    sonaParticipantId = jatosApi.urlQueryParameters.SONA_ID;
  } else {
    console.log('Sona information is not available (setting value to -1)');
  }
  console.log('sona_participant_id = ' + sonaParticipantId);

  jsPsych.run(timeline);
});