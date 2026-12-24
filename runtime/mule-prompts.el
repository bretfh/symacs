;;; mule-prompts.el --- Localized shell prompts -*- coding: utf-8 -*-
;; Word and punctuation lists from GNU Emacs 30.2 international/mule-conf.el.
;; Copyright (C) 1997-2025 Free Software Foundation, Inc.
;; Copyright (C) 1997-2011 National Institute of Advanced Industrial Science and Technology (AIST)
;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar password-word-equivalents
  '("password" "passcode" "passphrase" "pass phrase" "pin"
    "decryption key" "encryption key" "암호" "パスワード" "ପ୍ରବେଶ ସଙ୍କେତ"
    "ពាក្យសម្ងាត់" "adgangskode" "contraseña" "contrasenya" "geslo"
    "hasło" "heslo" "iphasiwedi" "jelszó" "lösenord" "lozinka"
    "mật khẩu" "mot de passe" "parola" "pasahitza" "passord" "passwort"
    "pasvorto" "salasana" "senha" "slaptažodis" "wachtwoord" "كلمة السر"
    "ססמה" "лозинка" "пароль" "गुप्तशब्द" "शब्दकूट" "પાસવર્ડ" "సంకేతపదము"
    "ਪਾਸਵਰਡ" "ಗುಪ್ತಪದ" "கடவுச்சொல்" "അടയാളവാക്ക്" "গুপ্তশব্দ" "পাসওয়ার্ড" "රහස්පදය" "密码" "密碼")
  "Words used by Comint to recognize password prompts across locales.")

(defvar password-colon-equivalents (append ":：﹕︓៖" nil)
  "Punctuation following a password prompt.")
