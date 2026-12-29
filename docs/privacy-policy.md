# Learning A Book Privacy Policy

**Effective date**: 2026-12-29
**Operator**: iLifeiTech ("we", "us")
**App**: Learning A Book desktop application (Microsoft Store distribution)

> The app works offline by default: no account or sign-in is required, and your reading, notes, highlights and local settings are not uploaded. The app connects to a service and processes necessary data only when you actively use an optional online feature (selected-text translation, plugin market, external AI assistant plugin, classroom mode and real-time classroom voice, etc.). This policy describes data handling for the current version and optional online features planned for the future.

---

## 1. Local data

To provide reading, notes and preference features, the app stores the following on your device only:

- The path of book files you choose to open, plus book title/author metadata;
- Reading progress and last reading position;
- Notes, highlights and their anchor positions in the book;
- App settings: UI language, light/dark theme, reading font, last opened folder, classroom name/relay URL/CA file path, etc.;
- Classroom records, quiz results and other files you explicitly export.

This data is stored in the local data directory:

- `%LOCALAPPDATA%\LearningABook` (new Windows installations);
- `%USERPROFILE%\.local\share\learningabook` (kept for machines with existing data from older versions).

The current version contains no ads, analytics, crash telemetry or third-party tracking SDKs. It does not request contacts, location or camera access; the current version uses the microphone only when you actively enable classroom real-time voice, does not record by default, and stops capture and transmission as soon as you turn the microphone off or leave the classroom. The app does not require administrator privileges.

You can delete notes/highlights in the app at any time, or delete the data directory above to erase all local data.

## 2. Optional online features in the current version

Data is transmitted over the network only when you enable or actively use the following features:

- **Selected-text translation**: the text you select or request to translate is sent to the translation service endpoint you configure (which may be a third-party service). Translation history is stored locally unless you export it separately.
- **Plugin market and external plugins**: the app fetches the plugin index and packages from the market URL you enter. External plugins (for example the sample AI assistant) may send selected text to the endpoint configured for that plugin. Data handling by external plugins is also governed by their provider/configuration; the app shows requested plugin permissions before enabling.
- **Classroom mode (LAN)**: teacher and student devices connect directly on the local network. Interaction data includes nicknames, roles, room code, textbook fingerprint and title/author, current/total pages, highlight positions/color/style, chat messages, polls, quizzes and raised hands. **Textbook files, covers, full-page images, OCR text and book text are never transmitted.** LAN mode does not pass through our servers.
- **Classroom mode (public relay)**: if the teacher enters a relay URL, teachers and students connect to that relay server (which may be self-hosted, third-party, or a node we provide). While forwarding, the relay processes: room code, nickname, role, IP address and connection metadata, textbook fingerprint and title/author, current/total pages, highlight positions/color/style (no book text), and chat/poll/quiz/hand messages. In the current design the relay forwards messages in memory and does not write message content to disk; official nodes log only connection/room/error metadata by default. If you use a relay operated by someone else, that operator's privacy practices apply. Use `wss://` encrypted connections where possible.
- **Classroom real-time voice**: the app captures microphone audio only after you actively enable classroom voice and confirm the microphone prompt. Audio is encoded as Opus (when libopus is available, with DTX/packet-loss concealment) or G.711 μ-law 8kHz mono frames, end-to-end encrypted (X25519 key exchange + AES-256-GCM; the teacher generates a random room key wrapped to each student's public key and rotates it when members leave), and sent in real time over UDP or WSS binary frames (automatic fallback when UDP is unavailable) to participants in the same classroom. The relay only forwards ciphertext and does not store, record or log audio content. Capture stops immediately when you turn the microphone off, leave the classroom or disconnect; no audio files are saved by default. Control signaling uses WSS on public networks.
- **External links**: clicking buttons such as "Terms of Service", "Privacy Policy" or "Report Copyright" opens external pages in the system browser or mail client; those sites are governed by their own privacy policies.

Classroom records and quiz results are written to the local data directory only when you explicitly save or export them.

## 3. Future optional online features

If a future version offers any of the following online features, we will collect and process the necessary data **only when you actively choose to use those features and agree to this policy**:

- **Account registration and sign-in**: email address, phone number, username, verification codes, password stored as an irreversible digest, or third-party sign-in identifiers (if applicable);
- **Cloud sync**: your reading progress, notes, highlights, bookmarks and settings, to sync across your devices;
- **Online learning content**: course/material access records, learning progress, quiz records, etc.;
- **Classroom recording/playback and captions** (not yet available): if offered in a future version, we will ask for explicit consent separately and save locally by default; current real-time voice does not record or store audio by default;
- **Purchase records** (if applicable): order ID, purchased items, payment status (payments are processed by the payment provider; we do not store full card numbers);
- **Device and log information**: device model, OS version, app version, IP address, and interaction logs, used for account security, troubleshooting and abuse prevention.

We use this information only to: provide, maintain and improve the online features you choose to use; sync your data; verify accounts and protect security; provide customer support; and comply with legal requirements.

We **do not sell** your personal information and do not use it for third-party advertising. We share personal information only with service providers necessary to deliver the service (e.g. cloud hosting, authentication, payment providers, bound by confidentiality obligations) or when required by law.

## 4. Storage, retention and security

- Local data stays on your device until you delete it in the app or uninstall the app.
- Online data (once available) is stored on servers in the People's Republic of China or on servers subject to legally required safeguards; retention is limited to the minimum necessary to provide the features, a period required by law, or until you exercise your deletion right. Real-time classroom relay messages exist only in memory during the class and are not written to databases or message history.
- We apply reasonable technical and organizational safeguards, such as HTTPS/TLS (`wss://`) transport, access control, minimal logging and hashed password storage. No method of transmission or storage is 100% secure.

## 5. Your rights

Under applicable data protection laws (such as the PRC Personal Information Protection Law, GDPR, etc.), you may:

- Access, copy, correct or supplement your personal information;
- Delete personal information, withdraw consent, or delete your account;
- Obtain a copy of your personal information or request portability (where applicable).

For local data, you can delete notes/highlights in the app or delete the local data directory at any time. Requests concerning online accounts or relay operation may be sent using the contact details below; we will respond within the period required by law. Withdrawing consent does not affect processing carried out based on consent before withdrawal.

## 6. Children's privacy

The app's reading content is suitable for a general audience and all ages (the Store age rating is 3+ / everyone). The app and its online services are not specifically directed to children under 14: where classroom online features involve children's personal information, schools or guardians should supervise as required by law; if future online services process children's personal information, we will obtain verifiable parental consent as required by law (for example, under the PRC Personal Information Protection Law and COPPA), and parents or guardians who believe such data has been provided may contact us to delete it.

## 7. Changes to this policy

We will post updates on this page and update the "Effective date". Before launching new online features, we will update this policy and prominently notify users in the app or on the Microsoft Store listing; where required by law, we will ask for your consent again for material changes.

## 8. Contact us

- Operator: iLifeiTech
- GitHub Issues: <https://github.com/javeetian/learningabook/issues> (please do not post passwords, ID numbers or other sensitive information in a public issue; we will follow up through a private channel)
- Classroom copyright complaints and terms of service: see the [Terms of Service](terms-of-service.md)
