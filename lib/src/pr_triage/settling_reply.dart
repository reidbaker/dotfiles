/// Phrases that close a review thread with no work left. A `not` or `n't`
/// right before the phrase cancels it.
final RegExp _settlingPhrase = RegExp(
  r"(?<!not |n't )\b(?:"
  r'no (?:code )?changes? (?:is |are )?(?:needed|required|necessary)'
  r'|no action (?:is )?(?:needed|required)'
  r'|nothing to (?:change|do|fix)'
  r'|(?:fine|ok|okay|good|keep it|leave it|keep|leave) as[ -]is'
  r'|works? as intended|working as intended'
  r"|won't fix|wontfix"
  r')\b',
);

/// Words that ask for work or agree with a request: a question, agreement,
/// a request, a caveat, or an edit verb. Prefixes match, so `fix` also
/// matches `fixed`.
final RegExp _requestSignal = RegExp(
  r'\?|\+1|👍'
  r'|\b(?:agree|seconded|same here|good catch|good point|yes|yep|yeah'
  r"|please|pls|plz|should|must|need to|needs to|have to|has to|let's"
  r'|can you|could you|would you'
  r'|but|however|though|except|unless|instead|maybe|consider|nit|todo'
  r'|suggestion|fix|change|rename|remove|delete|add|update|move|revert)',
);

/// Lines quoted from another comment with `>`.
final RegExp _quotedLine = RegExp(r'^[ \t]*>.*$', multiLine: true);

/// Whether [body], a reply from the user the agents work for, settles a
/// review thread with no work left for the PR author.
///
/// The reply settles only when it contains a settling phrase, such as "no
/// change needed" or "fine as is", and nothing outside the phrase and any
/// `>` quote asks for work: no `?`, agreement such as `+1`, request word
/// such as `please`, caveat such as `but`, or edit verb such as `fix`. Any
/// other reply, such as "+1 please fix" or a bare answer to a question,
/// leaves the thread to the PR author.
bool settlesThread(String body) {
  final text = body
      .replaceAll(_quotedLine, '')
      .replaceAll('\u2019', "'")
      .toLowerCase();
  if (!_settlingPhrase.hasMatch(text)) return false;
  return !_requestSignal.hasMatch(text.replaceAll(_settlingPhrase, ' '));
}
