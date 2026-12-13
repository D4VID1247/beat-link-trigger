"""XDJ-AZ Link: route Beat Link's per-track requests through OnceCache. Usage: patch_finders.py <beat-link src dir>"""
import re, sys, os

base = os.path.join(sys.argv[1], 'org/deepsymmetry/beatlink/data')

def patch(name, decl, wrapper, extra=None):
    path = os.path.join(base, name)
    s = open(path).read()
    assert s.count(decl) == 1, (name, decl)
    s = s.replace(decl, decl.replace('Internal(', 'InternalUncached(', 1))
    i = s.rstrip().rfind('}')
    s = s[:i] + wrapper + '\n}\n'
    if extra:
        for old, new in extra:
            assert s.count(old) == 1, (name, old)
            s = s.replace(old, new)
    open(path, 'w').write(s)

patch('MetadataFinder.java',
      'private TrackMetadata requestMetadataInternal(final DataReference track, final boolean failIfPassive) {',
      '''
    private TrackMetadata requestMetadataInternal(final DataReference track, final boolean failIfPassive) {
        return OnceCache.fetch("metadata " + track + " " + failIfPassive, () -> requestMetadataInternalUncached(track, failIfPassive));
    }''',
      [('    private void removeMount(SlotReference slot) {\n',
        '    private void removeMount(SlotReference slot) {\n        OnceCache.clear();  // XDJ-AZ Link: new media may reuse the same track IDs\n')])

patch('WaveformFinder.java',
      'private WaveformPreview requestPreviewInternal(final DataReference trackReference, final TrackMetadataUpdate fromUpdate) {',
      '''
    private WaveformPreview requestPreviewInternal(final DataReference trackReference, final TrackMetadataUpdate fromUpdate) {
        return OnceCache.fetch("preview " + trackReference + " " + (fromUpdate != null) + " " + isColorPreferred(),
                () -> requestPreviewInternalUncached(trackReference, fromUpdate));
    }''')
patch('WaveformFinder.java',
      'private WaveformDetail requestDetailInternal(final DataReference trackReference, final TrackMetadataUpdate fromUpdate) {',
      '''
    private WaveformDetail requestDetailInternal(final DataReference trackReference, final TrackMetadataUpdate fromUpdate) {
        return OnceCache.fetch("detail " + trackReference + " " + (fromUpdate != null) + " " + isColorPreferred(),
                () -> requestDetailInternalUncached(trackReference, fromUpdate));
    }''')
patch('BeatGridFinder.java',
      'private BeatGrid requestBeatGridInternal(final DataReference trackReference, final TrackMetadataUpdate fromUpdate) {',
      '''
    private BeatGrid requestBeatGridInternal(final DataReference trackReference, final TrackMetadataUpdate fromUpdate) {
        return OnceCache.fetch("beatgrid " + trackReference + " " + (fromUpdate != null),
                () -> requestBeatGridInternalUncached(trackReference, fromUpdate));
    }''')
patch('AnalysisTagFinder.java',
      'private RekordboxAnlz.TaggedSection requestAnalysisTagInternal(final DataReference trackReference, final String fileExtension,',
      '''
    private RekordboxAnlz.TaggedSection requestAnalysisTagInternal(final DataReference trackReference, final String fileExtension,
                                                                   final String typeTag, final boolean failIfPassive) {
        return OnceCache.fetch("tag " + trackReference + " " + typeTag + fileExtension + " " + failIfPassive,
                () -> requestAnalysisTagInternalUncached(trackReference, fileExtension, typeTag, failIfPassive));
    }''',
      # The original starts a request thread for every update, even when one is already running.
      [('''                    if (!foundInCache && activeRequests.add(activeKey))
                        clearDeckTags(update);  // We won't know what it is until our request completes.
                    new Thread(() -> {''',
        '''                    if (foundInCache || !activeRequests.add(activeKey)) continue;  // XDJ-AZ Link: one request at a time
                    clearDeckTags(update);  // We won't know what it is until our request completes.
                    new Thread(() -> {''')])
print('patched')
