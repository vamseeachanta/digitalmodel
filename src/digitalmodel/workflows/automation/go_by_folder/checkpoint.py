"""
Checkpoint and recovery module for Create Go-By Folder Tool
"""

import json
import os
import shutil
from pathlib import Path
from typing import Dict, Any, Optional, List
from datetime import datetime
from dataclasses import dataclass, asdict, field, fields
import re
import logging
import hashlib
import tempfile
from contextlib import contextmanager
import typing

try:  # one save at a time per checkpoint folder, across processes
    import fcntl
except ImportError:  # Windows
    fcntl = None
    import msvcrt

logger = logging.getLogger(__name__)


@dataclass
class CheckpointState:
    """Checkpoint state information."""
    version: str = "1.0.0"
    timestamp: str = field(default_factory=lambda: datetime.now().isoformat())
    source_path: str = ""
    target_path: str = ""
    config: Dict = field(default_factory=dict)
    progress: Dict = field(default_factory=dict)
    scan_results: Dict = field(default_factory=dict)
    patterns: Dict = field(default_factory=dict)
    preservation_stats: Dict = field(default_factory=dict)
    processed_files: List[str] = field(default_factory=list)
    failed_files: List[str] = field(default_factory=list)
    current_phase: str = "initialization"
    phase_progress: Dict = field(default_factory=dict)
    
    def to_dict(self) -> Dict:
        """Convert to dictionary."""
        return asdict(self)
    
    @classmethod
    def from_dict(cls, data: Dict) -> 'CheckpointState':
        """Create from dictionary."""
        return cls(**data)


class CheckpointDataError(ValueError):
    """Checkpoint state that JSON cannot hold or read back without loss."""


# Exact types only: a subclass such as an IntEnum or an OrderedDict
# would come back from JSON as the plain base type.
_JSON_SCALARS = (str, int, float, bool, type(None))

# JSON writes each surrogate as its own \u escape, and the reader joins a
# high/low pair into one character: "\ud83d\ude00" (2 characters) reads
# back as "\U0001f600" (1 character), and two such keys can collide.
# A lone surrogate does read back in Python, but it is not valid UTF-8
# and other JSON readers may reject it, so all surrogates are refused.
_SURROGATE = re.compile("[\\ud800-\\udfff]")

# Every checkpoint this version writes carries this marker, and so does
# every backup rotated from one; a backup left by an earlier version keeps
# its old text until the next save replaces it, and is refused until then.
# Earlier versions wrote JSON with default=str, so {"exclude": set()} and
# {"exclude": "set()"} gave the same text; such files are not resumed.
_FORMAT_KEY = "checkpoint_format"
CHECKPOINT_FORMAT = 2


class LegacyCheckpointError(CheckpointDataError):
    """Checkpoint JSON without the current format marker."""


def _check_str(text: str, where: str) -> None:
    if _SURROGATE.search(text):
        raise CheckpointDataError(
            f"{where} holds a surrogate code point in {text!r}; a surrogate "
            "pair would read back as one character, and surrogates are not "
            "valid UTF-8"
        )


def _check_json_value(obj: Any, where: str = "state") -> None:
    """Raise unless JSON writes ``obj`` and reads back an equal value of the same type.

    Allowed: dicts with string keys, lists, str, int, float, bool and None.
    Refused: non-string keys (``1`` and ``"1"`` become the same name),
    strings (keys or values) holding surrogate code points, and any other
    type, such as a tuple (read back as a list), a set, a Path (which
    ``default=str`` used to turn into a string) or a dataclass.
    """
    kind = type(obj)
    if kind is dict:
        for key, value in obj.items():
            if type(key) is not str:
                raise CheckpointDataError(
                    f"{where} has key {key!r} of type {type(key).__name__}; "
                    "checkpoint keys must be strings to survive JSON"
                )
            _check_str(key, f"{where} key")
            _check_json_value(value, f"{where}[{key!r}]")
    elif kind is str:
        _check_str(obj, where)
    elif kind is list:
        for i, value in enumerate(obj):
            _check_json_value(value, f"{where}[{i}]")
    elif kind not in _JSON_SCALARS:
        raise CheckpointDataError(
            f"{where} holds {obj!r} of type {kind.__name__}; JSON cannot "
            "store it without changing it (use dict, list, str, int, "
            "float, bool or None)"
        )


def _reject_duplicate_names(pairs: List[tuple]) -> Dict:
    """``object_pairs_hook`` that refuses a JSON object with repeated names."""
    result: Dict = {}
    for key, value in pairs:
        if key in result:
            raise CheckpointDataError(
                f"checkpoint JSON repeats the name {key!r}; refusing to drop data"
            )
        result[key] = value
    return result


class CheckpointRecoveryError(OSError):
    """A failed save could not put an earlier file back; its bytes are kept beside it."""


def _check_fields(values: Dict) -> None:
    """Raise unless every key is a ``CheckpointState`` field of its declared type.

    Dataclasses do not enforce annotations, so ``processed_files=None``
    would otherwise be written, and read back, as a checkpoint.
    """
    kinds = {f.name: typing.get_origin(f.type) or f.type
             for f in fields(CheckpointState)}
    for name, value in values.items():
        if name not in kinds:
            raise CheckpointDataError(f"unknown checkpoint field {name!r}")
        if type(value) is not kinds[name] or (
                kinds[name] is list and any(type(v) is not str for v in value)):
            raise CheckpointDataError(
                f"checkpoint field {name!r} holds {value!r}; expected "
                f"{'a list of str' if kinds[name] is list else kinds[name].__name__}"
            )


def _read_state(path: Path) -> 'CheckpointState':
    """Read the backup (or any file) once and parse those bytes."""
    return _parse_state(path.read_bytes(), path.name)


def _parse_state(raw: bytes, name: str) -> 'CheckpointState':
    """The one parser for the primary, rotation and the backup.

    It parses bytes already read, so the bytes a checksum was checked
    against are the bytes resumed: the file is never opened a second time.
    """
    data = _load_checkpoint_json(raw, name)
    _check_fields(data)
    return CheckpointState.from_dict(data)


def _load_checkpoint_json(raw: bytes, name: str) -> Dict:
    data = json.loads(raw.decode('utf-8'),
                      object_pairs_hook=_reject_duplicate_names)
    marker = data.pop(_FORMAT_KEY, None) if type(data) is dict else None
    if type(marker) is not int or marker != CHECKPOINT_FORMAT:
        raise LegacyCheckpointError(
            f"{name} was written by an earlier version (format "
            f"{marker!r}, need {CHECKPOINT_FORMAT}); its values may have been "
            "changed by default=str, so it is not resumed: start a fresh run"
        )
    return data


def _remove_leftover(path: Path) -> None:
    """Remove a temp or kept file; on failure warn with its path and go on."""
    try:
        path.unlink(missing_ok=True)
    except OSError as e:
        logger.warning(f"Could not remove leftover file {path}: {e}")


class CheckpointManager:
    """Manage checkpoints for resume capability."""
    
    CHECKPOINT_DIR = '.go_by_checkpoint'
    CHECKPOINT_FILE = 'checkpoint.json'
    BACKUP_FILE = 'checkpoint.backup'
    CHECKSUM_FILE = 'checkpoint.sha256'
    # Written by earlier versions. Never loaded: unpickling a file in the
    # target folder can run code, and the checksum never covered it (#2453).
    LEGACY_STATE_FILES = ('state.pkl', 'state.backup')
    
    def __init__(self, target_path: Path, enable_backup: bool = True):
        """
        Initialize checkpoint manager.
        
        Args:
            target_path: Target folder path
            enable_backup: Enable checkpoint backups
        """
        self.target_path = Path(target_path)
        self.checkpoint_dir = self.target_path / self.CHECKPOINT_DIR
        self.enable_backup = enable_backup
        self.state = CheckpointState()
        self._auto_save_interval = 100  # Auto-save every N files
        self._last_save_count = 0
        self._lock_depth = 0  # >0 while this manager holds the save lock
    
    def initialize(self, source_path: Path, config: Dict) -> None:
        """
        Initialize checkpoint system.
        
        Args:
            source_path: Source folder path
            config: Configuration dictionary
        """
        self.checkpoint_dir.mkdir(parents=True, exist_ok=True)
        
        # Initialize state
        self.state.source_path = str(source_path)
        self.state.target_path = str(self.target_path)
        self.state.config = config
        self.state.timestamp = datetime.now().isoformat()
        
        # Create initial checkpoint
        self.save()
        logger.info(f"Checkpoint system initialized at {self.checkpoint_dir}")
    
    def save(self, force: bool = False) -> bool:
        """
        Save checkpoint.
        
        Args:
            force: Force save even if interval not reached
            
        Returns:
            True if saved successfully
        """
        try:
            # Check if we should auto-save
            if not force:
                processed_count = len(self.state.processed_files)
                if processed_count - self._last_save_count < self._auto_save_interval:
                    return True  # Skip save, not enough progress
            
            # Refuse lossy state before the backup or primary is touched.
            # Check the field values themselves: asdict() would first turn
            # a nested dataclass into a plain dict that passes the check.
            state = {f.name: getattr(self.state, f.name)
                     for f in fields(self.state)}
            _check_fields(state)
            _check_json_value(state)
            count = len(state['processed_files'])

            # Encode in full before any file is touched: an int over the
            # int-to-str digit limit or a NaN fails here, not half-written.
            text = json.dumps({_FORMAT_KEY: CHECKPOINT_FORMAT, **state},
                              indent=2, allow_nan=False)
            data = text.encode('utf-8')

            # Under the folder lock, stage every file of the new generation
            # in private temp files: the backup (the current primary, only
            # if the reader would accept it), the primary and its checksum.
            # Nothing is replaced until all three are written, and a failed
            # replace is undone by renaming the earlier files back.
            d = self.checkpoint_dir
            staged = []
            with self._save_lock():
                try:
                    previous = self._valid_primary() if self.enable_backup else None
                    if previous is not None:
                        self._stage(d / self.BACKUP_FILE, previous, staged)
                    self._stage(d / self.CHECKPOINT_FILE, data, staged)
                    self._stage(d / self.CHECKSUM_FILE,
                                hashlib.sha256(data).hexdigest(), staged)
                    self._commit(staged)
                finally:
                    for tmp, _ in staged:
                        _remove_leftover(tmp)

            self._last_save_count = count
            
            logger.debug(f"Checkpoint saved: {count} files processed")
            return True
            
        except Exception as e:
            logger.error(f"Failed to save checkpoint: {e}")
            return False
    
    def load(self) -> Optional[CheckpointState]:
        """
        Load checkpoint.
        
        Returns:
            Checkpoint state if loaded successfully, None otherwise
        """
        checkpoint_file = self.checkpoint_dir / self.CHECKPOINT_FILE
        self._warn_legacy_state_files()

        if not checkpoint_file.exists():
            logger.info("No checkpoint found")
            return None
        
        try:
            # The checksum is checked against one read of the primary, and
            # that same buffer is parsed: a save that replaces the primary
            # in between cannot hand this reader bytes it did not check.
            raw = self._verify_checksum()
            if not raw:
                logger.warning("Checkpoint checksum verification failed")
                if self.enable_backup:
                    logger.info("Attempting to load from backup")
                    return self._load_from_backup()
                return None
            
            # Only this JSON is loaded; legacy pickle files are ignored.
            # Every save writes the checksum, so a missing one is refused.
            self.state = _parse_state(raw, checkpoint_file.name)
            logger.info(f"Loaded checkpoint from {checkpoint_file}")
            
            # Log resume information
            logger.info(f"Resuming from checkpoint:")
            logger.info(f"  - Phase: {self.state.current_phase}")
            logger.info(f"  - Files processed: {len(self.state.processed_files)}")
            logger.info(f"  - Timestamp: {self.state.timestamp}")
            
            return self.state
            
        except Exception as e:
            logger.error(f"Failed to load checkpoint: {e}")
            if self.enable_backup:
                return self._load_from_backup()
            return None
    
    def update_progress(self, 
                       phase: Optional[str] = None,
                       processed_file: Optional[str] = None,
                       failed_file: Optional[str] = None,
                       **kwargs) -> None:
        """
        Update checkpoint progress.
        
        Args:
            phase: Current phase
            processed_file: File that was processed
            failed_file: File that failed
            **kwargs: Additional progress data
        """
        if phase:
            self.state.current_phase = phase
        
        if processed_file:
            if processed_file not in self.state.processed_files:
                self.state.processed_files.append(processed_file)
        
        if failed_file:
            if failed_file not in self.state.failed_files:
                self.state.failed_files.append(failed_file)
        
        # Update additional progress data
        self.state.progress.update(kwargs)
        
        # Auto-save if interval reached
        if len(self.state.processed_files) % self._auto_save_interval == 0:
            self.save()
    
    def update_phase_progress(self, phase: str, **kwargs) -> None:
        """
        Update phase-specific progress.
        
        Args:
            phase: Phase name
            **kwargs: Phase progress data
        """
        if phase not in self.state.phase_progress:
            self.state.phase_progress[phase] = {}
        
        self.state.phase_progress[phase].update(kwargs)
        self.state.current_phase = phase
    
    def mark_complete(self) -> bool:
        """Mark operation as complete and clean up checkpoints.

        Returns:
            True if the final state was saved. If the save fails, the
            in-memory pre-completion state is restored, the checkpoint
            folder is not removed and False is returned; the save's own
            log says whether the files on disk were put back.

        The save lock is held from the final save until the folder is
        removed, so no other save can land in between and be deleted.
        """
        saved_phase = self.state.current_phase
        saved_progress = dict(self.state.progress)
        try:
            with self._save_lock():
                # Save final state
                self.state.current_phase = "completed"
                self.state.progress['completed'] = True
                self.state.progress['completion_time'] = datetime.now().isoformat()
                if not self.save(force=True):
                    self.state.current_phase = saved_phase
                    self.state.progress = saved_progress
                    logger.error("Completion not saved; checkpoint folder kept")
                    return False

                # Optionally remove checkpoint directory
                if self.state.config.get('remove_checkpoint_on_success', True):
                    self.cleanup()
                else:
                    logger.info(f"Checkpoint preserved at {self.checkpoint_dir}")
                return True
                
        except Exception as e:
            logger.warning(f"Error marking checkpoint complete: {e}")
            return False
    
    def cleanup(self) -> None:
        """Remove checkpoint directory, under the save lock."""
        try:
            with self._save_lock():
                if self.checkpoint_dir.exists():
                    shutil.rmtree(self.checkpoint_dir)
                    logger.info("Checkpoint directory removed")
        except Exception as e:
            logger.warning(f"Failed to remove checkpoint directory: {e}")
    
    def get_resume_info(self) -> Dict[str, Any]:
        """
        Get information for resuming.
        
        Returns:
            Resume information dictionary
        """
        return {
            'can_resume': self.checkpoint_dir.exists(),
            'current_phase': self.state.current_phase,
            'files_processed': len(self.state.processed_files),
            'files_failed': len(self.state.failed_files),
            'last_checkpoint': self.state.timestamp,
            'source_path': self.state.source_path,
            'target_path': self.state.target_path
        }
    
    def should_skip_file(self, file_path: str) -> bool:
        """
        Check if file should be skipped (already processed).
        
        Args:
            file_path: File path to check
            
        Returns:
            True if file should be skipped
        """
        return file_path in self.state.processed_files
    
    def rollback(self, to_phase: Optional[str] = None) -> bool:
        """
        Rollback to a previous phase.
        
        Args:
            to_phase: Phase to rollback to (None for previous phase)
            
        Returns:
            True if rollback successful
        """
        # Restored if the rolled-back state cannot be saved.
        saved_phase_progress = dict(self.state.phase_progress)
        saved_current_phase = self.state.current_phase
        try:
            if to_phase:
                # Rollback to specific phase
                if to_phase not in self.state.phase_progress:
                    logger.error(f"Phase {to_phase} not found in checkpoint")
                    return False
                
                # Reset progress after this phase
                phases = list(self.state.phase_progress.keys())
                phase_index = phases.index(to_phase)
                
                # Remove progress for subsequent phases
                for phase in phases[phase_index + 1:]:
                    del self.state.phase_progress[phase]
                
                self.state.current_phase = to_phase
                
            else:
                # Rollback to previous phase
                phases = list(self.state.phase_progress.keys())
                if len(phases) > 1:
                    del self.state.phase_progress[phases[-1]]
                    self.state.current_phase = phases[-2]
                else:
                    logger.warning("Cannot rollback further")
                    return False
            
            # Save rollback state; on refusal keep the pre-rollback state.
            if not self.save(force=True):
                self.state.phase_progress = saved_phase_progress
                self.state.current_phase = saved_current_phase
                logger.error("Rollback not saved; in-memory state restored")
                return False
            logger.info(f"Rolled back to phase: {self.state.current_phase}")
            return True
            
        except Exception as e:
            logger.error(f"Rollback failed: {e}")
            return False
    
    def _valid_primary(self) -> Optional[bytes]:
        """Bytes of the current primary if ``load()`` would accept it, else None.

        Only such a primary may become the backup, so a damaged, legacy or
        unchecked primary never overwrites the last readable backup.
        """
        raw = self._verify_checksum()
        if not raw:
            return None
        try:
            _parse_state(raw, self.CHECKPOINT_FILE)
        except Exception as e:
            logger.warning(f"Current checkpoint not rotated to backup: {e}")
            return None
        return raw

    @contextmanager
    def _save_lock(self):
        """Hold an OS lock on ``.go_by_checkpoint.lock`` for one save, or refuse.

        A second save on the same folder, from another manager in this
        process or another process, fails before it stages anything. The
        same manager may nest (completion holds it across save and
        cleanup). The lock file sits in the target folder, beside the
        checkpoint folder, so removing that folder never removes the lock
        another writer is waiting on. The OS drops the lock if the process
        dies, so no stale lock is left behind; the empty file stays.
        """
        if self._lock_depth:
            self._lock_depth += 1
            try:
                yield
            finally:
                self._lock_depth -= 1
            return
        path = self.target_path / (self.CHECKPOINT_DIR + '.lock')
        fd = os.open(path, os.O_RDWR | os.O_CREAT, 0o644)
        try:
            try:
                if fcntl:
                    fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
                else:
                    msvcrt.locking(fd, msvcrt.LK_NBLCK, 1)
            except OSError as e:
                raise OSError(f"another save holds {path}") from e
            self._lock_depth = 1
            try:
                yield
            finally:
                self._lock_depth = 0
                if not fcntl:
                    os.lseek(fd, 0, os.SEEK_SET)
                    msvcrt.locking(fd, msvcrt.LK_UNLCK, 1)
        finally:
            os.close(fd)  # also drops the flock

    @staticmethod
    def _stage(final: Path, content, staged: list) -> None:
        """Write ``content`` to a private temp file beside ``final``.

        The pair (tmp, final) is added to ``staged`` before anything is
        written, so the caller removes the temp file whatever fails.
        """
        fd, name = tempfile.mkstemp(dir=final.parent,
                                    prefix=final.name + '.', suffix='.tmp')
        tmp = Path(name)
        staged.append((tmp, final))
        if isinstance(content, str):
            os.close(fd)
            tmp.write_text(content, encoding="utf-8")
        else:
            with os.fdopen(fd, 'wb') as f:
                f.write(content)
                f.flush()
                os.fsync(f.fileno())

    @staticmethod
    def _commit(staged: list) -> None:
        """Replace each final file with its staged copy, or none of them.

        Before a file is replaced, its current inode is kept under a private
        ``<name>.<random>.prev`` name (a hard link, or a copy where links
        are not supported). If a replace fails, each file already replaced
        is renamed back from its kept copy (or removed if it did not exist):
        no live file is ever opened for writing. If renaming back fails too,
        the kept copy stays on disk and CheckpointRecoveryError names it.
        """
        kept = {}     # final -> private copy of its earlier bytes
        done = []
        lost = set()  # kept copies that must stay on disk
        try:
            for tmp, final in staged:
                if final.exists():
                    kept[final] = CheckpointManager._keep(final)
                os.replace(tmp, final)
                done.append(final)
        except Exception as error:
            failures = []
            for final in reversed(done):
                try:
                    if final in kept:
                        os.replace(kept[final], final)
                    else:
                        final.unlink()
                except Exception as e:
                    if final in kept:
                        lost.add(kept[final])
                        failures.append(f"{final.name} ({e}); its earlier "
                                        f"bytes are kept in {kept[final].name}")
                    else:
                        failures.append(f"{final.name} ({e})")
            if failures:
                raise CheckpointRecoveryError(
                    f"save failed ({error}) and recovery failed for "
                    + "; ".join(failures)) from error
            raise
        finally:
            # Once every replace has succeeded the save is committed; a
            # copy that cannot be removed (Windows refuses to delete an
            # open file) is reported and left, never turned into an error.
            for path in kept.values():
                if path not in lost:
                    _remove_leftover(path)

    @staticmethod
    def _keep(final: Path) -> Path:
        """Keep ``final``'s current bytes under a fresh private name."""
        fd, name = tempfile.mkstemp(dir=final.parent,
                                    prefix=final.name + '.', suffix='.prev')
        os.close(fd)
        keep = Path(name)
        try:
            os.unlink(keep)
            try:
                os.link(final, keep)
            except OSError:  # no hard links here: copy instead
                shutil.copyfile(final, keep)
        except BaseException:
            keep.unlink(missing_ok=True)
            raise
        return keep

    def _load_from_backup(self) -> Optional[CheckpointState]:
        """Load from backup checkpoint."""
        try:
            backup_file = self.checkpoint_dir / self.BACKUP_FILE

            if not backup_file.exists():
                logger.warning("No backup checkpoint found")
                return None

            # The backup has no checksum of its own: it is only ever a copy
            # of a primary that passed its checksum and these same checks
            # (a backup from an earlier version fails the format check).
            self.state = _read_state(backup_file)
            logger.info("Loaded from backup checkpoint")
            return self.state
            
        except Exception as e:
            logger.error(f"Failed to load from backup: {e}")
            return None
    
    def _warn_legacy_state_files(self) -> None:
        """Report pickle state left by earlier versions; it is not read."""
        for name in self.LEGACY_STATE_FILES:
            path = self.checkpoint_dir / name
            if path.exists():
                logger.warning(
                    f"Ignoring legacy pickle state {path}; "
                    "the checkpoint is loaded from JSON only"
                )

    def _verify_checksum(self) -> Optional[bytes]:
        """
        Verify checkpoint checksum.
        
        Returns:
            The primary's bytes, read once, if they match the stored
            checksum; None otherwise. Callers parse these bytes and never
            reopen the file.
        """
        try:
            checkpoint_file = self.checkpoint_dir / self.CHECKPOINT_FILE
            checksum_file = self.checkpoint_dir / self.CHECKSUM_FILE

            if not checksum_file.exists():
                return None  # every save writes one; its absence is damage
            
            stored_checksum = checksum_file.read_text(encoding="utf-8").strip()
            raw = checkpoint_file.read_bytes()
            if hashlib.sha256(raw).hexdigest() != stored_checksum:
                return None
            return raw
            
        except Exception as e:
            logger.warning(f"Checksum verification failed: {e}")
            return None