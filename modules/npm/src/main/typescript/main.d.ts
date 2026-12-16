export declare function deg2hms(deg: number): string;
export declare function deg2dms(deg: number): string;
export declare function hms2deg(hms: string): number;
export declare function dms2deg(dms: string): number;

export declare function signedArcSeconds(arcseconds: string | number): number;

/**
 * Observing night (YYYY-MM-DD) for the date in the time zone of the browser or process.
 * Use `observingNightAt` for the observing night at a telescope.
 */
export declare function dateToLocalObservingNight(date: Date): string;
/**
 * Observing night (YYYY-MM-DD) at the site that contains the date. The night changes at 14:00 site time,
 * and its name is the local date on which it ends.
 * @throws if the site or the date is invalid
 */
export declare function observingNightAt(site: Site, date: Date): string;

export declare function parseAttachmentId(maybeAttachmentId: string): string | undefined;
export declare function parseCallForProposalsId(maybeCallForProposalsId: string): string | undefined;
export declare function parseConfigurationRequestId(maybeConfigurationRequestId: string): string | undefined;
export declare function parseDatasetId(maybeDatasetId: string): string | undefined;
export declare function parseExecutionEventId(maybeExecutionEventId: string): string | undefined;
export declare function parseGroupId(maybeGroupId: string): string | undefined;
export declare function parseObservationId(maybeObservationId: string): string | undefined;
export declare function parseProgramId(maybeProgramId: string): string | undefined;
export declare function parseProgramNoteId(maybeProgramNoteId: string): string | undefined;
export declare function parseProgramUserId(maybeProgramUserId: string): string | undefined;
export declare function parseStandardRoleId(maybeStandardRoleId: string): string | undefined;
export declare function parseTargetId(maybeTargetId: string): string | undefined;
export declare function parseUserId(maybeUserId: string): string | undefined;
export declare function parseVisitId(maybeVisitId: string): string | undefined;

export declare function parseDmsString(maybeDms: string): string | undefined;
export declare function parseHmsString(maybeHms: string): string | undefined;
export declare function parseEpochString(maybeEpoch: string): string | undefined;

export declare function toRightAscension(coord: number): RightAscension;
export declare function toDeclination(coord: number): Declination;
export declare function toAngle(coord: number): Angle;
export declare function toProperMotion(pmRa: number, pmDec: number): ProperMotion;

type Site = 'GN' | 'GS';

type RightAscension = {
  /** Right Ascension (RA) in degrees */
  readonly degrees: number;
  /** Right Ascension (RA) in HH:MM:SS.SSS format */
  readonly hms: string;
  /** Right Ascension (RA) in hours */
  readonly hours: number;
  /** Right Ascension (RA) in µs */
  readonly microseconds: bigint;
};

type Declination = {
  /** Declination in signed degrees */
  readonly degrees: number;
  /** Declination in DD:MM:SS.SS format */
  readonly dms: string;
  /** Declination in signed µas */
  readonly microarcseconds: bigint;
};

type Angle = {
  /** Angle in amin */
  readonly arcminutes: number;
  /** Angle in asec */
  readonly arcseconds: number;
  /** Angle in deg */
  readonly degrees: number;
  /** Angle in DD:MM:SS */
  readonly dms: string;
  /** Angle in HH:MM:SS */
  readonly hms: string;
  /** Angle in hrs */
  readonly hours: number;
  /** Angle in µas */
  readonly microarcseconds: bigint;
  /** Angle in µs */
  readonly microseconds: number;
  /** Angle in mas */
  readonly milliarcseconds: number;
  /** Angle in ms */
  readonly milliseconds: number;
  /** Angle in min */
  readonly minutes: number;
  /** Angle in sec */
  readonly seconds: number;
};

type ProperMotion = {
  /** Proper motion in declination */
  readonly dec: ProperMotionDeclination;
  /** Proper motion in RA */
  readonly ra: ProperMotionRA;
};

type ProperMotionDeclination = {
  /** Proper motion in properMotion μas/year */
  readonly microarcsecondsPerYear: bigint;
  /** Proper motion in properMotion mas/year */
  readonly milliarcsecondsPerYear: number;
};

type ProperMotionRA = {
  /** Proper motion in properMotion μas/year */
  readonly microarcsecondsPerYear: bigint;
  /** Proper motion in properMotion mas/year */
  readonly milliarcsecondsPerYear: number;
};
